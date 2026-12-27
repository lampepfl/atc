package atc.agent

import atc.{Debug, TextFiles}
import atc.concurrent.StateRef
import atc.config.Config
import atc.lib.{MemoryKind, MemoryMeta, TaskNotes, Todo}
import atc.llm.*
import atc.perms.{Decision, Policy}
import atc.sandbox.{ExecutionResult, ReplSession}
import atc.skills.Skill

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import scala.annotation.tailrec
import scala.collection.immutable.{Queue, VectorMap}
import scala.util.control.NonFatal

/** Runs each user turn as model completions followed by sequential tool calls.
  * Provider pauses and output limits may resume generation. Tool budgets,
  * resume limits and cancellation bound each turn. Conversation repairs keep
  * provider history valid after interruptions or failures. */
final class Agent(
  /** The settings the loop reads each turn; `/config` changes the harmless ones. */
  @volatile var config: Config,
  environment: AgentEnvironment,
  policy: Policy,
  ui: AgentUI,
  initialModel: ChatModel,
  /** The model that may see classified data; switchable with `/classifiedmodel`. */
  @volatile var classifiedModel: Option[ChatModel],
  extraInstructions: Option[String],
  taskState: () => (TaskNotes, List[Todo]) = () => (TaskNotes(), Nil),
  /** Auto-discovered project convention files (`AGENTS.md`, `CLAUDE.md`) framed as untrusted data. */
  projectConventions: List[(String, String)] = Nil,
  /** Discovered user/project skills; model-visible entries are summarized in the system prompt. */
  skills: () => List[Skill] = () => Nil,
  /** Accessible unclassified persistent memories summarized in the system prompt. */
  memories: () => List[MemoryMeta] = () => Nil,
):
  @volatile private var currentModel = initialModel
  private val conversation = Conversation()
  private val context = ContextManager()
  private val request = ModelRequest()
  private val queuedInput = ConcurrentLinkedQueue[Agent.QueuedInput]()
  /** Monitor messages for the model, in the form it reads them. */
  private val monitorMessages = StateRef(Queue.empty[String])
  private val sink: StreamSink = StreamSink(ui.assistantDelta, ui.assistantNote, ui.thinkingDelta)

  /** The schema of the tools offered to the model. The active runner replaces it
    * at the start of every turn; [[fixedTokens]] reads it between turns too. */
  @volatile private var tools = ScalaToolRunner.tools

  /** Every model call since the last `clear()`, grouped by purpose
    * ([[Agent.Turns]], [[Agent.Chat]], ...) in order of first use. Stored in a
    * lock-free [[StateRef]] because next-input prediction records usage on another thread. */
  private val usageBy = StateRef(VectorMap.empty[String, TokenUsage])
  private val toolCallCount = AtomicInteger(0)

  /** Calibrated context usage below which an automatic compaction is not repeated
    * after one that produced nothing smaller or failed. Reset by a successful
    * compaction and by [[clear]], so a fresh conversation is never held back by the
    * old one. */
  @volatile private var compactRetryAt: Long = 0

  def model: ChatModel = currentModel

  /** Switching model changes both the tokenizer and often the wire payload.
    * Keep the conversation, but discard calibration learned from the previous
    * model so it cannot make the new model cut too much or overflow its window. */
  def model_=(next: ChatModel): Unit =
    currentModel = next
    context.modelChanged()
    compactRetryAt = 0 // a mark set against another window says nothing about this one

  def history: List[Msg] = conversation.history

  def snapshot: SessionSnapshot =
    val (notes, todos) = taskState()
    // Resume adds these notices again. They must not consume the saved session's pending-note budget.
    val pending = conversation.notes.filterNot(AgentMessages.resumeNotices.contains)
    SessionSnapshot(history, pending, conversation.userRequests, notes, todos, model.ref)

  def restore(saved: SessionSnapshot): Unit =
    clear()
    val notices = AgentMessages.resumeNotices
    val pending = notices ++ saved.pendingNotes.filterNot(notices.contains)
    conversation.restore(saved.history, pending, saved.userRequests)

  def clear(): Unit =
    conversation.clear()
    Providers.newConversation()
    usageBy.set(VectorMap.empty)
    toolCallCount.set(0)
    context.reset()
    queuedInput.clear()
    monitorMessages.set(Queue.empty)
    compactRetryAt = 0

  /** Queue input typed while a turn runs. A model request in progress is cancelled so
    * that the next round sees the input; a running tool call finishes first. */
  def submit(input: String, images: List[ImageInput] = Nil): Unit =
    val trimmed = input.trim
    if trimmed.nonEmpty || images.nonEmpty then
      queuedInput.add(Agent.QueuedInput(trimmed, images))
      request.recheck()

  /** The user interrupted: a model request in progress re-evaluates its cancellation
    * (`ModelRequest.recheck`) instead of finding out when the provider next answers. */
  def interrupt(): Unit = request.recheck()

  def queuedInputCount: Int = queuedInput.size()

  /** Remove and return queued steering inputs (text and images), in the order they were sent. */
  def takeQueuedSteering(): List[Agent.QueuedInput] =
    Iterator.continually(queuedInput.poll()).takeWhile(_ != null).map(_.nn).toList

  private def drainMonitorMessages(): List[String] =
    monitorMessages.getAndSet(Queue.empty).toList

  private def acceptQueuedInput(): Unit =
    var input = queuedInput.poll()
    while input != null do
      conversation.steer(input.text, input.images)
      ui.inputAccepted(input.text, input.images)
      input = queuedInput.poll()
    for message <- drainMonitorMessages() do
      conversation.deliver(message)
      ui.monitorMessage(message)

  /** Queue monitor `id`'s message. Unlike a correction it does not cut a model request short:
    * the next request carries it, and between turns the application starts one for it. The
    * oldest messages go when too many wait. */
  def monitorMessage(id: Int, name: String, text: String): Unit =
    val entry = AgentMessages.monitorMessage(id, name, text)
    monitorMessages.update: queued =>
      val trimmed = if queued.size >= Agent.MaxMonitorMessages then
        queued.drop(queued.size - Agent.MaxMonitorMessages + 1)
      else queued
      trimmed.enqueue(entry)

  def monitorMessageCount: Int = monitorMessages.get.size

  /** Everything spent on the model(s) since the last `clear()`. */
  def usage: TokenUsage = usageBy.get.values.foldLeft(TokenUsage())(_ + _)

  /** The same, by purpose, in the order the purposes first occurred. */
  def usageByPurpose: List[(String, TokenUsage)] = usageBy.get.toList

  /** Add what one model call cost. */
  def recordUsage(purpose: String, usage: TokenUsage): Unit =
    usageBy.update(byPurpose => byPurpose.updated(purpose, byPurpose.getOrElse(purpose, TokenUsage()) + usage))

  /** Tool calls that ran since the last `clear()`. */
  def toolCalls: Int = toolCallCount.get()

  /** Queue a notice that definitions from the previous REPL no longer exist. */
  def noteSandboxRestarted(reason: String): Unit =
    conversation.queueNote(AgentMessages.sandboxRestarted(reason))

  def notePermissionRevoked(grant: String): Unit =
    conversation.queueNote(AgentMessages.permissionRevoked(grant))

  def notePermissionGranted(what: String): Unit =
    conversation.queueNote(AgentMessages.permissionGranted(what))

  def noteAutoRejectSwitched(seconds: Option[Int]): Unit =
    conversation.queueNote(AgentMessages.autoRejectSwitched(seconds))

  def noteProcessesKilled(what: String): Unit = conversation.queueNote(AgentMessages.processesKilled(what))

  def noteMonitorsStopped(what: String): Unit = conversation.queueNote(AgentMessages.monitorsStopped(what))

  /** Tell the model what the user ran in the shared REPL (`/run`) and what came
    * of it: the user's definitions are now part of the session the model
    * continues in, and the result may be what the next request is about. */
  def noteUserRan(code: String, result: ExecutionResult, decisions: List[(Decision, String)]): Unit =
    conversation.queueNote(AgentMessages.userRan(
      code,
      ToolOutput.renderForModel(result, config.maxToolOutputChars, decisions),
    ))

  private final case class PromptKey(
    mode: atc.perms.Mode,
    autoReject: Option[Int],
    classified: Boolean,
    safeMode: Boolean,
    respectGitignore: Boolean,
    compactReference: Boolean,
    tools: List[ToolSpec],
    skills: List[(String, String, Skill.Source, Int)],
    memories: List[(String, MemoryKind, String, List[String])],
  )
  private val cachedPrompt = StateRef[Option[(PromptKey, SystemPrompt, Long)]](None)

  private def promptAndFixedTokens: (SystemPrompt, Long) =
    val modelSkills = skills().filter(_.modelInvocable)
    val plainMemories = memories().filterNot(_.classified)
    val key = PromptKey(
      policy.mode,
      policy.autoReject,
      classifiedModel.isDefined,
      config.safeMode,
      config.respectGitignore,
      config.apiReference.equalsIgnoreCase("compact"),
      tools,
      modelSkills.map(s => (s.name, s.description, s.source, s.resourceFiles.size)),
      plainMemories.map(m => (m.key, m.kind, m.summary, m.tags)),
    )
    cachedPrompt.get match
      case Some((k, p, tokens)) if k == key => (p, tokens)
      case _ =>
        val p = Prompts.system(
          environment,
          policy,
          key.classified,
          key.safeMode,
          key.respectGitignore,
          compactReference = key.compactReference,
          extraInstructions,
          projectConventions,
          modelSkills,
          plainMemories,
        )
        val tokens = ContextManager.estimateTokens(p) +
          key.tools.map(tool => ContextManager.estimateTokens(tool.description + tool.parametersJson)).sum
        cachedPrompt.set(Some((key, p, tokens)))
        (p, tokens)

  def systemPrompt: SystemPrompt = promptAndFixedTokens._1

  /** Tokens of every request besides the history: the system prompt and the tool schema. */
  private def fixedTokens: Long = promptAndFixedTokens._2

  /** How full the model's context is: the estimated tokens of the next request
    * (system prompt, tool schema and history, corrected by the calibration
    * against the provider's count for the last one) and the model's window,
    * when the config states it. What the TUI shows after each turn. */
  def contextUsage: ContextManager.ContextUsage =
    context.contextUsage(fixedTokens, history, ContextManager.ModelContext.from(model))

  /** Detailed breakdown of fixed prompt vs history tokens for `/cost`. */
  def contextBreakdown: ContextManager.ContextBreakdown =
    context.contextBreakdown(fixedTokens, history, ContextManager.ModelContext.from(model))

  /** Task state that survives a context cut or a compaction, as JSON: the first and
    * the recent user requests, the task notes and the TODOs. */
  private def retainedContext: String =
    val (notes, todos) = taskState()
    ujson.write(ujson.Obj(
      "originalRequest" -> conversation.userRequests.headOption.getOrElse(""),
      "recentUserInstructions" ->
        ujson.Arr.from(
          conversation.userRequests.drop(1).takeRight(Conversation.RecentRequests).map(TextFiles.takeChars(_, 2000))
        ),
      "goal" -> notes.goal,
      "constraints" -> ujson.Arr.from(notes.constraints),
      "completed" -> ujson.Arr.from(notes.completed),
      "remaining" -> ujson.Arr.from(notes.remaining),
      "todos" ->
        ujson.Arr.from(todos.take(50).map(todo => s"${todo.status}: ${TextFiles.takeChars(todo.text, 200)}")),
    ))

  /** Summarize the older exchanges with the current model (`/compact`). History
    * is replaced only after a complete summary smaller than what it replaces
    * has been received; a cancellation, an incomplete reply or a transcript
    * that cannot fit the model throws and leaves it unchanged. */
  def compact(focus: String, cancelled: () => Boolean): Agent.CompactOutcome =
    compactHistory(focus, cancelled, inTurn = false, fixed = fixedTokens)

  private def compactHistory(
    focus: String,
    cancelled: () => Boolean,
    inTurn: Boolean,
    fixed: Long,
  ): Agent.CompactOutcome =
    val current = model
    val modelCtx = ContextManager.ModelContext.from(current)
    val estimate = ContextManager.estimateTokens(_, current.providerKey, current.ref)
    def size(messages: List[Msg]): Long = messages.iterator.map(estimate).sum
    val budget = context.compactionBudget(fixed, modelCtx, config.compactKeepRatio)
    val messages = history
    // A summary can lose a new instruction and only contains placeholders for images.
    // Give the agent a chance to see these inputs before summarizing their exchange.
    val keepLatest = inTurn && messages.lastOption.exists:
      case _: Msg.User | _: Msg.Monitor => true
      case Msg.ToolResults(results) => results.exists(r => r.needsReplan || r.images.nonEmpty)
      case _ => false
    val (older, recent) = ContextManager.splitForCompaction(messages, budget, estimate, keepLatest)
    if older.isEmpty then Agent.CompactOutcome.NothingToCompact
    else
      val olderSize = size(older)
      val recentSize = size(recent)
      val input = ContextCompaction.transcript(older, focus)
      // The transcript goes to the same model as one message. Refuse before paying for a
      // request the provider would reject, and name the way out in the message.
      context.transcriptFits(ContextManager.estimateTokens(ContextCompaction.prompt), size(input), modelCtx)
        .left.foreach(msg => throw IllegalStateException(msg))
      val retained = retainedContext
      ui.status(AgentMessages.compactingStatus)
      val result = request.run(cancelled):
        current.complete(ContextCompaction.prompt, input, Nil, StreamSink(_ => ()), cancelled)
      recordUsage(Agent.Compaction, result.usage)
      if cancelled() then throw CancelledException()
      if result.stop != CompletionStop.Complete || result.toolCalls.nonEmpty || result.text.trim.isEmpty then
        throw IllegalStateException("the model did not produce a complete summary")
      val replacement = ContextCompaction.replacement(result.text.trim, retained)
      // Mid-turn, the current exchange itself may have been summarized: the request must
      // still end with a user-role message asking the model to carry on from the summary.
      val continuation =
        if inTurn && recent.isEmpty then List(Msg.Continuation(AgentMessages.compactionContinuation)) else Nil
      val replacementSize = size(replacement ++ continuation)
      if replacementSize >= olderSize then Agent.CompactOutcome.SummaryNotSmaller
      else
        val tokensBefore = ((fixed + olderSize + recentSize) * context.calibration).round
        conversation.useHistory(replacement ++ recent ++ continuation)
        val tokensAfter = ((fixed + replacementSize + recentSize) * context.calibration).round
        compactRetryAt = 0
        Agent.CompactOutcome.Compacted(older.size, recent.size, tokensBefore, tokensAfter)

  /** Run one user turn; returns when the model gives its final answer or the user interrupts. */
  def turn(
    session: => ReplSession,
    input: String,
    cancelled: () => Boolean,
    images: List[ImageInput] = Nil,
  ): TurnOutcome =
    runTurn(ScalaToolRunner(session, policy, ui, config.maxToolOutputChars, cancelled), input, cancelled, images)

  /** Core entry point, with concrete tool execution supplied by the host adapter. */
  private[atc] def runTurn(
    runner: ToolRunner,
    input: String,
    cancelled: () => Boolean,
    images: List[ImageInput] = Nil,
  ): TurnOutcome =
    tools = runner.tools
    conversation.beginTurn(input, images)
    context.beginTurn()
    Turn(runner, cancelled).run()

  private enum Outcome:
    /** Something was appended to the history; ask the model again. */
    case Continue
    case Done(result: TurnOutcome)

  /** One turn: the round loop plus the counters the bounds are checked against. */
  private final class Turn(runner: ToolRunner, cancelled: () => Boolean):
    import Outcome.*
    private var used = 0 // tool calls run this turn
    private var budget = config.maxToolCalls // grows by `maxToolCalls` each time the user says "continue"
    private var budgetDenied = false
    private var budgetRejections = 0
    private var resumes = 0
    private var incompleteResumes = 0
    private var truncatedCalls = 0

    /** Ends a model request: the user interrupted, or queued input should be read first. */
    private val stop = () => cancelled() || !queuedInput.isEmpty

    def run(): TurnOutcome =
      @tailrec
      def loop(): TurnOutcome = round() match
        case Continue => loop()
        case Done(result) => result
      try loop()
      catch
        case _: CancelledException | _: InterruptedException =>
          Thread.interrupted()
          conversation.repairAfter(AgentMessages.interrupted)
          interrupted()
          TurnOutcome.Interrupted
        case e @ (_: Exception | _: Error) =>
          // Fatal errors too: the history is saved on exit and must stay paired to be resumed.
          conversation.repairAfter(AgentMessages.turnFailed(e))
          throw e

    /** Ask the model once, record its answer, then act on it. */
    private def round(): Outcome =
      if cancelled() then interrupted()
      else
        acceptQueuedInput()
        val (prompt, fixed) = promptAndFixedTokens
        autoCompact(fixed)
        acceptQueuedInput() // input typed during a compaction ended it; the request must include it
        val messages = history
        val prepared = context.prepare(fixed, messages, ContextManager.ModelContext.from(model), retainedContext)
        if prepared.history ne messages then
          conversation.useHistory(prepared.history)
          // Trimming shrank history below the allowance; allow auto-compaction again once it grows back.
          compactRetryAt = 0
        prepared.warnings.foreach(ui.warn)
        ui.status(AgentMessages.thinkingStatus)
        completeRound(prompt, prepared.history) match
          // Queued input cancelled the request; wait briefly for cooperative worker teardown
          // before starting the next round, then let `steer` close the open edge.
          case None if !cancelled() && !queuedInput.isEmpty =>
            request.awaitIdle(2000)
            Continue
          case None => interrupted()
          case Some(raw) =>
            recordUsage(Agent.Turns, raw.usage)
            raw.calibrationInput.foreach(context.calibrate(_, prepared.estimatedInput))

            val accepted = CompletionPolicy(raw)
            conversation.append(accepted.message)
            accepted.warnings.foreach(ui.warn)
            accepted.next match
              case CompletionPolicy.Next.RunTools(calls) => runTools(calls)
              case CompletionPolicy.Next.Blocked =>
                if !queuedInput.isEmpty then Continue else Done(TurnOutcome.Blocked)
              case CompletionPolicy.Next.Finish =>
                if cancelled() then interrupted()
                else if !queuedInput.isEmpty then Continue
                else if budgetRejections > 0 then Done(TurnOutcome.LimitReached)
                else if raw.text.trim.isEmpty then Done(TurnOutcome.Failed)
                else Done(TurnOutcome.Finished)
              case CompletionPolicy.Next.Resume(continuation, truncatedCall) =>
                if cancelled() then interrupted()
                else if !queuedInput.isEmpty then Continue
                else if raw.stop == CompletionStop.Incomplete && incompleteResumes >= Agent.MaxIncompleteResumes then
                  ui.warn(AgentMessages.incompleteStreamExhausted(model.alias, Agent.MaxIncompleteResumes))
                  Done(TurnOutcome.Failed)
                else if truncatedCall && truncatedCalls >= Agent.MaxTruncatedCalls then
                  ui.warn(AgentMessages.truncatedToolCallsExhausted(model.alias, Agent.MaxTruncatedCalls + 1))
                  Done(TurnOutcome.LimitReached)
                else if resumes < Agent.MaxResumes then
                  if raw.stop == CompletionStop.Incomplete then incompleteResumes += 1
                  if truncatedCall then truncatedCalls += 1
                  continuation.foreach(text => conversation.append(Msg.Continuation(text)))
                  resume()
                else
                  ui.warn(AgentMessages.resumeExhaustedWarning(model.alias, Agent.MaxResumes))
                  Done(TurnOutcome.LimitReached)

    /** Before a request is prepared: when the next request would reach the threshold,
      * summarize the older exchanges so that ordinary trimming has less to cut. Runs
      * between rounds only, never between a tool request and its results, and never
      * after the final answer, where nothing would read the summary in a `-p` run. A
      * failure is a warning and trimming still fits the request; Ctrl-C interrupts the
      * turn like any other request, while queued input skips the attempt. */
    private def autoCompact(fixed: Long): Unit =
      if config.autoCompactThreshold > 0 && !stop() then
        val modelCtx = ContextManager.ModelContext.from(model)
        val usage = context.contextUsage(fixed, history, modelCtx)
        if context.shouldAutoCompact(usage, modelCtx, config.autoCompactThreshold, compactRetryAt) then
          def retryLater(): Unit = compactRetryAt = usage.tokens + usage.window.getOrElse(0) / 10
          try
            compactHistory("", stop, inTurn = true, fixed = fixed) match
              case Agent.CompactOutcome.Compacted(compacted, kept, before, after) =>
                ui.info(AgentMessages.compactedInfo(compacted, kept, before, after))
              case Agent.CompactOutcome.NothingToCompact => ()
              case Agent.CompactOutcome.SummaryNotSmaller =>
                retryLater()
                ui.warn(AgentMessages.compactionNotSmallerWarning)
          catch
            case e: CancelledException =>
              if cancelled() then throw e
              else request.awaitIdle(2000)
            case NonFatal(e) =>
              retryLater()
              ui.warn(AgentMessages.compactionFailedWarning(Debug.describe(e)))

    private def completeRound(prompt: SystemPrompt, messages: List[Msg]): Option[Completion] =
      val active = AtomicBoolean(true)
      val current = model
      val guarded = StreamSink(
        text => if active.get() then sink.text(text),
        text => if active.get() then sink.note(text),
        text => if active.get() then sink.thinking(text),
      )
      try Some(request.run(stop)(current.complete(prompt, messages, tools, guarded, stop)))
      catch
        case _: CancelledException => None
      finally
        active.set(false)
        ui.assistantEnd()

    /** Execute the requested tools in order, honoring cancellation and the per-turn budget.
      * When a call throws, record completed results, a failure entry for the throwing call,
      * and "not run" entries for remaining calls before propagating so provider pairing stays valid. */
    private def runTools(calls: List[ToolCall]): Outcome =
      var overBudget = false
      var needsReplan = false
      var failure: Option[Throwable] = None
      val results = calls.map: call =>
        if failure.isDefined then ToolResult(call.id, AgentMessages.notRunAfterFailure, isError = true)
        else if cancelled() then ToolResult(call.id, AgentMessages.cancelledBeforeExecution, isError = true)
        else if needsReplan || !queuedInput.isEmpty then
          ToolResult(call.id, AgentMessages.skippedAfterFeedback, isError = true)
        else if used >= budget && !extendBudget() then
          overBudget = true
          ToolResult(call.id, AgentMessages.toolBudgetExhausted(budget), isError = true)
        else
          used += 1
          toolCallCount.incrementAndGet()
          try
            val result = runner.run(call)
            needsReplan = result.needsReplan
            result
          catch
            case e: CancelledException =>
              failure = Some(e)
              ToolResult(call.id, AgentMessages.cancelledBeforeExecution, isError = true)
            case _: InterruptedException =>
              Thread.interrupted()
              failure = Some(CancelledException())
              ToolResult(call.id, AgentMessages.cancelledBeforeExecution, isError = true)
            case e @ (_: Exception | _: Error) =>
              failure = Some(e)
              ToolResult(call.id, AgentMessages.toolCallFailed(e), isError = true)
      conversation.append(Msg.ToolResults(results))
      failure.foreach(throw _)
      if cancelled() then interrupted()
      else if !overBudget then Continue
      else
        // Allow a response to the budget error before enforcing the retry limit.
        budgetRejections += 1
        if budgetRejections < Agent.MaxBudgetRejections then Continue
        else
          ui.warn(AgentMessages.toolBudgetLoopWarning)
          Done(TurnOutcome.LimitReached)

    /** Treat the budget as a checkpoint by asking the user for another
      * `maxToolCalls` allocation. A budget of zero disables tools and cannot be
      * extended. If the user declines, remember that decision for the rest of the
      * turn to avoid repeated prompts from the same batch or later rounds. */
    private def extendBudget(): Boolean =
      if budgetDenied || config.maxToolCalls <= 0 then false
      else if ui.confirmMoreToolCalls(used, config.maxToolCalls) then
        budget += config.maxToolCalls
        true
      else
        budgetDenied = true
        false

    /** The response stopped before it was complete (a provider pause, the output limit or a
      * broken stream): ask the model again with the history so far. */
    private def resume(): Outcome =
      resumes += 1
      ui.status(AgentMessages.resumingStatus)
      Continue

    private def interrupted(): Outcome =
      conversation.interrupt()
      ui.warn(AgentMessages.interruptedWarning)
      Done(TurnOutcome.Interrupted)

object Agent:
  /** Steering input queued by the user while a turn is in progress. */
  final case class QueuedInput(text: String, images: List[ImageInput] = Nil)

  /** Monitor messages kept while they wait for the model. */
  val MaxMonitorMessages: Int = 50

  /** Purposes a model call is recorded under (`/cost`). */
  val Turns = "agent turns"
  val Chat = "chat()"
  val ClassifiedChat = "classifiedChat()"
  val Prediction = "next-input prediction"
  val Compaction = "context compaction"

  /** What [[Agent.compact]] did. The two cases that leave history alone are kept
    * apart because the user is told something different about each. */
  enum CompactOutcome:
    /** The older exchanges were replaced by a summary. */
    case Compacted(compactedMessages: Int, keptMessages: Int, tokensBefore: Long, tokensAfter: Long)
    /** Every exchange fits the retention budget, so no request was made. */
    case NothingToCompact
    /** The summary was no smaller than what it would replace, so history was kept. */
    case SummaryNotSmaller

  /** Resumes per turn, whatever stopped the response; a research turn that pauses for
    * server-side web searches can take many. */
  val MaxResumes = 20
  /** A broken provider stream gets fewer retries than a normal output-limit continuation. */
  val MaxIncompleteResumes = 2
  /** Retries after the output limit cut a tool call; a model that cannot shorten it will not start to. */
  val MaxTruncatedCalls = 2
  /** Rounds in which the model may hit the exhausted tool budget before the turn is stopped. */
  val MaxBudgetRejections = 2
