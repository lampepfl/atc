package atc.client

import atc.Letters.lowerCase
import atc.Debug
import atc.agent.TurnOutcome
import atc.commands.SlashCommand
import atc.concurrent.Locks.withLock
import atc.protocol.{ClientMessage, ServerEvent, TodoItem}
import atc.ui.{Background, Format, Notifier, Tui}

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.locks.ReentrantLock
import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.control.NonFatal

/** Terminal client for an agent server: renders incoming JSONL events and forwards user input.
  *
  * Three threads coordinate here:
  *  - The main thread (`run`) reads prompts when idle and waits while the server works.
  *  - The event thread (`atc-events`) reads and renders server events as they arrive.
  *  - The prompt thread (`atc-questions`) displays server-initiated dialogs sequentially so
  *    a dialog can block or be withdrawn while events keep streaming.
  *
  * Only one thread reads from the terminal at a time. When a turn or dialog starts while the
  * main thread is at the prompt, [[takeTerminal]] interrupts that prompt read and preserves
  * any partial input as the steering draft. */
final class TerminalClient(tui: Tui, server: AgentProcess, options: ClientOptions):
  import TerminalClient.*

  private val connection = ServerConnection(server.events, server.messages)

  private val lock = ReentrantLock()
  private val changed = lock.newCondition().nn
  // Guarded by `lock`; every mutation signals `changed`.
  /** Request ID whose `request_done` the main thread is waiting on. */
  private var request = Option.empty[String]
  private var turnOpen = false
  /** Pending server questions not yet completed, including the currently displayed one. */
  private var questions = 0
  private var shownQuestion = Option.empty[String]
  private val pendingQuestions = mutable.Set[String]()
  private val withdrawn = mutable.Set[String]()
  private var atPrompt = false
  private var terminalWaiters = 0
  private var serverEnded = false
  private var leaving = false
  private val replies = mutable.Map[String, Option[ServerEvent]]()

  @volatile private var ready = Option.empty[ServerEvent.Ready]
  @volatile private var state = Option.empty[ServerEvent.State]
  @volatile private var todos = List.empty[TodoItem]
  /** Whether the server emitted an error before exiting or the user triggered shutdown. */
  @volatile private var endExplained = false
  @volatile private var stopped = false
  /** True when the server terminated an interactive session before the user quit. */
  private var serverLeft = false
  /** Basename of the working directory; updated only on the event thread (along with `ownCode`). */
  private var directory = ""
  /** True while the active turn is executing user-supplied `/run` Scala code. */
  private var ownCode = false

  private def update[A](body: => A): A = lock.withLock:
    try body
    finally changed.signalAll()

  private def await(condition: => Boolean): Unit = lock.withLock:
    while !condition do changed.await()

  private def over: Boolean = serverEnded || leaving
  private def idle: Boolean = request.isEmpty && !turnOpen && questions == 0

  private val ids = AtomicLong()
  private def nextId(): String = s"c${ids.incrementAndGet()}"

  // ── lifecycle ─────────────────────────────────────────────────────

  private val images = StagedImages(
    tui,
    load = req => ask(req, ImageMillis),
    confirmClassified = question =>
      val proceed = lock.withLock:
        if over then false
        else
          tui.clearDismissal()
          true
      proceed && tui.confirm(question),
  )

  /** Drive the interactive or `-p` session until the user or server ends it; returns the exit code. */
  def run(): Int =
    tui.onInterrupt = () => interrupt()
    tui.onEof = () => update { leaving = true }
    tui.onPromptInterrupt = () => connection.send(ClientMessage.HoldMonitors())
    tui.onSubmit = line => steer(line)
    tui.queuedInputs = () => state.fold(0)(_.queuedInputs)
    tui.completions = words => complete(words)
    tui.onPasteImage = () => images.paste()
    tui.onPastedPaths = text => images.pastedPaths(text)
    tui.remainingImageSlots = () => images.room
    val eventThread = Background.start("atc-events"):
      try connection.receive(event => guarded(handle(event)))
      finally
        update:
          serverEnded = true
          tui.dismissPopup()
          tui.wake()
        waiting.put(None)
    val questionThread = Background.start("atc-questions")(answerQuestions())
    try
      if options.prompt then tui.whileWaiting(await(serverEnded))
      else
        tui.whileWaiting(await(ready.isDefined || over))
        if ready.isDefined then
          // Wait for server startup (including any resume prompt) to complete before reading input.
          sendRequest(id => ClientMessage.GetState(Some(id)))
          settle()
          if options.images.nonEmpty && !lock.withLock(over) then images.attachCli(options.images)
          if !lock.withLock(over) then converse()
        serverLeft = lock.withLock(serverEnded)
        update { leaving = true }
        connection.send(ClientMessage.Quit())
        connection.close()
        tui.whileWaiting(await(serverEnded))
    finally
      connection.close()
      try eventThread.join(2000)
      catch case _: InterruptedException => ()
      try questionThread.join(2000)
      catch case _: InterruptedException => ()
    finish()

  private def finish(): Int =
    val code = server.exitCode()
    if stopped then 130
    else
      // Once ready, only a user quit is expected; before ready, setup may exit cleanly (code 0) or emit an Error.
      val unexpected = serverLeft && (ready.isDefined || (code != 0 && !endExplained))
      if unexpected then
        if ready.isDefined then tui.error(s"The agent server stopped unexpectedly (exit code $code).")
        Some(server.lastWords.trim).filter(_.nonEmpty).foreach(tui.error)
      if unexpected then code.max(1) else code

  private def guarded(action: => Unit): Unit =
    try action
    catch case NonFatal(e) => Debug.trace(e)

  /** Wait until the server is idle, keeping the mid-turn key reader active. */
  private def settle(): Unit = tui.whileWaiting(await(idle || over))

  /** Run `read` once the main thread owns the terminal, returning `None` if the session has ended. */
  @tailrec private def withPrompt[A](read: => Option[A]): Option[A] =
    settle()
    val free = update:
      if over || !idle then false
      else
        atPrompt = true
        tui.clearWake()
        true
    if free then
      // Without an interactive terminal a prompt read cannot be interrupted, so hold monitors until submission.
      if !tui.menusAvailable then connection.send(ClientMessage.HoldMonitors())
      try read
      finally update { atPrompt = false }
    else if lock.withLock(over) then None
    else withPrompt(read)

  /** Interrupt the main thread's prompt read and wait for it to release the terminal. */
  private def takeTerminal(): Unit = if tui.menusAvailable then
    val mustWait = update:
      if atPrompt then
        terminalWaiters += 1
        tui.wake()
        true
      else false
    if mustWait then
      try await(!atPrompt || serverEnded)
      finally update { terminalWaiters -= 1 }

  @tailrec private def converse(): Unit =
    val goesOn = withPrompt(tui.readInput(promptText)) match
      case None => false
      case Some(Tui.Input.Woken(pasted)) =>
        images.keep(pasted)
        true
      case Some(Tui.Input.Sent(text, pasted)) => submit(text, pasted)
    if goesOn && !lock.withLock(over) then converse()

  private def modePrefix: String = state.map(_.mode).filter(_ != Tui.FullMode).fold("")(_ + " ")

  private def autoRejectLabel(seconds: Option[Int]): Option[String] = seconds.map:
    case 0 => "auto-reject"
    case n => s"auto-reject:${n}s"

  /** Prompt prefix showing non-full sandbox modes, active auto-reject, and any staged image count. */
  private def promptText: String =
    val count = images.count
    val autoRejectTag = autoRejectLabel(state.flatMap(_.autoRejectSeconds)).fold("")(_ + " ")
    val tag = autoRejectTag + (if count == 0 then "" else s"[${Format.plural(count, "image")}] ")
    s"$modePrefix$tag> "

  /** Handle a submitted prompt line; returns `false` if it ends the session. */
  private def submit(text: String, pasted: List[atc.protocol.ImageInfo]): Boolean =
    val line = text.trim
    if pasted.isEmpty && line.isEmpty then
      if images.count > 0 then
        tui.info(
          s"${Format.plural(images.count, "image")} staged — type a message to send, or /image clear to discard."
        )
      true
    // Common shell/editor exit words accepted out of habit (not listed in /help).
    else if pasted.isEmpty && QuitWords.contains(line.lowerCase) then false
    else if pasted.isEmpty && SlashCommand.isCommandLine(line) then command(line)
    else
      sendPrompt(text, images.staged ++ pasted)
      true

  private def sendPrompt(text: String, attached: List[atc.protocol.ImageInfo]): Unit =
    if attached.size > tui.maxImages then
      tui.error(
        s"Too many images (${attached.size}; at most ${tui.maxImages} allowed). Use /image rm or /image clear."
      )
    else
      images.clear()
      val sent = Option.when(attached.nonEmpty)(attached.map(_.attachment))
      sendRequest(id => ClientMessage.Prompt(text, sent, Some(id)))

  /** Handle terminal-local slash commands directly and forward all other commands to the server. */
  private def command(line: String): Boolean =
    import SlashCommand as Cmd
    SlashCommand.parse(line) match
      case Right((Cmd.Quit, _)) => false
      case other =>
        other match
          case Right((Cmd.Help, _)) => tui.showHelpSections(SlashCommand.helpSections(skillHelp))
          case Right((Cmd.Todos, _)) => tui.showTodosNow(todos)
          case Right((Cmd.Output, arg)) => showOutput(arg)
          case Right((Cmd.Image, arg)) => images.run(arg)
          case Right((Cmd.Run, arg)) =>
            val code = if arg.nonEmpty then arg else readCode()
            if code.trim.nonEmpty then sendRequest(id => ClientMessage.RunScala(code, Some(id)))
          // Forward staged images along with skill invocations.
          case Left(typed) if images.count > 0 && isSkill(typed) => sendPrompt(line, images.staged)
          case _ => sendRequest(id => ClientMessage.Command(line, Some(id)))
        true

  private def isSkill(typed: String): Boolean = state.exists(_.commands.exists(c => c.isSkill && c.name == typed))
  private def skillHelp: List[(String, String)] =
    state.fold(Nil)(_.commands.filter(_.isSkill).map(c => c.usage -> c.help))

  /** Read a multi-line Scala snippet after a bare `/run`; returns empty if cancelled. */
  private def readCode(): String =
    tui.info("Scala code; Enter on an empty line runs it, Ctrl-C cancels")
    tui.suggest(None) // suppress ghost text while editing code
    withPrompt(tui.readBlock(s"$modePrefix> ")).getOrElse("")

  /** `/output [number|last] [line]`: list retained tool results or show one starting at `line`. */
  private def showOutput(arg: String): Unit =
    val history = tui.outputHistory
    def positive(word: String): Boolean = word.toIntOption.exists(_ >= 1)
    SlashCommand.words(arg) match
      case Nil => if history.latest.isEmpty then tui.info("No retained tool output.") else tui.listOutput()
      case id :: line if (id.equalsIgnoreCase("last") || positive(id)) && line.size <= 1 && line.forall(positive) =>
        (if id.equalsIgnoreCase("last") then history.latest else history.get(id.toInt)) match
          case Some(entry) => tui.showOutput(entry, line.headOption.fold(1)(_.toInt))
          case None => tui.error("Output is unavailable. Use /output to list retained results.")
      case _ => tui.error("Use /output <number|last> [line], with a positive line number.")

  // ── requests ──────────────────────────────────────────────────────

  /** Send a tracked action whose `request_done` the next prompt waits for. */
  private def sendRequest(message: String => ClientMessage): Unit =
    val id = nextId()
    update { request = Some(id) }
    connection.send(message(id))

  /** Send an auxiliary request (`Complete` or `LoadImages`) and await its reply up to `millis`.
    * Aborts immediately if `takeTerminal` needs the terminal while at the prompt, avoiding deadlock
    * with `atc-events`. */
  private def ask(message: String => ClientMessage, millis: Long): Option[ServerEvent] =
    val id = nextId()
    update { replies(id) = None }
    connection.send(message(id))
    lock.withLock:
      try
        var left = TimeUnit.MILLISECONDS.toNanos(millis)
        while replies.get(id).flatten.isEmpty && !serverEnded && !(atPrompt && terminalWaiters > 0) && left > 0 do
          left = changed.awaitNanos(left)
        replies.get(id).flatten
      finally
        replies.remove(id)
        ()

  private def complete(words: List[String]): List[String] =
    words.headOption.filter(_ => words.size > 1).flatMap(SlashCommand.resolve) match
      case Some(SlashCommand.Image) => images.complete(words.tail)
      case Some(SlashCommand.Output) =>
        if words.size == 2 then "last" :: tui.outputHistory.ids.map(_.toString) else Nil
      case _ => ask(ClientMessage.Complete(_, words), CompletionMillis) match
          case Some(found: ServerEvent.Completions) => found.candidates
          case _ => Nil

  /** Forward mid-turn text as a steering message; reject slash commands locally so they do not
    * reach the model as plain text. */
  private def steer(line: String): Unit =
    if SlashCommand.isCommandLine(line) then
      val name = line.trim.takeWhile(!_.isWhitespace)
      tui.info(s"$name was not run: commands run between turns. Ctrl-C stops this turn.")
    else connection.send(ClientMessage.Steer(line))

  /** Handle Ctrl-C while waiting on the server: cancel the active turn once ready, or kill the
    * server process during startup or shutdown. */
  private def interrupt(): Unit =
    if ready.isEmpty || lock.withLock(leaving) then
      stopped = true
      server.destroy()
    else connection.send(ClientMessage.Cancel())

  // ── events ────────────────────────────────────────────────────────

  private def handle(event: ServerEvent): Unit =
    import ServerEvent.*
    event match
      case e: Ready => begin(e)
      case e: State => applyState(e)
      case RequestDone(id) => update(if request.contains(id) then request = None)
      case e: Completions => update(if replies.contains(e.requestId) then replies(e.requestId) = Some(e))
      case e: ImagesLoaded => update(if replies.contains(e.requestId) then replies(e.requestId) = Some(e))

      case TurnStart(_, source, _) => beginWork(source == "run")
      case e: TurnEnd =>
        val stats = Option.when(!ownCode):
          Tui.TurnStats(
            e.durationSeconds,
            e.toolCalls,
            e.usage.input + e.usage.output,
            e.context.tokens,
            e.context.window,
            TurnOutcome.values.find(_.label == e.label).getOrElse(TurnOutcome.Finished),
          )
        endWork(stats)
      case Status(text) => tui.status(text)
      case Thinking(delta, _) => tui.thinkingDelta(delta)
      case Delta(text, _) => tui.assistantDelta(text)
      case Note(text) => tui.assistantNote(text)
      case AssistantEnd() => tui.assistantEnd()
      case ToolStart(_, title, code, texts) => tui.toolStart(code, title, Tui.texts(texts), inlineOutput = ownCode)
      case ToolPrint(text, classified) => tui.agentPrint(text, classified)
      case CommandRunning(line) => tui.commandRunning(line)
      case CommandOutput(text) => tui.commandOutput(text)
      case e: FileChanged => tui.fileChanged(e)
      case e: ToolEnd => tui.toolEnd(atc.ui.ToolResult(e.success, e.output, e.error, e.modelOutput), e.millis)
      case InputAccepted(text, _) => tui.inputAccepted(text)
      case InputReturned(text, attached) =>
        attached.foreach(images.keep)
        tui.draft(text)
      case MonitorMessage(text) => tui.monitorMessage(text)
      case ProcessEvent(text) => tui.processEvent(text)
      case Todos(items) =>
        todos = items
        if tui.isBusy then tui.showTodos(items)
        else
          tui.resetTodos(items)
          if items.nonEmpty then tui.showTodosNow(items)

      case Title(title) => tui.nameTab(title)
      case Suggestion(text) => tui.suggest(text)
      case SessionCleared() =>
        forgetSession()
        tui.clearScreen()
      case HistoryRestored(_, messages, title) =>
        forgetSession()
        tui.showHistory(messages, title)
      case OpenPanel(panel) => state.foreach(showPanel(panel, _))

      case Info(message) => tui.info(message)
      case Success(message, _) => tui.success(message)
      case Warn(message) => tui.warn(message)
      case Error(message) =>
        if ready.isEmpty then endExplained = true
        tui.error(message)
      case OutputBlock(_, content, language) =>
        if language == "scala" then tui.showScala(content) else tui.println(content)

      case PromptCancelled(ids, _) => withdraw(ids)
      case q: (PermissionRequest | AskRequest | SkillRequest | ContinueRequest | TrustRequest | MenuRequest |
            ConfirmRequest | InputRequest) => enqueue(q)
      // Events meant for editor extensions with dedicated panels.
      case _: (SetupRequired | ConfigWritten | ProviderModels | ProviderSaved | ChatGptLoginStarted |
            ChatGptLoginResult | SessionsList | PathPolicy) => ()

  private def begin(event: ServerEvent.Ready): Unit =
    tui.maxImages = event.imageLimits.maxImagesPerMessage
    directory = event.cwd.split("[/\\\\]").lastOption.filter(_.nonEmpty).getOrElse(event.cwd)
    applyState(event.state)
    if !options.prompt then showBanner(event)
    update { ready = Some(event) }

  /** Enter active work (an agent turn, `/run`, or compaction) so the footer animates and Ctrl-C cancels. */
  private def beginWork(own: Boolean): Unit =
    val alreadyBusy = tui.isBusy
    update { turnOpen = true }
    if !alreadyBusy then takeTerminal()
    ownCode = own
    if !alreadyBusy then tui.beginTurn()

  private def endWork(stats: Option[Tui.TurnStats]): Unit =
    try if tui.isBusy || stats.isDefined then tui.endTurn(stats)
    finally update { turnOpen = false }

  private def applyState(next: ServerEvent.State): Unit =
    state = Some(next)
    todos = next.todos
    val model = next.model
    val effort = if model.effort.isEmpty || model.effort == DefaultEffort then "" else s" (${model.effort})"
    val warning = if model.unavailableReason.isDefined then " [unavailable]" else ""
    val autoRejectTag = autoRejectLabel(next.autoRejectSeconds).fold("")(" " + _)
    tui.setContext(next.mode + autoRejectTag, model.label + effort + warning, directory)
    tui.setContextUsage(next.context.tokens, next.context.window)
    tui.backgroundChanged(next.processes.count, next.monitors.count)
    tui.terminalTitle = next.terminalTitle
    tui.commandList = next.commands.map(c => Tui.CommandEntry(c.usage, c.help, c.aliases))
    if !options.prompt then
      next.settings.get("notifications").foreach(value => tui.notifier = Notifier.fromSetting(value))
    // Compaction runs outside `turn_start`/`turn_end`, so track busy transitions from `state` too.
    if next.busy && !tui.isBusy then beginWork(own = false)
    else if !next.busy && tui.isBusy then endWork(None)

  private def forgetSession(): Unit =
    todos = Nil
    tui.resetTodos()
    tui.clearOutputHistory()
    images.clear()

  /** Render `/cost` and `/perms` panels from the latest state snapshot. */
  private def showPanel(panel: String, now: ServerEvent.State): Unit = panel match
    case "cost" =>
      val threshold = now.settings.get("autoCompactThreshold").flatMap(_.toDoubleOption).getOrElse(0.0)
      tui.showCost(now.model.ref, now.usage, now.context, threshold)
    case "permissions" =>
      tui.showPermissions(
        now.mode,
        now.modeDescription,
        now.policy,
        now.sessionGrants,
        now.approveAll,
        now.autoRejectSeconds
      )
    case _ => ()

  private def showBanner(event: ServerEvent.Ready): Unit =
    import Tui.{BannerRow, BannerTone}
    val now = event.state
    val modeTone = now.mode match
      case Tui.ReadOnlyMode => BannerTone.Safe
      case Tui.FullMode => BannerTone.Caution
      case _ => BannerTone.Accent
    val skills = now.commands.filter(_.isSkill).map(_.name)
    val skillsShown = skills.take(8).mkString(", ") + (if skills.size > 8 then s" (+${skills.size - 8} more)" else "")
    val suggestions = tui.menusAvailable && now.settings.get("predictInput").contains("true")
    tui.banner(
      "ATC",
      event.version,
      "Agent with Tracked Capabilities",
      List(
        BannerRow("model", now.model.description, BannerTone.Accent),
        BannerRow("mode", now.mode, modeTone, s": ${now.modeDescription}"),
        BannerRow("directory", event.cwd),
      ) ++ now.autoRejectSeconds.map {
        case 0 => BannerRow("permissions", "requests auto-rejected without asking (/auto-reject)")
        case n =>
          BannerRow("permissions", s"unanswered requests auto-rejected after ${Format.seconds(n)} (/auto-reject)")
      } ++ Option.when(now.conventions.nonEmpty)(BannerRow("conventions", now.conventions.mkString(", ")))
        ++ Option.when(skills.nonEmpty)(BannerRow("skills", skillsShown))
        ++ now.classifiedModel.map(m => BannerRow("classified model", m.description, BannerTone.Caution))
        ++ Option.when(now.approveAll && now.autoRejectSeconds.isEmpty)(
          BannerRow("permissions", "every request approved without asking (--approve-all)", BannerTone.Warning)
        ),
      List(
        "/help" -> "commands",
        "Shift-Tab" -> "mode",
        "Ctrl-C" -> "interrupt",
        "Ctrl-O" -> "details",
        "Ctrl-D" -> "quit",
      ) ++ Option.when(suggestions)("Tab or →" -> "accept a suggestion"),
    )

  // ── questions ─────────────────────────────────────────────────────

  private val waiting = LinkedBlockingQueue[Option[Question]]()

  private def enqueue(question: Question): Unit =
    val id = idOf(question)
    update:
      questions += 1
      pendingQuestions += id
    waiting.put(Some(question))

  private def withdraw(ids: List[String]): Unit = update:
    for id <- ids if pendingQuestions.contains(id) do withdrawn += id
    if shownQuestion.exists(ids.contains) then tui.dismissPopup()

  /** Display queued server prompts sequentially; exits cleanly on `None` when the server ends. */
  private def answerQuestions(): Unit =
    var running = true
    while running do
      waiting.take().nn match
        case None => running = false
        case Some(question) =>
          val id = idOf(question)
          val active = lock.withLock(!withdrawn.contains(id) && !serverEnded)
          if active then
            takeTerminal()
            val wanted = update:
              if withdrawn.contains(id) || serverEnded then false
              else
                shownQuestion = Some(id)
                tui.clearDismissal()
                true
            if wanted then
              val reply =
                try show(question)
                catch
                  case NonFatal(e) =>
                    Debug.trace(e)
                    ClientMessage.Cancel() // cancel the server prompt so it does not wait forever
              val stillWanted = update:
                shownQuestion = None
                tui.clearDismissal()
                !withdrawn.contains(id)
              if stillWanted then connection.send(reply)
          update:
            pendingQuestions -= id
            withdrawn -= id
            questions -= 1

  private def show(question: Question): ClientMessage =
    import ServerEvent.*
    question match
      case q: PermissionRequest =>
        val answer = tui.askPermissionAnswer(q)
        val (decision, instructions) = answer.decision.answer
        ClientMessage.PermissionResponse(q.id, decision, instructions, answer.hosts)
      case q: SkillRequest =>
        val (decision, instructions) = tui.confirmSkill(q).answer
        ClientMessage.SkillResponse(q.id, decision, instructions)
      case q: AskRequest => q.startupRememberLabel match
          case Some(remember) =>
            q.detail.foreach(tui.preview)
            val chosen = tui.chooseWithToggle(q.question, q.options, remember)
            ClientMessage.AskResponse(
              q.id,
              chosen.flatMap((index, _) => q.options.lift(index)),
              chosen.exists(_._2),
            )
          case None => ClientMessage.AskResponse(q.id, tui.askUser(q.question, q.options, q.multiple))
      case q: ContinueRequest => ClientMessage.ContinueResponse(q.id, tui.confirmMoreToolCalls(q.used, q.budget))
      case q: TrustRequest => ClientMessage.TrustResponse(q.id, askTrust(q))
      case q: MenuRequest =>
        val selected =
          if q.multiple then tui.chooseMany(q.title, q.options, q.checked.toSet).map(_.toList.sorted)
          else tui.chooseIndex(q.title, q.options, q.initial).map(List(_))
        ClientMessage.MenuResponse(q.id, selected)
      case q: ConfirmRequest => ClientMessage.ConfirmResponse(q.id, tui.confirm(q.question))
      case q: InputRequest =>
        ClientMessage.InputResponse(q.id, if q.secret then tui.askSecret(q.question) else tui.askText(q.question))

  private def askTrust(q: ServerEvent.TrustRequest): String =
    val status = if q.changed then "has changed since you trusted it" else "is not yet trusted"
    tui.warn(s"The ${q.what} ${q.configPath} $status. This file:")
    q.diff.foreach(row => tui.diffLine(row.map(Tui.DiffSpan.of)))
    q.notes.foreach(tui.info)
    val question = "Trust this project's config?"
    // Pre-select "Run without these grants" so pressing Enter blindly never trusts an unread config.
    val answers = List("Trust it" -> "trust", "Run without these grants" -> "without", "Quit" -> "quit")
    if tui.menusAvailable then
      tui.chooseIndex(question, answers.map(_._1), initial = 1, escape = "run without")
        .fold("without")(index => answers(index)._2)
    else if tui.confirm(question) then "trust"
    else "without"

private object TerminalClient:
  import ServerEvent.*
  private type Question =
    PermissionRequest | AskRequest | SkillRequest | ContinueRequest | TrustRequest | MenuRequest | ConfirmRequest |
      InputRequest

  private def idOf(question: Question): String = question match
    case q: PermissionRequest => q.id
    case q: AskRequest => q.id
    case q: SkillRequest => q.id
    case q: ContinueRequest => q.id
    case q: TrustRequest => q.id
    case q: MenuRequest => q.id
    case q: ConfirmRequest => q.id
    case q: InputRequest => q.id

  /** Common bare exit words accepted like `/quit`. */
  private val QuitWords: Set[String] = Set(":q", "exit", "quit")
  private val DefaultEffort = "default"
  /** Timeouts for Tab completions and image loading requests. */
  private val CompletionMillis = 2_000L
  private val ImageMillis = 60_000L
