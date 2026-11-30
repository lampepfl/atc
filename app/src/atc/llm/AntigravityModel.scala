package atc.llm

import atc.Debug
import atc.config.{ModelSpec, Tokens}

import java.io.IOException
import java.util.concurrent.atomic.AtomicLong
import scala.util.control.NonFatal

/** Gemini and Antigravity models through the user's own Antigravity CLI (`"api": "antigravity"`).
  * The CLI runs as an ACP (`agy acp`) stdio server in an isolated temporary directory with a
  * custom agent definition that disables built-in file, shell, browser and subagent tools (leaving
  * only `search_web` when `webSearch` is on), and ATC's tools are offered through an authenticated
  * in-process loopback Streamable HTTP MCP server. ATC never reads the CLI's credentials.
  *
  * The CLI runs its own agent loop; ATC's stays in charge. Each MCP `tools/call` pauses its HTTP
  * response and returns as a completion to ATC's agent loop, and the next [[complete]] answers it
  * with the result the sandbox produced. One CLI process serves a conversation while each request
  * extends the history the process has seen. Any other history (compaction, a context cut, an
  * interrupt, a model switch, a restored session), or another system prompt, tool list, effort or
  * web search setting, starts a new process given the history as a transcript. */
final class AntigravityModel(
  spec: ModelSpec,
  launch: AntigravityCli.LaunchSpec => AntigravityCli.Process,
) extends SpecModel(spec, AntigravityModel.Efforts):
  def this(spec: ModelSpec) = this(spec, AntigravityCli.launch)

  import AntigravityModel.*

  val providerKey: String = "antigravity"

  /** What a CLI process was started with. System prompt and web search are written into its custom agent. */
  private final case class Setup(system: String, tools: List[ToolSpec], effort: Option[String], webSearch: Boolean)

  /** A CLI process, its ACP session id, and the conversation it holds. */
  private final class Session(val cli: AntigravityCli, val sessionId: String, val setup: Setup):
    /** The history of the last request, which the CLI has seen. */
    var seen: List[Msg] = Nil
    /** Marks the assistant turn that answered it. */
    var reply: Option[Turn] = None
    /** Pending MCP tool call ids the CLI is waiting on. */
    var pending: List[String] = Nil

  /** What a request sends to its session. */
  private enum Input:
    case Prompt(text: String)
    case Results(results: List[ToolResult])

  private var session: Option[Session] = None

  override def close(): Unit = synchronized(end(session))

  private def end(ending: Option[Session]): Unit = synchronized:
    ending.foreach(_.cli.close())
    if session == ending then session = None

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    val setup = Setup(system, tools, effort, webSearch)
    val continued = synchronized(session.filter(_.setup == setup).flatMap(s => continuation(s, history).map(s -> _)))
    val (active, input) = continued.getOrElse:
      Debug.log(s"$ref: new Antigravity session for ${history.size} messages")
      synchronized(end(session))
      val (cli, sessionId) = start(system, tools, thinking = true)
      val started = Session(cli, sessionId, setup)
      synchronized { session = Some(started) }
      started -> Input.Prompt(ClaudeCodeModel.transcript(history))
    val guard = Guard(() => end(Some(active)))
    try
      ModelRequest.withResource(guard): _ =>
        input match
          case Input.Prompt(text) => active.cli.prompt(active.sessionId, text)
          case Input.Results(results) => results.foreach(active.cli.answer)
        val turn = Turn(Turns.incrementAndGet())
        val completion = read(active.cli, sink, cancelled, Some(NativeTurn(providerKey, ref, turn)))
        active.seen = history
        active.reply = Some(turn)
        active.pending = completion.toolCalls.map(_.id)
        guard.finished = true
        completion
    catch
      case e =>
        end(Some(active))
        throw e

  /** What `history` adds to what `s` has seen, when that is something the CLI can continue with:
    * the results of the calls it waits on, or the next user message after a finished answer. */
  private def continuation(s: Session, history: List[Msg]): Option[Input] =
    val seen = s.seen.length
    if !s.cli.isHealthy || seen == 0 || history.length <= seen + 1 || !history.startsWith(s.seen) then None
    else
      history(seen) match
        case Msg.Assistant(_, _, native) if s.reply.exists(r => native.exists(_.payload == r)) =>
          history.drop(seen + 1) match
            case List(Msg.ToolResults(results))
                if s.pending.nonEmpty && results.map(_.callId).toSet == s.pending.toSet &&
                  s.cli.canAnswer(s.pending) =>
              Some(Input.Results(results))
            case added if s.pending.isEmpty && added.forall(userText(_).isDefined) =>
              Some(Input.Prompt(added.flatMap(userText).mkString("\n\n")))
            case _ => None
        case _ => None

  /** Read one response: until an MCP tool call arrives, or until the ACP prompt turn ends. */
  private def read(cli: AntigravityCli, sink: StreamSink, cancelled: () => Boolean, native: Option[NativeTurn])
    : Completion =
    val text = StringBuilder()
    var thought = 0
    var inText = false
    var result: Option[Completion] = None
    while result.isEmpty do
      if cancelled() then throw CancelledException()
      cli.next() match
        case AntigravityCli.Event.Update(update) =>
          AntigravityCli.string(update, "sessionUpdate") match
            case Some("agent_thought_chunk") =>
              inText = false
              chunkText(update).foreach: t =>
                thought += t.length
                sink.thinking(t)
            case Some("agent_message_chunk") =>
              chunkText(update).foreach: t =>
                if !inText then
                  sink.note("") // a new text block
                  inText = true
                text.append(t)
                sink.text(t)
            case Some("tool_call")
                if AntigravityCli.string(update, "name").contains(AntigravityCli.WebSearchTool) =>
              inText = false
              sink.note("web search")
            case _ => ()
        case AntigravityCli.Event.ToolCallEvent(call) =>
          result =
            Some(Completion(text.toString, List(call), native, TokenUsage(), "tool_use", CompletionStop.Complete))
        case AntigravityCli.Event.TurnFinished(stop, usage) =>
          result = Some(Completion(text.toString, Nil, native, usage, stop, stopOf(stop)))
        case AntigravityCli.Event.TurnError(code, message) =>
          if AntigravityCli.isAuthError(code, message) then throw IOException(AntigravityCli.AuthErrorMessage)
          else throw IOException(s"Antigravity: $message")
    val done = result.get
    Debug.log(s"$ref: stop=${done.stopReason} calls=${done.toolCalls.size} thinking chars=$thought")
    done

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    val (cli, sessionId) = start(system.getOrElse(Providers.DefaultInstructions), Nil, thinking)
    try
      cli.prompt(sessionId, prompt)
      val completion = read(cli, StreamSink(_ => ()), () => false, None)
      Reply(completion.text, completion.usage)
    finally cli.close()

  /** The models Antigravity offers the signed-in account, from `session/new`, with each model's
    * supported thinking levels queried via `session/set_config_option`. Makes no LLM requests. */
  private[atc] def listModels(): List[ModelSpec] =
    val allowSearch = false
    val cli = AntigravityCli.start(
      launch(AntigravityCli.LaunchSpec(arguments(withTools = false), Providers.DefaultInstructions, allowSearch)),
      Nil,
      allowSearch,
    )
    try
      cli.initialize()
      val sess = cli.newSession()
      val sessionId = AntigravityCli.string(sess, "sessionId").getOrElse("")
      models(spec, sess, id => queryEfforts(cli, sessionId, id))
    finally cli.close()

  private def start(system: String, tools: List[ToolSpec], thinking: Boolean): (AntigravityCli, String) =
    val allowSearch = searches(tools)
    val cli = AntigravityCli.start(
      launch(AntigravityCli.LaunchSpec(arguments(tools.nonEmpty), system, allowSearch)),
      tools,
      allowSearch,
    )
    try
      cli.initialize()
      val sess = cli.newSession()
      val sessionId = AntigravityCli.string(sess, "sessionId").getOrElse(
        throw IOException("Antigravity did not return a session id")
      )
      val levels = selectModel(cli, sessionId, sess)
      selectEffort(cli, sessionId, levels, thinking)
      (cli, sessionId)
    catch
      case e =>
        cli.close()
        throw e

  /** Select `modelId` via `session/set_config_option` when it matches a base model id, returning
    * the `thought_level` values that model supports; otherwise fall back to `session/set_model`
    * for explicit variant slugs such as `gemini-4-neon-high` (returning `Nil`). */
  private def selectModel(cli: AntigravityCli, sessionId: String, sess: ujson.Value): List[String] =
    if modelId.isEmpty then thoughtLevelsOf(sess)
    else
      val baseOptions = configOptions(sess, "model")
      baseOptions.find(_.value.equalsIgnoreCase(modelId)) match
        case Some(opt) =>
          val updated = cli.setConfigOption(sessionId, "model", opt.value)
          thoughtLevelsOf(updated)
        case None =>
          cli.setModel(sessionId, modelId)
          Nil

  private def selectEffort(
    cli: AntigravityCli,
    sessionId: String,
    availableLevels: List[String],
    thinking: Boolean,
  ): Unit =
    if !thinking || settings.thinking.contains(false) then
      lowestEffort(availableLevels).foreach(cli.setConfigOption(sessionId, "thought_level", _))
    else
      effort.foreach: e =>
        if availableLevels.contains(e) then
          cli.setConfigOption(sessionId, "thought_level", e)
          ()

  private def arguments(withTools: Boolean): List[String] =
    List(
      "acp",
      "--agent",
      AntigravityCli.AgentName,
      "--include-default-customizations=false",
      "--disable-telemetry",
    ) ++ Option.when(withTools)("--process-per-session")

private[atc] object AntigravityModel:
  /** The thinking levels Antigravity models take, lowest first. */
  val Efforts: List[String] = List("low", "medium", "high", "xhigh", "max")

  /** Marks an assistant turn an ACP session produced; the payload of its [[NativeTurn]]. */
  final case class Turn(id: Long)
  private val Turns = AtomicLong()

  /** Ends a CLI session when a cancelled request closes it before it finished. */
  private final class Guard(onCancel: () => Unit) extends AutoCloseable:
    @volatile var finished = false
    def close(): Unit = if !finished then onCancel()

  private final case class SelectOption(value: String, name: Option[String])

  private def userText(m: Msg): Option[String] = m match
    case Msg.User(text) => Some(text)
    case Msg.Continuation(text) => Some(text)
    case _ => None

  private def chunkText(update: ujson.Value): Option[String] =
    update.objOpt.flatMap(_.get("content")).flatMap(AntigravityCli.string(_, "text")).filter(_.nonEmpty)

  /** Normalize an ACP `stopReason`: `"cancelled"` and `"max_turn_requests"` ended the turn
    * before the model finished, so they must not count as a complete answer. */
  private def stopOf(reason: String): CompletionStop =
    reason.trim.toLowerCase(java.util.Locale.ROOT).replace('-', '_') match
      case "cancelled" | "max_turn_requests" => CompletionStop.Incomplete
      case _ => CompletionStop.fromReason(reason)

  private def lowestEffort(levels: List[String]): Option[String] =
    Efforts.find(levels.contains).orElse(levels.headOption)

  private def configOptions(response: ujson.Value, id: String): List[SelectOption] =
    val options =
      for
        configs <- response.objOpt.flatMap(_.get("configOptions")).flatMap(_.arrOpt)
        entry <- configs.find(c => AntigravityCli.string(c, "id").contains(id))
        opts <- entry.objOpt.flatMap(_.get("options")).flatMap(_.arrOpt)
      yield opts.toList.flatMap: o =>
        AntigravityCli.string(o, "value").filter(_.nonEmpty).map: v =>
          SelectOption(v, AntigravityCli.string(o, "name").map(_.trim).filter(_.nonEmpty))
    options.getOrElse(Nil)

  private def thoughtLevelsOf(response: ujson.Value): List[String] =
    configOptions(response, "thought_level").map(_.value)

  private def queryEfforts(cli: AntigravityCli, sessionId: String, id: String): List[String] =
    try configOptions(cli.setConfigOption(sessionId, "model", id), "thought_level").map(_.value)
    catch
      case NonFatal(e) =>
        Debug.log(s"antigravity: no thinking levels for $id: ${Debug.message(e)}")
        Nil

  /** The models of a `session/new` answer, as listed models of `spec`'s provider, with the
    * thinking levels `efforts` reports for each base model id. Falls back to `models.availableModels`
    * when `configOptions` has no `model` entry. */
  private[atc] def models(spec: ModelSpec, sess: ujson.Value, efforts: String => List[String]): List[ModelSpec] =
    val fromConfig = configOptions(sess, "model")
    if fromConfig.nonEmpty then
      fromConfig.map: opt =>
        spec.listed(
          opt.value,
          spec.settings.copy(
            displayName = opt.name,
            efforts = Some(efforts(opt.value)),
            contextWindow = spec.settings.contextWindow,
          ),
        )
    else
      val available =
        for
          m <- sess.objOpt.flatMap(_.get("models"))
          arr <- m.objOpt.flatMap(_.get("availableModels")).flatMap(_.arrOpt)
        yield arr.toList
      available.getOrElse(Nil).flatMap: m =>
        AntigravityCli.string(m, "modelId").filter(_.nonEmpty).map: id =>
          val window = m.objOpt.flatMap(_.get("contextWindow")).flatMap(_.numOpt).map(_.toLong).flatMap(Tokens.from)
          spec.listed(
            id,
            spec.settings.copy(
              displayName = AntigravityCli.string(m, "name").map(_.trim).filter(_.nonEmpty),
              efforts = Some(Nil),
              contextWindow = spec.settings.contextWindow.orElse(window),
            ),
          )
