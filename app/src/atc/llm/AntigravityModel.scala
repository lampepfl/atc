package atc.llm

import atc.Debug
import atc.config.{ModelConfig, ModelSpec, Tokens}

import java.io.IOException
import java.util.Locale
import scala.annotation.tailrec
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
  launch: AntigravityCli.LaunchSpec => CliProcess.Handle,
) extends CliSessionModel[AntigravityModel.Handle](spec, AntigravityModel.Efforts):
  def this(spec: ModelSpec, hiddenEnv: => Set[String] = Set.empty) =
    this(spec, args => AntigravityCli.launch(args, hiddenEnv))

  import AntigravityModel.*

  val providerKey: String = "antigravity"
  protected val sessionLabel: String = "Antigravity"
  protected val closedMessage: String = "AntigravityModel has been closed"

  protected def readResponse(
    handle: Handle,
    sink: StreamSink,
    cancelled: () => Boolean,
    native: Option[NativeTurn],
    fromToolResults: Boolean,
  ): Completion = read(handle.cli, sink, cancelled, native, cumulativeUsage = fromToolResults)

  /** Read one response: until an MCP tool call arrives, or until the ACP prompt turn ends. */
  private def read(
    cli: AntigravityCli,
    sink: StreamSink,
    cancelled: () => Boolean,
    native: Option[NativeTurn],
    cumulativeUsage: Boolean = false,
  ): Completion =
    val text = StringBuilder()
    var thought = 0
    var inText = false

    def done(
      calls: List[ToolCall],
      usage: TokenUsage,
      reason: String,
      stop: CompletionStop,
      calibrateContext: Boolean = true,
    ): Completion =
      Debug.log(s"$ref: stop=$reason calls=${calls.size} thinking chars=$thought")
      Completion(text.toString, calls, native, usage, reason, stop, calibrateContext = calibrateContext)

    @tailrec
    def loop(): Completion =
      if cancelled() then throw CancelledException()
      cli.next() match
        case AntigravityCli.Event.Update(update) =>
          SdkJson.strField(update, "sessionUpdate") match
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
                  Providers.appendBlock(text, t)
                else text.append(t)
                sink.text(t)
            case Some("tool_call")
                if SdkJson.strField(update, "name").contains(AntigravityCli.WebSearchTool) =>
              inText = false
              sink.note("web search")
            case _ => ()
          loop()
        case AntigravityCli.Event.ToolCallEvent(call) =>
          done(List(call), TokenUsage(), "tool_use", CompletionStop.Complete)
        case AntigravityCli.Event.TurnFinished(stop, usage) =>
          // After tool calls, ACP reports cumulative turn input tokens rather than a single request's context size.
          done(Nil, usage, stop, stopOf(stop), calibrateContext = !cumulativeUsage)
        case AntigravityCli.Event.TurnError(code, message) =>
          if AntigravityCli.isAuthError(code, message) then throw IOException(AntigravityCli.AuthErrorMessage)
          else throw IOException(s"Antigravity: $message")

    loop()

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
      val sessionId = SdkJson.strField(sess, "sessionId").getOrElse("")
      models(spec, sess, id => queryEfforts(cli, sessionId, id))
    finally cli.close()

  protected def startSession(system: String, tools: List[ToolSpec], thinking: Boolean): Handle =
    val allowSearch = searches(tools)
    val cli = AntigravityCli.start(
      launch(AntigravityCli.LaunchSpec(arguments(tools.nonEmpty), system, allowSearch)),
      tools,
      allowSearch,
    )
    var initialized = false
    try
      cli.initialize()
      val sess = cli.newSession()
      val sessionId = SdkJson.strField(sess, "sessionId").getOrElse(
        throw IOException("Antigravity did not return a session id")
      )
      val levels = selectModel(cli, sessionId, sess)
      selectEffort(cli, sessionId, levels, thinking)
      initialized = true
      Handle(cli, sessionId)
    finally if !initialized then cli.close()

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
      effort.flatMap(e => availableLevels.find(_.equalsIgnoreCase(e))).foreach: level =>
        cli.setConfigOption(sessionId, "thought_level", level)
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
  private val AllowedEfforts: Set[String] = ModelConfig.ReasoningEfforts.toSet

  /** Running ACP client paired with its active ACP session id. */
  private[llm] final class Handle(val cli: AntigravityCli, val sessionId: String) extends CliSessionModel.SessionHandle:
    def isHealthy: Boolean = cli.isHealthy
    override def canAnswer(callIds: List[String]): Boolean = cli.canAnswer(callIds)
    def prompt(text: String, images: List[ImageInput]): Unit = cli.prompt(sessionId, text, images)
    def answer(result: ToolResult): Unit = cli.answer(result)
    def close(): Unit = cli.close()

  private final case class SelectOption(value: String, name: Option[String])

  private def chunkText(update: ujson.Value): Option[String] =
    SdkJson.field(update, "content").flatMap(SdkJson.strField(_, "text")).filter(_.nonEmpty)

  /** Normalize an ACP `stopReason`: `"cancelled"` and `"max_turn_requests"` ended the turn
    * before the model finished, so they must not count as a complete answer. */
  private def stopOf(reason: String): CompletionStop =
    reason.trim.toLowerCase(Locale.ROOT).replace('-', '_') match
      case "cancelled" | "max_turn_requests" => CompletionStop.Incomplete
      case _ => CompletionStop.fromReason(reason)

  private def lowestEffort(levels: List[String]): Option[String] =
    ModelConfig.ReasoningEfforts.flatMap(e => levels.find(_.equalsIgnoreCase(e))).headOption
      .orElse(levels.headOption)

  private def configOptions(response: ujson.Value, id: String): List[SelectOption] =
    val options =
      for
        configs <- SdkJson.arrField(response, "configOptions")
        entry <- configs.find(c => SdkJson.strField(c, "id").contains(id))
        opts <- SdkJson.arrField(entry, "options")
      yield opts.flatMap: o =>
        SdkJson.strField(o, "value").filter(_.nonEmpty).map: v =>
          SelectOption(v, SdkJson.strField(o, "name").flatMap(Providers.singleLine))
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
        val valid = Providers.validEfforts(efforts(opt.value), AllowedEfforts).getOrElse(Nil)
        spec.listed(
          opt.value,
          spec.settings.copy(
            displayName = opt.name,
            efforts = Some(valid),
          ),
        )
    else
      val available =
        for
          m <- SdkJson.field(sess, "models")
          arr <- SdkJson.arrField(m, "availableModels")
        yield arr
      available.getOrElse(Nil).flatMap: m =>
        SdkJson.strField(m, "modelId").filter(_.nonEmpty).map: id =>
          val window = SdkJson.numField(m, "contextWindow").map(_.toLong).flatMap(Tokens.from)
          spec.listed(
            id,
            spec.settings.copy(
              displayName = SdkJson.strField(m, "name").flatMap(Providers.singleLine),
              efforts = Some(Nil),
              contextWindow = spec.settings.contextWindow.orElse(window),
            ),
          )
