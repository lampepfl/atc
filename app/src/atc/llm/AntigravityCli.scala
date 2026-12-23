package atc.llm

import atc.Main
import atc.concurrent.StateRef
import atc.llm.SdkJson.{arrField, field, numField, strField}
import atc.platform.PlatformPath./

import ox.channels.{Channel, ChannelClosed}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.Locale
import java.util.concurrent.CompletableFuture
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import java.util.concurrent.locks.ReentrantLock

/** One running `agy acp` speaking the Agent Client Protocol (ACP) v1 over stdio JSON-RPC.
  *
  * A reader thread handles JSON-RPC responses and server-to-client permission requests, and
  * queues `session/update` notifications and prompt completions for [[next]]. When tools are
  * offered, an in-process loopback Streamable HTTP MCP server ([[AntigravityMcp]]) exposes
  * them to the CLI; each incoming `tools/call` is queued as [[AntigravityCli.Event.ToolCallEvent]]
  * and its HTTP response waits until [[answer]] supplies the result ATC's sandbox produced. */
private[atc] final class AntigravityCli private (
  process: CliProcess.Handle,
  allowedTools: Set[String],
  allowWebSearch: Boolean,
  mcp: Option[AntigravityMcp],
):
  import AntigravityCli.*

  private final case class State(
    replies: Map[Int, CompletableFuture[ujson.Value]] = Map.empty,
    promptRequest: Option[Int] = None,
    pendingCalls: Map[String, CompletableFuture[ToolResult]] = Map.empty,
    gone: Boolean = false,
    desynced: Boolean = false,
    ended: Boolean = false,
  ):
    def isHealthy: Boolean = !ended && !gone && !desynced

  private val events = Channel.unlimited[Event]
  private val nextId = AtomicInteger(0)
  private val state = StateRef(State())
  private val sendLock = ReentrantLock()

  /** Whether this session is still alive and synchronized with ATC's agent loop. */
  def isHealthy: Boolean = state.get.isHealthy

  /** Whether every tool call id in `callIds` is still waiting on this session's MCP server. */
  def canAnswer(callIds: List[String]): Boolean =
    val s = state.get
    s.isHealthy && callIds.forall(s.pendingCalls.contains)

  /** The loopback MCP server endpoint passed to `session/new`, when tools are offered. */
  def mcpEndpoint: Option[AntigravityMcp.Endpoint] = mcp.map(_.endpoint)

  /** The isolated workspace directory the CLI runs in, passed as `cwd` to `session/new`. */
  def workspace: String = process.directory.toAbsolutePath.nn.toString

  private def begin(): Unit =
    NdjsonTransport.startReader(
      threadName = "atc-antigravity",
      logTag = "antigravity",
      in = process.output,
      isEnded = () => state.get.ended,
      onMessage = receive,
      onFinish = () => finish(err => Option(err.getOrElse(exited()).getMessage).getOrElse("Antigravity exited")),
    )

  /** ACP `initialize` handshake. */
  def initialize(): ujson.Value =
    request(
      "initialize",
      ujson.Obj(
        "protocolVersion" -> 1,
        "clientCapabilities" -> ujson.Obj(),
        "clientInfo" -> ujson.Obj("name" -> "atc", "version" -> Main.Version),
      ),
    )

  /** Start a new ACP session in `workspace`, attaching our loopback MCP server if tools are offered. */
  def newSession(): ujson.Value =
    val servers = mcpEndpoint.toList.map: ep =>
      ujson.Obj(
        "type" -> "http",
        "name" -> Server,
        "url" -> ep.url,
        "headers" -> ujson.Arr(ujson.Obj("name" -> "Authorization", "value" -> s"Bearer ${ep.token}")),
      )
    try
      request(
        "session/new",
        ujson.Obj("cwd" -> workspace, "mcpServers" -> ujson.Arr.from(servers)),
      )
    catch
      case e: RpcError if isAuthError(e) =>
        throw IOException(AuthErrorMessage, e)

  /** Set a session config option (`model` or `thought_level`). Returns the updated config options. */
  def setConfigOption(sessionId: String, configId: String, value: String): ujson.Value =
    request(
      "session/set_config_option",
      ujson.Obj("sessionId" -> sessionId, "configId" -> configId, "value" -> value),
    )

  /** Set the session model by explicit variant id (`session/set_model`). */
  def setModel(sessionId: String, modelId: String): Unit =
    request("session/set_model", ujson.Obj("sessionId" -> sessionId, "modelId" -> modelId))
    ()

  /** Start a model turn (`session/prompt`). Its updates and final result arrive via [[next]]. */
  def prompt(sessionId: String, text: String, images: List[ImageInput] = Nil): Unit =
    val id = nextId.incrementAndGet()
    val rejected = state.modify: s =>
      if s.ended || s.gone then (s, true)
      else (s.copy(promptRequest = Some(id)), false)
    if rejected then throw exited()
    val blocks =
      if images.isEmpty then ujson.Arr(ujson.Obj("type" -> "text", "text" -> text))
      else
        val out = List.newBuilder[ujson.Value]
        if text.nonEmpty then out += ujson.Obj("type" -> "text", "text" -> text)
        images.foreach: img =>
          out += ujson.Obj("type" -> "image", "data" -> img.data, "mimeType" -> img.mediaType)
        ujson.Arr.from(out.result())
    val message = ujson.Obj(
      "jsonrpc" -> "2.0",
      "id" -> id,
      "method" -> "session/prompt",
      "params" -> ujson.Obj(
        "sessionId" -> sessionId,
        "prompt" -> blocks,
      ),
    )
    try send(message)
    catch
      case _: IOException =>
        state.update(s => if s.promptRequest.contains(id) then s.copy(promptRequest = None) else s)
        throw exited()

  /** Deliver the result of a pending MCP tool call. */
  def answer(result: ToolResult): Unit =
    val waiting = state.modify: s =>
      s.pendingCalls.get(result.callId) match
        case some @ Some(_) => (s.copy(pendingCalls = s.pendingCalls - result.callId), some)
        case None => (s, None)
    waiting.foreach(_.complete(result))

  /** Register an incoming tool call (called by [[AntigravityMcp]] or tests) and return the future
    * that completes once [[answer]] supplies its result. */
  private[atc] def enqueueToolCall(call: ToolCall): CompletableFuture[ToolResult] =
    val future = CompletableFuture[ToolResult]()
    val rejected = state.modify: s =>
      if s.ended || s.gone then (s, Some("Session closed before tool could run."))
      else if s.promptRequest.isEmpty then (s, Some("ATC runs its tools only within a model turn."))
      else (s.copy(pendingCalls = s.pendingCalls.updated(call.id, future)), None)
    rejected match
      case Some(reason) => future.complete(ToolResult(call.id, reason, isError = true))
      case None =>
        val _ = events.sendOrClosed(Event.ToolCallEvent(call))
    future

  /** The next event from the CLI or MCP server, waiting for it. Throws `IOException` once the CLI has exited. */
  def next(): Event = events.receiveOrClosed() match
    case _: ChannelClosed => throw exited()
    case event: Event => event

  private def exited(): IOException = NdjsonTransport.exited("Antigravity", process.diagnostics)

  def close(): Unit =
    state.update(_.copy(ended = true))
    finish(_ => "Cancelled.")
    process.stop()
    mcp.foreach(_.close())

  private def finish(callReason: Option[IOException] => String): Unit =
    val (alreadyGone, waitingReplies, waitingCalls) = state.modify: s =>
      if s.gone then (s, (true, Nil, Nil))
      else
        (
          s.copy(gone = true, promptRequest = None, replies = Map.empty, pendingCalls = Map.empty),
          (false, s.replies.values.toList, s.pendingCalls.toList),
        )
    if !alreadyGone then
      val _ = events.doneOrClosed()
      if waitingReplies.nonEmpty then
        val err = exited()
        waitingReplies.foreach(_.completeExceptionally(err))
        if waitingCalls.nonEmpty then
          val reason = callReason(Some(err))
          waitingCalls.foreach((id, f) => f.complete(ToolResult(id, reason, isError = true)))
      else if waitingCalls.nonEmpty then
        val reason = callReason(None)
        waitingCalls.foreach((id, f) => f.complete(ToolResult(id, reason, isError = true)))

  private def request(method: String, params: ujson.Obj): ujson.Value =
    val id = nextId.incrementAndGet()
    val done = CompletableFuture[ujson.Value]()
    val rejected = state.modify: s =>
      if s.ended || s.gone then (s, true)
      else (s.copy(replies = s.replies.updated(id, done)), false)
    if rejected then throw exited()
    try
      val message = ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "method" -> method, "params" -> params)
      send(message)
      NdjsonTransport.awaitReply(
        done,
        RequestTimeoutSeconds,
        IOException(s"Antigravity did not answer its $method request"),
      )
    finally state.update(s => s.copy(replies = s.replies - id))

  private def send(message: ujson.Value): Unit =
    NdjsonTransport.send(process.input, sendLock, message, exited())

  private def receive(message: ujson.Value): Unit = message.objOpt.foreach: obj =>
    val method = obj.get("method").flatMap(_.strOpt)
    val id = obj.get("id").filterNot(_.isNull)
    (method, id) match
      case (Some(m), Some(reqId)) => handleServerRequest(reqId, m, obj.getOrElse("params", ujson.Obj()))
      case (Some("session/update"), None) =>
        for
          params <- obj.get("params").flatMap(_.objOpt)
          update <- params.get("update")
        do
          val _ = events.sendOrClosed(Event.Update(update))
      case (None, Some(respId)) =>
        respId.numOpt
          .filter(n => n.isWhole && n >= Int.MinValue && n <= Int.MaxValue)
          .map(_.toInt)
          .foreach(handleResponse(_, obj))
      case _ => ()

  private def handleResponse(id: Int, obj: collection.Map[String, ujson.Value]): Unit =
    val (isPrompt, orphanedCalls) = state.modify: s =>
      if s.promptRequest.contains(id) then
        if s.pendingCalls.nonEmpty then
          (s.copy(promptRequest = None, desynced = true, pendingCalls = Map.empty), (true, s.pendingCalls.toList))
        else (s.copy(promptRequest = None), (true, Nil))
      else (s, (false, Nil))
    if orphanedCalls.nonEmpty then
      orphanedCalls.foreach: (callId, future) =>
        future.complete(ToolResult(
          callId,
          "Antigravity ended the turn before the tool result arrived.",
          isError = true,
        ))
    val result = obj.get("result").filterNot(_.isNull).getOrElse(ujson.Obj())
    if isPrompt then
      parseError(obj, "the request failed") match
        case Some((code, msg)) =>
          val _ = events.sendOrClosed(Event.TurnError(code, msg))
        case None =>
          val stop = result.strField("stopReason").getOrElse("end_turn")
          val usage = result.field("usage").map(usageOf).getOrElse(TokenUsage())
          val _ = events.sendOrClosed(Event.TurnFinished(stop, usage))
    else
      state.get.replies.get(id).foreach: done =>
        parseError(obj, "request failed") match
          case Some((code, msg)) => done.completeExceptionally(RpcError(code, msg))
          case None => done.complete(result)

  private def parseError(obj: collection.Map[String, ujson.Value], fallback: String): Option[(Int, String)] =
    obj.get("error").filterNot(_.isNull).map: err =>
      val code = err.numField("code").map(_.toInt).getOrElse(-1)
      val msg = err.strField("message").getOrElse(fallback)
      (code, msg)

  /** Handle server-to-client JSON-RPC requests. Only `session/request_permission` is handled:
    * ATC's offered MCP tools (and `search_web` when enabled) are allowed once; every other tool is denied. */
  private def handleServerRequest(id: ujson.Value, method: String, params: ujson.Value): Unit = method match
    case "session/request_permission" =>
      val toolName = params.field("toolCall").map(requestedTool).getOrElse("")
      val options = params.arrField("options").getOrElse(Nil)
      val inTurn = state.get.promptRequest.isDefined
      val permitted = inTurn && (allowedTools.contains(toolName) || (allowWebSearch && toolName == WebSearchTool))
      val chosen =
        if permitted then findOption(options, "allow_once", None)
        else findOption(options, "reject_once", Some("reject"))
      val outcome = chosen match
        case Some(optId) => ujson.Obj("outcome" -> "selected", "optionId" -> optId)
        case None => ujson.Obj("outcome" -> "cancelled")
      send(ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "result" -> ujson.Obj("outcome" -> outcome)))
    case _ =>
      send(ujson.Obj(
        "jsonrpc" -> "2.0",
        "id" -> id,
        "error" -> ujson.Obj("code" -> -32601, "message" -> s"ATC does not handle $method"),
      ))

  private def findOption(
    options: List[ujson.Value],
    preferredKind: String,
    fallbackPrefix: Option[String],
  ): Option[String] =
    options.find(o => o.strField("kind").contains(preferredKind))
      .orElse(fallbackPrefix.flatMap(prefix =>
        options.find(o => o.strField("kind").exists(_.startsWith(prefix)))
      ))
      .flatMap(_.strField("optionId"))

private[atc] object AntigravityCli:
  /** The MCP server name; Antigravity names its eagerly registered tools `mcp_<server>_<tool>`. */
  val Server = "atc"
  val ToolPrefix = s"mcp_${Server}_"
  val WebSearchTool = "search_web"
  val AgentName = "atc"
  /** The generic tool through which newer CLIs (e.g. 1.5.29) call every MCP tool, naming the
    * server and tool in its input (`{"ServerName": ..., "ToolName": ..., "Arguments": ...}`). */
  val CallMcpTool = "call_mcp_tool"

  /** The tool a permission request's `toolCall` asks for, with ATC's MCP tools as `mcp_atc_<tool>`.
    * A `call_mcp_tool` wrapper resolves only when every input it carries (`args`, `rawInput`) names
    * this server and the same tool; otherwise it stays `call_mcp_tool`, which is never permitted. */
  private[atc] def requestedTool(toolCall: ujson.Value): String =
    val name = toolCall.strField("name").getOrElse("")
    if name != CallMcpTool then name
    else
      val targets = List("args", "rawInput").flatMap(toolCall.field).map: input =>
        input.strField("ToolName").filter(_ => input.strField("ServerName").contains(Server))
      targets match
        case Some(tool) :: rest if rest.forall(_.contains(tool)) => s"$ToolPrefix$tool"
        case _ => name

  private val RequestTimeoutSeconds = 60L

  /** `agy` silently cuts a user input step beyond its 64k-token cap (counted as 3 bytes per
    * token, so about 190 KB; some versions cut at about 150 KB), keeping its start and dropping
    * its end, which in a transcript holds the recent history and the latest message. ATC keeps
    * each prompt below the lowest cap observed, so it decides itself what is left out. */
  val MaxPromptBytes: Int = 140_000

  val AuthErrorMessage: String =
    "Antigravity is not signed in; run `agy` (or `agy acp --login`) in a terminal, then try again"

  /** Events produced by the ACP reader thread and the loopback MCP server for [[AntigravityModel]]. */
  private[atc] enum Event:
    case Update(update: ujson.Value)
    case ToolCallEvent(call: ToolCall)
    case TurnFinished(stopReason: String, usage: TokenUsage)
    case TurnError(code: Int, message: String)

  /** JSON-RPC error returned by `agy acp`. */
  final class RpcError(val code: Int, val reason: String) extends IOException(s"Antigravity: $reason")

  /** Configuration passed to a process launcher. */
  final case class LaunchSpec(
    args: List[String],
    system: String,
    webSearch: Boolean,
  )

  /** Start an ACP client over `process`. When `tools` is non-empty, starts an in-process
    * loopback HTTP MCP server offering `tools`. */
  def start(
    process: CliProcess.Handle,
    tools: List[ToolSpec],
    allowWebSearch: Boolean,
  ): AntigravityCli =
    val cliRef = AtomicReference[AntigravityCli]()
    val server =
      if tools.nonEmpty then
        var created: Option[AntigravityMcp] = None
        try
          created = Some(AntigravityMcp.create(tools, call => cliRef.get().nn.enqueueToolCall(call)))
          created
        finally if created.isEmpty then process.stop()
      else None
    val allowedTools = if server.isDefined then tools.map(t => s"$ToolPrefix${t.name}").toSet else Set.empty
    val cli = new AntigravityCli(process, allowedTools, allowWebSearch, server)
    cliRef.set(cli)
    var started = false
    try
      server.foreach(_.start())
      cli.begin()
      started = true
    finally if !started then cli.close()
    cli

  /** Environment variables that would replace the user's Antigravity plan or leak parent CLI settings. */
  private[atc] val Removed = List(
    "GEMINI_API_KEY",
    "GOOGLE_API_KEY",
    "GOOGLE_GENAI_USE_VERTEXAI",
    "NODE_OPTIONS",
  )

  /** Build the Markdown custom agent file `.agents/agents/atc/agent.md`.
    * Specifying `tools: []` removes all built-in file, shell, browser and subagent tools;
    * `tools: [search_web]` enables web search only. The Markdown body becomes the system prompt. */
  private[atc] def agentDefinition(system: String, webSearch: Boolean): String =
    val toolsYaml = if webSearch then "tools:\n  - search_web" else "tools: []"
    val header =
      s"""---
         |name: $AgentName
         |description: ATC host agent
         |$toolsYaml
         |mainAgent: true
         |subagent: false
         |---
         |""".stripMargin
    s"$header$system\n"

  /** Start `agy` in an isolated temporary directory containing only our custom agent definition,
    * so no files of the user's project can configure or be read by it. */
  def launch(spec: LaunchSpec, hiddenEnv: Set[String]): CliProcess.Handle =
    CliProcess.launch(
      dirPrefix = "atc-antigravity",
      command = "agy" :: spec.args,
      removedEnv = hiddenEnv ++ Removed,
      extraEnv = Map.empty,
      notFoundMessage =
        "Antigravity CLI (`agy`) is not on the PATH; install it from https://antigravity.google and sign in",
      stderrThreadName = "atc-antigravity-stderr",
      prepareDir = dir =>
        val agentDir = dir / ".agents" / "agents" / AgentName
        Files.createDirectories(agentDir)
        Files.writeString(agentDir / "agent.md", agentDefinition(spec.system, spec.webSearch), UTF_8)
        ()
      ,
    )

  private[atc] def isAuthError(code: Int, reason: String): Boolean =
    code == -32000 || reason.toLowerCase(Locale.ROOT).contains("authentication required")

  private def isAuthError(e: RpcError): Boolean = isAuthError(e.code, e.reason)

  /** `input` is the whole prompt (non-cached + cache reads + cache writes), matching ATC's accounting. */
  private[atc] def usageOf(u: ujson.Value): TokenUsage =
    def count(key: String) = u.numField(key).fold(0L)(_.toLong)
    val cacheRead = count("cachedReadTokens")
    val cacheWrite = count("cachedWriteTokens")
    TokenUsage(count("inputTokens") + cacheRead + cacheWrite, count("outputTokens"), cacheRead)
