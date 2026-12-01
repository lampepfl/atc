package atc.llm

import atc.{Debug, Main, Threads}
import atc.platform.WindowsExecutable

import java.io.{BufferedReader, IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.{Comparator, Locale}
import java.util.concurrent.{
  CompletableFuture,
  ConcurrentHashMap,
  ExecutionException,
  LinkedBlockingQueue,
  TimeUnit,
  TimeoutException,
}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** One running `agy acp` speaking the Agent Client Protocol (ACP) v1 over stdio JSON-RPC.
  *
  * A reader thread handles JSON-RPC responses and server-to-client permission requests, and
  * queues `session/update` notifications and prompt completions for [[next]]. When tools are
  * offered, an in-process loopback Streamable HTTP MCP server ([[AntigravityMcp]]) exposes
  * them to the CLI; each incoming `tools/call` is queued as [[AntigravityCli.Event.ToolCallEvent]]
  * and its HTTP response waits until [[answer]] supplies the result ATC's sandbox produced. */
private[atc] final class AntigravityCli private (
  process: AntigravityCli.Process,
  allowedTools: Set[String],
  allowWebSearch: Boolean,
  mcp: Option[AntigravityMcp],
):
  import AntigravityCli.*

  private enum QueueItem:
    case Item(event: Event)
    case Ended

  private val events = LinkedBlockingQueue[QueueItem]()
  private val nextId = AtomicInteger(0)
  /** Pending synchronous JSON-RPC requests sent to the CLI, by request id. */
  private val replies = mutable.Map[Int, CompletableFuture[ujson.Value]]()
  /** Request id of the `session/prompt` currently in flight, if any. */
  private var promptRequest: Option[Int] = None
  /** Pending tool calls from the loopback MCP server (or scripted tests), by call id. */
  private val pendingCalls = mutable.Map[String, CompletableFuture[ToolResult]]()
  /** The reader has ended or the client was closed, so no reply will come. Guarded by `this`. */
  private var gone = false
  /** The CLI ended a turn while ATC still had unanswered MCP tool calls. Guarded by `this`. */
  private var desynced = false
  @volatile private var ended = false

  /** Whether this session is still alive and synchronized with ATC's agent loop. */
  def isHealthy: Boolean = synchronized(!ended && !gone && !desynced)

  /** Whether every tool call id in `callIds` is still waiting on this session's MCP server. */
  def canAnswer(callIds: List[String]): Boolean =
    synchronized(!ended && !gone && !desynced && callIds.forall(pendingCalls.contains))

  /** The loopback MCP server endpoint passed to `session/new`, when tools are offered. */
  def mcpEndpoint: Option[AntigravityMcp.Endpoint] = mcp.map(_.endpoint)

  /** The isolated workspace directory the CLI runs in, passed as `cwd` to `session/new`. */
  def workspace: String = process.cwd

  private def begin(): Unit = Threads.daemon("atc-antigravity")(() => readAll()).start()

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
  def prompt(sessionId: String, text: String): Unit =
    val id = nextId.incrementAndGet()
    synchronized:
      if ended || gone then throw exited()
      promptRequest = Some(id)
    val message = ujson.Obj(
      "jsonrpc" -> "2.0",
      "id" -> id,
      "method" -> "session/prompt",
      "params" -> ujson.Obj(
        "sessionId" -> sessionId,
        "prompt" -> ujson.Arr(ujson.Obj("type" -> "text", "text" -> text)),
      ),
    )
    try send(message)
    catch
      case _: IOException =>
        synchronized { if promptRequest.contains(id) then promptRequest = None }
        throw exited()

  /** Deliver the result of a pending MCP tool call. */
  def answer(result: ToolResult): Unit =
    val waiting = synchronized(pendingCalls.remove(result.callId))
    waiting.foreach(_.complete(result))

  /** Register an incoming tool call (called by [[AntigravityMcp]] or tests) and return the future
    * that completes once [[answer]] supplies its result. */
  private[atc] def enqueueToolCall(call: ToolCall): CompletableFuture[ToolResult] =
    val future = CompletableFuture[ToolResult]()
    val rejected = synchronized:
      if ended || gone then Some("Session closed before tool could run.")
      else if promptRequest.isEmpty then Some("ATC runs its tools only within a model turn.")
      else
        pendingCalls(call.id) = future
        None
    rejected match
      case Some(reason) => future.complete(ToolResult(call.id, reason, isError = true))
      case None => events.put(QueueItem.Item(Event.ToolCallEvent(call)))
    future

  /** The next event from the CLI or MCP server, waiting for it. Throws `IOException` once the CLI has exited. */
  def next(): Event =
    events.take() match
      case QueueItem.Ended =>
        events.put(QueueItem.Ended)
        throw exited()
      case QueueItem.Item(event) => event

  private def exited(): IOException =
    IOException(s"Antigravity exited${process.diagnostics().trim.linesIterator.toList.lastOption.fold("")(": " + _)}")

  def close(): Unit =
    ended = true
    finish(_ => "Cancelled.")
    process.stop()
    mcp.foreach(_.close())

  private def finish(callReason: IOException => String): Unit =
    val (waitingReplies, waitingCalls) = synchronized:
      gone = true
      promptRequest = None
      val rs = replies.values.toList
      replies.clear()
      val cs = pendingCalls.toList
      pendingCalls.clear()
      (rs, cs)
    events.put(QueueItem.Ended)
    val err = exited()
    val reason = callReason(err)
    waitingReplies.foreach(_.completeExceptionally(err))
    waitingCalls.foreach((id, f) => f.complete(ToolResult(id, reason, isError = true)))

  private def request(method: String, params: ujson.Obj): ujson.Value =
    val id = nextId.incrementAndGet()
    val done = CompletableFuture[ujson.Value]()
    synchronized:
      if ended || gone then throw exited()
      replies(id) = done
    try
      val message = ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "method" -> method, "params" -> params)
      try send(message)
      catch case _: IOException => throw exited()
      done.get(RequestTimeoutSeconds, TimeUnit.SECONDS)
    catch
      case e: ExecutionException => throw Option(e.getCause).getOrElse(e)
      case _: TimeoutException => throw IOException(s"Antigravity did not answer its $method request")
    finally synchronized(replies.remove(id))

  private def send(message: ujson.Value): Unit = process.input.synchronized:
    process.input.write((ujson.write(message) + "\n").getBytes(UTF_8))
    process.input.flush()

  private def readAll(): Unit =
    try
      Using.resource(BufferedReader(InputStreamReader(process.output, UTF_8))): in =>
        Iterator.continually(in.readLine()).takeWhile(_ != null).map(_.nn).filter(_.trim.nonEmpty).foreach: text =>
          try receive(ujson.read(text))
          catch case NonFatal(e) => Debug.log(s"antigravity: unreadable message ${text.take(200)}: ${Debug.message(e)}")
    catch case NonFatal(e) => if !ended then Debug.log(s"antigravity: reading failed: ${Debug.message(e)}")
    finally finish(err => Option(err.getMessage).getOrElse("Antigravity exited"))

  private def receive(message: ujson.Value): Unit = message.objOpt.foreach: obj =>
    val method = obj.get("method").flatMap(_.strOpt)
    val id = obj.get("id").filterNot(_.isNull)
    (method, id) match
      case (Some(m), Some(reqId)) => handleServerRequest(reqId, m, obj.getOrElse("params", ujson.Obj()))
      case (Some("session/update"), None) =>
        for
          params <- obj.get("params").flatMap(_.objOpt)
          update <- params.get("update")
        do events.put(QueueItem.Item(Event.Update(update)))
      case (None, Some(respId)) =>
        respId.numOpt
          .filter(n => n.isWhole && n >= Int.MinValue && n <= Int.MaxValue)
          .map(_.toInt)
          .foreach(handleResponse(_, obj))
      case _ => ()

  private def handleResponse(id: Int, obj: collection.Map[String, ujson.Value]): Unit =
    val (isPrompt, orphanedCalls) = synchronized:
      if promptRequest.contains(id) then
        promptRequest = None
        val orphaned =
          if pendingCalls.nonEmpty then
            desynced = true
            val calls = pendingCalls.toList
            pendingCalls.clear()
            calls
          else Nil
        (true, orphaned)
      else (false, Nil)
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
        case Some((code, msg)) => events.put(QueueItem.Item(Event.TurnError(code, msg)))
        case None =>
          val stop = SdkJson.strField(result, "stopReason").getOrElse("end_turn")
          val usage = SdkJson.field(result, "usage").map(usageOf).getOrElse(TokenUsage())
          events.put(QueueItem.Item(Event.TurnFinished(stop, usage)))
    else
      synchronized(replies.get(id)).foreach: done =>
        parseError(obj, "request failed") match
          case Some((code, msg)) => done.completeExceptionally(RpcError(code, msg))
          case None => done.complete(result)

  private def parseError(obj: collection.Map[String, ujson.Value], fallback: String): Option[(Int, String)] =
    obj.get("error").filterNot(_.isNull).map: err =>
      val code = SdkJson.numField(err, "code").map(_.toInt).getOrElse(-1)
      val msg = SdkJson.strField(err, "message").getOrElse(fallback)
      (code, msg)

  /** Handle server-to-client JSON-RPC requests. Only `session/request_permission` is handled:
    * ATC's offered MCP tools (and `search_web` when enabled) are allowed once; every other tool is denied. */
  private def handleServerRequest(id: ujson.Value, method: String, params: ujson.Value): Unit = method match
    case "session/request_permission" =>
      val toolName = SdkJson.field(params, "toolCall").flatMap(SdkJson.strField(_, "name")).getOrElse("")
      val options = SdkJson.arrField(params, "options").getOrElse(Nil)
      val permitted = allowedTools.contains(toolName) || (allowWebSearch && toolName == WebSearchTool)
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
    options.find(o => SdkJson.strField(o, "kind").contains(preferredKind))
      .orElse(fallbackPrefix.flatMap(prefix =>
        options.find(o => SdkJson.strField(o, "kind").exists(_.startsWith(prefix)))
      ))
      .flatMap(SdkJson.strField(_, "optionId"))

private[atc] object AntigravityCli:
  /** The MCP server name; Antigravity names its eagerly registered tools `mcp_<server>_<tool>`. */
  val Server = "atc"
  val ToolPrefix = s"mcp_${Server}_"
  val WebSearchTool = "search_web"
  val AgentName = "atc"
  private val RequestTimeoutSeconds = 60L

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

  /** A started CLI: its stdin, stdout, workspace directory, how to stop it, and what it wrote to stderr. */
  final class Process(
    val input: OutputStream,
    val output: InputStream,
    val cwd: String,
    val stop: () => Unit,
    val diagnostics: () => String,
  )

  /** Start an ACP client over `process`. When `tools` is non-empty, starts an in-process
    * loopback HTTP MCP server offering `tools`. */
  def start(
    process: Process,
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
  def launch(spec: LaunchSpec): Process =
    val dir = Files.createTempDirectory("atc-antigravity").nn
    registerDeleteOnExit(dir)
    val process =
      try
        val agentDir = dir.resolve(".agents").nn.resolve("agents").nn.resolve(AgentName).nn
        Files.createDirectories(agentDir)
        Files.writeString(agentDir.resolve("agent.md").nn, agentDefinition(spec.system, spec.webSearch), UTF_8)
        val builder = ProcessBuilder().directory(dir.toFile)
        val env = builder.environment().nn
        Removed.foreach(env.remove)
        // Windows would otherwise search ATC's working directory, the project, before the PATH.
        try builder.command(WindowsExecutable.resolve("agy" :: spec.args, dir).asJava).nn.start().nn
        catch
          case e: IOException =>
            throw IOException(
              "Antigravity CLI (`agy`) is not on the PATH; install it from https://antigravity.google and sign in",
              e,
            )
      catch
        case NonFatal(e) =>
          deleteTreeQuietly(dir)
          throw e
    process.onExit().nn.thenRun(() => deleteTreeQuietly(dir))
    val errors = StringBuilder()
    val drain = Threads.daemon("atc-antigravity-stderr"): () =>
      try
        Using.resource(BufferedReader(InputStreamReader(process.getErrorStream.nn, UTF_8))): in =>
          Iterator.continually(in.readLine()).takeWhile(_ != null).foreach: line =>
            errors.synchronized:
              errors.append(line.nn).append('\n')
              if errors.length > 8000 then errors.delete(0, errors.length - 8000)
      catch case NonFatal(_) => ()
    drain.start()
    def readDiagnostics(): String =
      if !process.isAlive then
        try drain.join(200)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
      errors.synchronized(errors.toString)
    Process(
      process.getOutputStream.nn,
      process.getInputStream.nn,
      dir.toAbsolutePath.nn.toString,
      () => stopProcess(process),
      readDiagnostics,
    )

  private def stopProcess(process: java.lang.Process): Unit =
    try process.getOutputStream.nn.close()
    catch case NonFatal(_) => ()
    val children =
      try Using.resource(process.descendants().nn)(_.iterator().nn.asScala.toList)
      catch case NonFatal(_) => Nil
    children.reverse.foreach(_.destroy())
    process.destroy()
    if process.isAlive || children.exists(_.isAlive) then
      Threads.daemon("atc-antigravity-reap"): () =>
        try
          val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(1000)
          while (process.isAlive || children.exists(_.isAlive)) && System.nanoTime() < deadline do Thread.sleep(20)
          children.reverse.filter(_.isAlive).foreach(_.destroyForcibly())
          if process.isAlive then process.destroyForcibly()
        catch case NonFatal(_) => ()
      .start()

  private[atc] def isAuthError(code: Int, reason: String): Boolean =
    code == -32000 || reason.toLowerCase(Locale.ROOT).contains("authentication required")

  private def isAuthError(e: RpcError): Boolean = isAuthError(e.code, e.reason)

  /** `input` is the whole prompt (non-cached + cache reads + cache writes), matching ATC's accounting. */
  private[atc] def usageOf(u: ujson.Value): TokenUsage =
    def count(key: String) = SdkJson.numField(u, key).fold(0L)(_.toLong)
    val cacheRead = count("cachedReadTokens")
    val cacheWrite = count("cachedWriteTokens")
    TokenUsage(count("inputTokens") + cacheRead + cacheWrite, count("outputTokens"), cacheRead)

  private val tempDirs = ConcurrentHashMap.newKeySet[Path]().nn
  private lazy val cleanupHook: Unit =
    try Runtime.getRuntime.nn.addShutdownHook(Thread(() => tempDirs.asScala.foreach(deleteTreeQuietly)))
    catch case _: IllegalStateException => ()

  private def registerDeleteOnExit(dir: Path): Unit =
    cleanupHook
    tempDirs.add(dir)
    ()

  private def deleteTreeQuietly(dir: Path): Unit =
    tempDirs.remove(dir)
    try
      if Files.exists(dir) then
        Using.resource(Files.walk(dir).nn): walk =>
          walk.sorted(Comparator.reverseOrder()).nn.forEach: p =>
            try Files.deleteIfExists(p)
            catch case NonFatal(_) => ()
    catch case NonFatal(_) => ()
