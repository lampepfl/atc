package atc.llm

import atc.{Debug, Main, Threads}
import atc.platform.WindowsExecutable

import java.io.{BufferedReader, IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.UUID
import java.util.concurrent.{
  CompletableFuture,
  ConcurrentHashMap,
  ExecutionException,
  LinkedBlockingQueue,
  TimeUnit,
  TimeoutException,
}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Active `claude -p` subprocess speaking the Claude Agent SDK stream-json protocol.
  * A dedicated reader thread handles incoming MCP control requests for ATC's tools and enqueues
  * all other events for [[next]]. The CLI invokes each tool via MCP after streaming its `tool_use`
  * block; the invocation completes once both the MCP call and [[answer]] have arrived. */
private[atc] final class ClaudeCli private (process: ClaudeCli.Process, tools: List[ToolSpec]):
  private enum Event:
    case Message(value: ujson.Value)
    case Closed

  private val events = LinkedBlockingQueue[Event]()
  /** Pending MCP tool invocations awaiting results: `tool_use` ID -> (control request ID, JSON-RPC ID). */
  private val calls = mutable.Map[String, (String, ujson.Value)]()
  /** Tool results delivered via [[answer]] before the CLI's matching MCP invocation arrived. */
  private val results = mutable.Map[String, ToolResult]()
  /** Outbound control requests awaiting `control_response`, keyed by request ID. */
  private val replies = mutable.Map[String, CompletableFuture[ujson.Value]]()
  /** Set under `replies` monitor once stdout ends so later control requests fail immediately
    * instead of waiting for the request timeout. */
  private var gone = false
  @volatile private var ended = false

  private def begin(): Unit = Threads.daemon("atc-claude-code")(() => readAll()).start()

  /** Send the `initialize` request with the system prompt; returns the CLI's answer (its models and account). */
  def initialize(system: String): ujson.Value =
    request(ujson.Obj("subtype" -> "initialize", "systemPrompt" -> system))

  /** The current model's context window as the CLI knows it (`get_context_usage`). */
  def contextWindow(): Option[Long] =
    SdkJson.numField(request(ujson.Obj("subtype" -> "get_context_usage")), "rawMaxTokens").map(_.toLong)

  /** Switch the session to another model (`set_model`). */
  def setModel(model: String): Unit =
    request(ujson.Obj("subtype" -> "set_model", "model" -> model))
    ()

  /** Start a model turn with `text` as the user's message. */
  def prompt(text: String): Unit =
    send(ujson.Obj(
      "type" -> "user",
      "session_id" -> "",
      "parent_tool_use_id" -> ujson.Null,
      "message" -> ujson.Obj("role" -> "user", "content" -> text),
    ))

  /** The result of a tool call the CLI made or will make. */
  def answer(result: ToolResult): Unit =
    val pending = synchronized:
      calls.remove(result.callId) match
        case found @ Some(_) => found
        case None =>
          results(result.callId) = result
          None
    pending.foreach((request, id) => reply(request, id, ClaudeCli.toolResult(result)))

  /** The next message from the CLI, waiting for it. Throws `IOException` once the CLI has exited. */
  def next(): ujson.Value =
    events.take() match
      case Event.Message(message) => message
      case Event.Closed =>
        events.put(Event.Closed)
        throw exited()

  /** The CLI is gone; the last line it wrote to its standard error says why, as an option
    * this version does not know. */
  private def exited(): IOException =
    IOException(s"Claude Code exited${process.diagnostics().trim.linesIterator.toList.lastOption.fold("")(": " + _)}")

  def close(): Unit =
    ended = true
    process.stop()
    try process.input.close()
    catch case NonFatal(_) => ()

  private def request(body: ujson.Obj): ujson.Value =
    val id = UUID.randomUUID().toString
    val done = CompletableFuture[ujson.Value]()
    synchronized:
      if gone then throw exited()
      replies(id) = done
    try
      send(ujson.Obj("type" -> "control_request", "request_id" -> id, "request" -> body))
      done.get(ClaudeCli.RequestTimeoutSeconds, TimeUnit.SECONDS)
    catch
      case e: ExecutionException => throw Option(e.getCause).getOrElse(e)
      case _: TimeoutException =>
        val subtype = SdkJson.strField(body, "subtype").getOrElse("control")
        throw IOException(s"Claude Code did not answer its $subtype request")
    finally synchronized(replies.remove(id))

  private def send(message: ujson.Value): Unit = process.input.synchronized:
    // A CLI that has exited already fails the write with a broken pipe, which says nothing.
    try
      process.input.write((ujson.write(message) + "\n").getBytes(UTF_8))
      process.input.flush()
    catch case _: IOException => throw exited()

  private def readAll(): Unit =
    try
      Using.resource(BufferedReader(InputStreamReader(process.output, UTF_8))): in =>
        Iterator.continually(in.readLine()).takeWhile(_ != null).map(_.nn).filter(_.trim.nonEmpty).foreach: text =>
          try receive(ujson.read(text))
          catch case NonFatal(e) => Debug.log(s"claude-code: unreadable message ${text.take(200)}: ${Debug.message(e)}")
    catch case NonFatal(e) => if !ended then Debug.log(s"claude-code: reading failed: ${Debug.message(e)}")
    finally
      val waiting = synchronized:
        gone = true
        replies.values.toList
      events.put(Event.Closed)
      waiting.foreach(_.completeExceptionally(exited()))

  private def receive(message: ujson.Value): Unit =
    SdkJson.strField(message, "type") match
      case Some("control_request") =>
        for
          id <- SdkJson.strField(message, "request_id")
          request <- SdkJson.field(message, "request")
        do
          SdkJson.strField(request, "subtype") match
            case Some("mcp_message") =>
              SdkJson.field(request, "message").foreach(mcp(id, _))
            case other => send(ujson.Obj(
                "type" -> "control_response",
                "response" -> ujson.Obj(
                  "subtype" -> "error",
                  "request_id" -> id,
                  "error" -> s"ATC does not handle ${other.getOrElse("this request")}",
                ),
              ))
      case Some("control_response") =>
        for
          response <- SdkJson.field(message, "response")
          requestId <- SdkJson.strField(response, "request_id")
          done <- synchronized(replies.get(requestId))
        do
          if SdkJson.strField(response, "subtype").contains("success") then
            done.complete(SdkJson.field(response, "response").getOrElse(ujson.Obj()))
          else
            done.completeExceptionally(
              IOException(s"Claude Code: ${SdkJson.strField(response, "error").getOrElse("request failed")}")
            )
      case Some("control_cancel_request") => ()
      case _ => events.put(Event.Message(message))

  /** One JSON-RPC message for ATC's MCP server. Every message, notifications included, gets a response. */
  private def mcp(request: String, message: ujson.Value): Unit =
    val id = SdkJson.field(message, "id").getOrElse(ujson.Num(0))
    SdkJson.strField(message, "method") match
      case Some("initialize") =>
        val version = SdkJson.field(message, "params").flatMap(SdkJson.strField(_, "protocolVersion"))
        reply(
          request,
          id,
          ujson.Obj(
            "protocolVersion" -> version.getOrElse(ClaudeCli.McpVersion),
            "capabilities" -> ujson.Obj("tools" -> ujson.Obj()),
            "serverInfo" -> ujson.Obj("name" -> ClaudeCli.Server, "version" -> Main.Version),
          ),
        )
      case Some("tools/list") =>
        val listed = tools.map: t =>
          ujson.Obj("name" -> t.name, "description" -> t.description, "inputSchema" -> ujson.read(t.parametersJson))
        reply(request, id, ujson.Obj("tools" -> ujson.Arr.from(listed)))
      case Some("tools/call") =>
        val toolUse =
          for
            params <- SdkJson.field(message, "params")
            meta <- SdkJson.field(params, "_meta")
            value <- SdkJson.strField(meta, "claudecode/toolUseId")
          yield value
        toolUse match
          case None => reply(request, id, ClaudeCli.toolError("ATC runs its tools only within a model turn."))
          case Some(use) =>
            val ready = synchronized:
              results.remove(use) match
                case found @ Some(_) => found
                case None =>
                  calls(use) = (request, id)
                  None
            ready.foreach(result => reply(request, id, ClaudeCli.toolResult(result)))
      case _ => reply(request, id, ujson.Obj())

  private def reply(request: String, id: ujson.Value, result: ujson.Value): Unit =
    send(ujson.Obj(
      "type" -> "control_response",
      "response" -> ujson.Obj(
        "subtype" -> "success",
        "request_id" -> request,
        "response" -> ujson.Obj("mcp_response" -> ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "result" -> result)),
      ),
    ))

private[atc] object ClaudeCli:
  /** The MCP server name; the CLI names its tools `mcp__atc__<tool>`. */
  val Server = "atc"
  val ToolPrefix = s"mcp__${Server}__"
  private val McpVersion = "2025-06-18"
  private val RequestTimeoutSeconds = 60L
  private val liveDirs = ConcurrentHashMap.newKeySet[Path]().nn
  private lazy val cleanupHookInstalled: Boolean =
    Runtime.getRuntime.nn.addShutdownHook(Thread(() => liveDirs.asScala.toList.foreach(cleanupDir)))
    true

  /** A started CLI: its stdin and stdout, how to stop it, and what it wrote to stderr. */
  final class Process(
    val input: OutputStream,
    val output: InputStream,
    val stop: () => Unit,
    val diagnostics: () => String,
  )

  def start(process: Process, tools: List[ToolSpec]): ClaudeCli =
    val cli = new ClaudeCli(process, tools)
    cli.begin()
    cli

  /** Variables that would change what the CLI loads or who pays: an API key would replace the
    * subscription, an effort level would override `--effort`, and the others belong to a CLI
    * that runs ATC itself. */
  private val Removed = List(
    "ANTHROPIC_API_KEY",
    "ANTHROPIC_AUTH_TOKEN",
    "CLAUDE_CODE_EFFORT_LEVEL",
    "CLAUDE_CODE_ENTRYPOINT",
    "CLAUDECODE",
    "NODE_OPTIONS",
  )

  /** CLAUDE.md files, auto memory, claude.ai connectors, the CLI's own compaction (ATC compacts),
    * updates and telemetry stay off. So do file mentions: the CLI reads a file named as `@path`
    * in a prompt and attaches it, and the prompts ATC sends hold tool output, file contents and
    * the model's own text, so a line there could name a file outside ATC's permissions. A tool
    * call may wait for a permission prompt, so the MCP timeout is a day. */
  private[atc] val Settings = Map(
    "CLAUDE_CODE_DISABLE_CLAUDE_MDS" -> "1",
    "CLAUDE_CODE_DISABLE_FILE_MENTIONS" -> "1",
    "CLAUDE_CODE_DISABLE_AUTO_MEMORY" -> "1",
    "ENABLE_CLAUDEAI_MCP_SERVERS" -> "false",
    "DISABLE_AUTO_COMPACT" -> "1",
    "DISABLE_AUTOUPDATER" -> "1",
    "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC" -> "1",
    "MCP_TOOL_TIMEOUT" -> "86400000",
  )

  /** Start `claude` with `args` in an empty temporary directory, so no project file of the
    * working directory can configure it. */
  def launch(args: List[String]): Process =
    val _ = cleanupHookInstalled
    val dir = Files.createTempDirectory("atc-claude-code").nn
    liveDirs.add(dir)
    val builder = ProcessBuilder().directory(dir.toFile)
    val env = builder.environment().nn
    Removed.foreach(env.remove)
    Settings.foreach((k, v) => env.put(k, v))
    val process =
      // Windows would otherwise search ATC's working directory, the project, before the PATH.
      try builder.command(WindowsExecutable.resolve("claude" :: args, dir).asJava).nn.start().nn
      catch
        case e: IOException =>
          cleanupDir(dir)
          throw IOException(
            "Claude Code (`claude`) is not on the PATH; install it from https://claude.com/claude-code and sign in",
            e,
          )
    process.onExit().nn.thenRun(() => cleanupDir(dir))
    val errors = StringBuilder()
    val drain = Threads.daemon("atc-claude-code-stderr"): () =>
      try
        Using.resource(BufferedReader(InputStreamReader(process.getErrorStream.nn, UTF_8))): in =>
          Iterator.continually(in.readLine()).takeWhile(_ != null).foreach: line =>
            errors.synchronized:
              errors.append(line.nn).append('\n')
              if errors.length > 8000 then errors.delete(0, errors.length - 8000)
      catch case NonFatal(_) => ()
    drain.start()
    def stopProcess(): Unit =
      try process.getOutputStream.nn.close()
      catch case NonFatal(_) => ()
      try process.descendants().forEach(h => { h.destroy(); () })
      catch case NonFatal(_) => ()
      process.destroy()
      try
        if !process.waitFor(200, TimeUnit.MILLISECONDS) then
          try process.descendants().forEach(h => { h.destroyForcibly(); () })
          catch case NonFatal(_) => ()
          process.destroyForcibly()
      catch case _: InterruptedException => Thread.currentThread().interrupt()
      ()
    def readDiagnostics(): String =
      if !process.isAlive then
        try drain.join(200)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
      errors.synchronized(errors.toString)
    Process(
      process.getOutputStream.nn,
      process.getInputStream.nn,
      stopProcess,
      readDiagnostics,
    )

  private def cleanupDir(dir: Path): Unit =
    liveDirs.remove(dir)
    try
      if Files.exists(dir) then
        Using.resource(Files.walk(dir)): stream =>
          stream.iterator().asScala.toList.reverse.foreach: p =>
            try Files.deleteIfExists(p)
            catch case NonFatal(_) => ()
    catch case NonFatal(_) => ()

  private def toolResult(result: ToolResult): ujson.Value =
    ujson.Obj(
      "content" -> ujson.Arr(ujson.Obj("type" -> "text", "text" -> result.output)),
      "isError" -> result.isError,
    )

  private def toolError(text: String): ujson.Value = toolResult(ToolResult("", text, isError = true))
