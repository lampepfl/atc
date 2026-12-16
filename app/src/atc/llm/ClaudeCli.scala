package atc.llm

import atc.concurrent.StateRef

import ox.channels.{Channel, ChannelClosed}

import java.io.IOException
import java.util.UUID
import java.util.concurrent.CompletableFuture
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

/** Active `claude -p` subprocess speaking the Claude Agent SDK stream-json protocol.
  * A dedicated reader thread handles incoming MCP control requests for ATC's tools and enqueues
  * all other events for [[next]]. The CLI invokes each tool via MCP after streaming its `tool_use`
  * block; the invocation completes once both the MCP call and [[answer]] have arrived. */
private[atc] final class ClaudeCli private (process: CliProcess.Handle, tools: List[ToolSpec])
    extends CliSessionModel.SessionHandle:
  private final case class State(
    calls: Map[String, (String, ujson.Value)] = Map.empty,
    results: Map[String, ToolResult] = Map.empty,
    replies: Map[String, CompletableFuture[ujson.Value]] = Map.empty,
    gone: Boolean = false,
    desynced: Boolean = false,
    ended: Boolean = false,
  ):
    def isHealthy: Boolean = !ended && !gone && !desynced

  private val events = Channel.unlimited[ujson.Value]
  private val state = StateRef(State())
  private val sendLock = ReentrantLock()

  private def begin(): Unit =
    NdjsonTransport.startReader(
      threadName = "atc-claude-code",
      logTag = "claude-code",
      in = process.output,
      isEnded = () => state.get.ended,
      onMessage = receive,
      onFinish = () => finish(),
    )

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

  /** Start a model turn with `text` and optional `images` as the user's message. */
  def prompt(text: String, images: List[ImageInput] = Nil): Unit =
    val content: ujson.Value =
      if images.isEmpty then ujson.Str(text)
      else
        val blocks = List.newBuilder[ujson.Value]
        images.foreach: img =>
          blocks += ujson.Obj(
            "type" -> "image",
            "source" -> ujson.Obj(
              "type" -> "base64",
              "media_type" -> img.mediaType,
              "data" -> img.data,
            ),
          )
        if text.nonEmpty then blocks += ujson.Obj("type" -> "text", "text" -> text)
        ujson.Arr.from(blocks.result())
    send(ujson.Obj(
      "type" -> "user",
      "session_id" -> "",
      "parent_tool_use_id" -> ujson.Null,
      "message" -> ujson.Obj("role" -> "user", "content" -> content),
    ))

  /** The result of a tool call the CLI made or will make. */
  def answer(result: ToolResult): Unit =
    val pending = state.modify: s =>
      s.calls.get(result.callId) match
        case found @ Some(_) => (s.copy(calls = s.calls - result.callId), found)
        case None => (s.copy(results = s.results.updated(result.callId, result)), None)
    pending.foreach((request, id) => reply(request, id, McpJson.toolResult(result)))

  /** The next message from the CLI, waiting for it. Throws `IOException` once the CLI has exited. */
  def next(): ujson.Value = events.receiveOrClosed() match
    case _: ChannelClosed => throw exited()
    case message: ujson.Value => message

  /** The CLI is gone; the last line it wrote to its standard error says why, as an option
    * this version does not know. */
  private def exited(): IOException = NdjsonTransport.exited("Claude Code", process.diagnostics)

  def isHealthy: Boolean = state.get.isHealthy

  def close(): Unit =
    state.update(_.copy(ended = true))
    finish()
    process.stop()
    try process.input.close()
    catch case NonFatal(_) => ()

  private def finish(): Unit =
    val (alreadyGone, waiting) = state.modify: s =>
      if s.gone then (s, (true, Nil))
      else (s.copy(gone = true, replies = Map.empty), (false, s.replies.values.toList))
    if !alreadyGone then
      val _ = events.doneOrClosed()
      if waiting.nonEmpty then
        val err = exited()
        waiting.foreach(_.completeExceptionally(err))

  private def request(body: ujson.Obj): ujson.Value =
    val id = UUID.randomUUID().toString
    val done = CompletableFuture[ujson.Value]()
    val rejected = state.modify: s =>
      if s.gone then (s, true)
      else (s.copy(replies = s.replies.updated(id, done)), false)
    if rejected then throw exited()
    try
      send(ujson.Obj("type" -> "control_request", "request_id" -> id, "request" -> body))
      val subtype = SdkJson.strField(body, "subtype").getOrElse("control")
      NdjsonTransport.awaitReply(
        done,
        ClaudeCli.RequestTimeoutSeconds,
        IOException(s"Claude Code did not answer its $subtype request"),
      )
    finally state.update(s => s.copy(replies = s.replies - id))

  private def send(message: ujson.Value): Unit =
    NdjsonTransport.send(process.input, sendLock, message, () => exited())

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
          done <- state.get.replies.get(requestId)
        do
          if SdkJson.strField(response, "subtype").contains("success") then
            done.complete(SdkJson.field(response, "response").getOrElse(ujson.Obj()))
          else
            done.completeExceptionally(
              IOException(s"Claude Code: ${SdkJson.strField(response, "error").getOrElse("request failed")}")
            )
      case Some("control_cancel_request") =>
        val requestId = SdkJson.strField(message, "request_id")
        state.update: s =>
          val filtered = requestId.fold(s.calls)(reqId => s.calls.filterNot((_, pending) => pending._1 == reqId))
          s.copy(desynced = true, calls = filtered)
      case other =>
        if other.contains("result") then
          state.update: s =>
            if s.calls.nonEmpty || s.results.nonEmpty then
              s.copy(desynced = true, calls = Map.empty, results = Map.empty)
            else s
        val _ = events.sendOrClosed(message)

  /** One JSON-RPC message for ATC's MCP server. Every message, notifications included, gets a response. */
  private def mcp(request: String, message: ujson.Value): Unit =
    val id = SdkJson.field(message, "id").getOrElse(ujson.Num(0))
    SdkJson.strField(message, "method") match
      case Some("initialize") =>
        reply(request, id, McpJson.initializeResult(message, ClaudeCli.McpVersion, ClaudeCli.Server))
      case Some("tools/list") =>
        reply(request, id, McpJson.toolsListResult(tools))
      case Some("tools/call") =>
        val toolUse =
          for
            params <- SdkJson.field(message, "params")
            meta <- SdkJson.field(params, "_meta")
            value <- SdkJson.strField(meta, "claudecode/toolUseId")
          yield value
        toolUse match
          case None => reply(request, id, McpJson.toolError("ATC runs its tools only within a model turn."))
          case Some(use) =>
            val ready = state.modify: s =>
              s.results.get(use) match
                case found @ Some(_) => (s.copy(results = s.results - use), found)
                case None => (s.copy(calls = s.calls.updated(use, (request, id))), None)
            ready.foreach(result => reply(request, id, McpJson.toolResult(result)))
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

  def start(process: CliProcess.Handle, tools: List[ToolSpec]): ClaudeCli =
    val cli = new ClaudeCli(process, tools)
    cli.begin()
    cli

  /** Variables that would change what the CLI loads or who pays: an API key would replace the
    * subscription, an effort level would override `--effort`, and the others belong to a CLI
    * that runs ATC itself. */
  private val Removed = List(
    "ANTHROPIC_API_KEY",
    "ANTHROPIC_AUTH_TOKEN",
    "ANTHROPIC_BASE_URL",
    "ANTHROPIC_CUSTOM_HEADERS",
    "ANTHROPIC_MODEL",
    "CLAUDE_CODE_USE_BEDROCK",
    "CLAUDE_CODE_USE_VERTEX",
    "CLAUDE_CODE_USE_FOUNDRY",
    "CLAUDE_CODE_EFFORT_LEVEL",
    "CLAUDE_CODE_ENTRYPOINT",
    "CLAUDE_CODE_DISABLE_THINKING",
    "MAX_THINKING_TOKENS",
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
  def launch(args: List[String], hiddenEnv: Set[String]): CliProcess.Handle =
    CliProcess.launch(
      dirPrefix = "atc-claude-code",
      command = "claude" :: args,
      removedEnv = hiddenEnv ++ Removed,
      extraEnv = Settings,
      notFoundMessage =
        "Claude Code (`claude`) is not on the PATH; install it from https://claude.com/claude-code and sign in",
      stderrThreadName = "atc-claude-code-stderr",
    )
