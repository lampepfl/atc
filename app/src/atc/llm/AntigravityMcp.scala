package atc.llm

import atc.{Debug, Main, Threads}

import com.sun.net.httpserver.{HttpExchange, HttpServer}

import java.net.{InetAddress, InetSocketAddress}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import java.util.concurrent.{
  CompletableFuture,
  ExecutorService,
  LinkedBlockingQueue,
  ThreadPoolExecutor,
  TimeUnit
}
import java.util.concurrent.atomic.AtomicLong
import scala.util.control.NonFatal

/** Minimal Streamable HTTP MCP server bound to loopback (`127.0.0.1:0`) with Bearer-token
  * authentication. Serves ATC's tools to the local `agy acp` process and blocks each
  * `tools/call` until ATC's agent loop supplies the corresponding [[ToolResult]]. */
private[atc] final class AntigravityMcp private (
  server: HttpServer,
  executor: ExecutorService,
  val endpoint: AntigravityMcp.Endpoint,
):
  def start(): Unit = server.start()

  def close(): Unit =
    try server.stop(0)
    catch case NonFatal(_) => ()
    executor.shutdownNow()
    ()

private[atc] object AntigravityMcp:
  private val McpVersion = "2025-11-25"
  private val MaxBodyBytes = 16 * 1024 * 1024
  private val Random = SecureRandom()
  private val CallSeq = AtomicLong()

  /** Connection details of the in-process loopback MCP server (token redacted in `toString`). */
  final case class Endpoint(url: String, token: String):
    override def toString: String = s"Endpoint($url, <redacted>)"

  def create(tools: List[ToolSpec], onCall: ToolCall => CompletableFuture[ToolResult]): AntigravityMcp =
    val bytes = new Array[Byte](32)
    Random.nextBytes(bytes)
    val token = Base64.getUrlEncoder.nn.withoutPadding().nn.encodeToString(bytes).nn
    val expectedAuth = s"Bearer $token".getBytes(UTF_8)
    val toolNames = tools.map(_.name).toSet
    val ipv4Loopback = InetAddress.getByAddress(Array[Byte](127, 0, 0, 1)).nn
    val server = HttpServer.create(InetSocketAddress(ipv4Loopback, 0), 0).nn
    val executor = ThreadPoolExecutor(
      16,
      16,
      60L,
      TimeUnit.SECONDS,
      LinkedBlockingQueue[Runnable](64),
      Threads.daemon("atc-antigravity-mcp")(_),
    )
    executor.allowCoreThreadTimeOut(true)
    server.setExecutor(executor)
    val port = server.getAddress.nn.getPort
    val expectedHost = s"127.0.0.1:$port"
    server.createContext(
      "/mcp",
      (exchange: HttpExchange) => handle(exchange, expectedHost, expectedAuth, tools, toolNames, onCall),
    )
    new AntigravityMcp(server, executor, Endpoint(s"http://$expectedHost/mcp", token))

  private def handle(
    exchange: HttpExchange,
    expectedHost: String,
    expectedAuth: Array[Byte],
    tools: List[ToolSpec],
    toolNames: Set[String],
    onCall: ToolCall => CompletableFuture[ToolResult],
  ): Unit =
    try
      val headers = exchange.getRequestHeaders.nn
      val path = Option(exchange.getRequestURI).flatMap(u => Option(u.getPath)).getOrElse("")
      val host = Option(headers.getFirst("Host")).map(_.trim).getOrElse("")
      val hasOrigin = Option(headers.getFirst("Origin")).exists(_.nonEmpty)
      val auth = Option(headers.getFirst("Authorization")).getOrElse("")
      if path != "/mcp" then respond(exchange, 404, Array.emptyByteArray)
      else if hasOrigin || host != expectedHost then respond(exchange, 403, Array.emptyByteArray)
      else if !MessageDigest.isEqual(auth.getBytes(UTF_8), expectedAuth) then
        respond(exchange, 401, Array.emptyByteArray)
      else
        exchange.getRequestMethod.nn match
          case "DELETE" => respond(exchange, 200, Array.emptyByteArray)
          case "POST" => handlePost(exchange, tools, toolNames, onCall)
          case _ => respond(exchange, 405, Array.emptyByteArray)
    catch
      case NonFatal(e) =>
        Debug.log(s"antigravity mcp: ${Debug.message(e)}")
        try respond(exchange, 500, Array.emptyByteArray)
        catch case NonFatal(_) => ()
    finally exchange.close()

  private def handlePost(
    exchange: HttpExchange,
    tools: List[ToolSpec],
    toolNames: Set[String],
    onCall: ToolCall => CompletableFuture[ToolResult],
  ): Unit =
    val rawBytes = exchange.getRequestBody.nn.readNBytes(MaxBodyBytes + 1).nn
    if rawBytes.length > MaxBodyBytes then respond(exchange, 413, Array.emptyByteArray)
    else
      parseObject(rawBytes) match
        case None => respond(exchange, 400, Array.emptyByteArray)
        case Some(msg) =>
          SdkJson.field(msg, "id").filterNot(_.isNull) match
            case None =>
              // JSON-RPC notification (e.g. notifications/initialized, notifications/roots/list_changed).
              respond(exchange, 202, Array.emptyByteArray)
            case Some(id) =>
              val envelope = dispatch(msg, tools, toolNames, onCall) match
                case Right(result) => ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "result" -> result)
                case Left(error) => ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "error" -> error)
              exchange.getResponseHeaders.nn.set("Content-Type", "application/json")
              respond(exchange, 200, ujson.write(envelope).getBytes(UTF_8))

  private def parseObject(rawBytes: Array[Byte]): Option[ujson.Obj] =
    try
      ujson.read(String(rawBytes, UTF_8)) match
        case o: ujson.Obj => Some(o)
        case _ => None
    catch case NonFatal(_) => None

  private def dispatch(
    msg: ujson.Obj,
    tools: List[ToolSpec],
    toolNames: Set[String],
    onCall: ToolCall => CompletableFuture[ToolResult],
  ): Either[ujson.Obj, ujson.Value] = SdkJson.strField(msg, "method") match
    case Some("initialize") =>
      val version = SdkJson.field(msg, "params").flatMap(SdkJson.strField(_, "protocolVersion"))
      Right(ujson.Obj(
        "protocolVersion" -> version.getOrElse(McpVersion),
        "capabilities" -> ujson.Obj("tools" -> ujson.Obj()),
        "serverInfo" -> ujson.Obj("name" -> AntigravityCli.Server, "version" -> Main.Version),
      ))
    case Some("ping") => Right(ujson.Obj())
    case Some("tools/list") =>
      val listed = tools.map: t =>
        ujson.Obj(
          "name" -> t.name,
          "description" -> t.description,
          "inputSchema" -> ujson.read(t.parametersJson),
        )
      Right(ujson.Obj("tools" -> ujson.Arr.from(listed)))
    case Some("tools/call") =>
      val params = SdkJson.field(msg, "params").getOrElse(ujson.Obj())
      val name = SdkJson.strField(params, "name").getOrElse("")
      val toolResult =
        if !toolNames.contains(name) then ToolResult("", s"Unknown tool: $name", isError = true)
        else
          val args: ujson.Value = SdkJson.field(params, "arguments") match
            case Some(o: ujson.Obj) => o
            case _ => ujson.Obj()
          val callId = s"agy-${CallSeq.incrementAndGet()}"
          try onCall(ToolCall(callId, name, ujson.write(args))).get()
          catch
            case _: InterruptedException =>
              Thread.currentThread().interrupt()
              ToolResult(callId, "Cancelled.", isError = true)
            case NonFatal(e) => ToolResult(callId, Debug.message(e), isError = true)
      val content =
        if toolResult.images.isEmpty then ujson.Arr(ujson.Obj("type" -> "text", "text" -> toolResult.output))
        else
          val blocks = List.newBuilder[ujson.Value]
          if toolResult.output.nonEmpty then blocks += ujson.Obj("type" -> "text", "text" -> toolResult.output)
          toolResult.images.foreach: img =>
            blocks += ujson.Obj("type" -> "image", "data" -> img.data, "mimeType" -> img.mediaType)
          ujson.Arr.from(blocks.result())
      Right(ujson.Obj(
        "content" -> content,
        "isError" -> toolResult.isError,
      ))
    case other =>
      val label = other.fold("Method not found")(m => s"Method not found: $m")
      Left(ujson.Obj("code" -> -32601, "message" -> label))

  private def respond(exchange: HttpExchange, status: Int, body: Array[Byte]): Unit =
    if body.isEmpty then exchange.sendResponseHeaders(status, -1)
    else
      exchange.sendResponseHeaders(status, body.length.toLong)
      val out = exchange.getResponseBody.nn
      out.write(body)
      out.flush()
