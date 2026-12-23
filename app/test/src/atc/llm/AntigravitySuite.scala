package atc.llm

import atc.{TestHelpers, TestPipe}
import atc.config.{ModelConfig, ModelSpec}

import java.io.{BufferedReader, IOException, InputStreamReader}
import java.net.{HttpURLConnection, URI}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration
import java.util.concurrent.{CompletableFuture, ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** The Antigravity adapter against a scripted CLI speaking ACP v1 over in-memory pipes and hitting
  * the real loopback HTTP MCP server. */
class AntigravitySuite extends munit.FunSuite:
  /** The CLI side of one launch: what it was started with, and ACP helpers for a test script. */
  private final class FakeCli(val launch: AntigravityCli.LaunchSpec):
    private val toCli = TestPipe()
    private val fromCli = TestPipe()
    val stopped = AtomicBoolean(false)
    /** Latches once the host's reader thread observes EOF and runs shutdown diagnostics. */
    val exited = CountDownLatch(1)
    private val lines = BufferedReader(InputStreamReader(toCli.in, UTF_8))
    val process = CliProcess.Handle(
      toCli.out,
      fromCli.in,
      () =>
        stopped.set(true)
        fromCli.out.close()
      ,
      () =>
        exited.countDown()
        "fake stderr line"
      ,
      java.nio.file.Path.of("/tmp/fake-agy-workspace").nn,
    )

    var mcpUrl: Option[String] = None
    var mcpAuth: Option[String] = None
    var activeModel: String = "gemini-4-neon"
    var activeEffort: Option[String] = Some("high")
    var setModelCalls: List[String] = Nil
    var configCalls: List[(String, String)] = Nil
    private var lastPromptId: ujson.Value = ujson.Num(0)
    private var nextServerId = 1000

    def send(message: ujson.Value): Unit = fromCli.out.write((ujson.write(message) + "\n").getBytes(UTF_8))

    def read(): ujson.Value =
      val line = lines.readLine()
      if line == null then throw IOException("the host closed the CLI's stdin")
      ujson.read(line.nn)

    def reply(id: ujson.Value, result: ujson.Value): Unit =
      send(ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "result" -> result))

    def replyError(id: ujson.Value, code: Int, message: String): Unit =
      send(ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "error" -> ujson.Obj("code" -> code, "message" -> message)))

    def notifyUpdate(update: ujson.Obj): Unit =
      send(ujson.Obj(
        "jsonrpc" -> "2.0",
        "method" -> "session/update",
        "params" -> ujson.Obj("sessionId" -> "sess-1", "update" -> update),
      ))

    /** Handle `initialize` and `session/new`, capturing any attached HTTP MCP server, and optionally
      * connecting to the loopback MCP server as `agy` does. */
    def handshake(sessionResult: ujson.Value = DefaultSession, connectMcp: Boolean = true): Unit =
      val init = read()
      assertEquals(init("method").str, "initialize")
      reply(
        init("id"),
        ujson.Obj(
          "protocolVersion" -> 1,
          "agentCapabilities" -> ujson.Obj(),
          "agentInfo" -> ujson.Obj("name" -> "Antigravity ACP Server", "version" -> "1.5.6"),
        ),
      )
      val sess = read()
      assertEquals(sess("method").str, "session/new")
      val servers = sess("params")("mcpServers").arr
      servers.headOption.foreach: s =>
        mcpUrl = Some(s("url").str)
        mcpAuth = s("headers").arr.headOption.map(_("value").str)
      reply(sess("id"), sessionResult)
      if connectMcp && mcpUrl.isDefined then
        val initRes = mcpPost("initialize", ujson.Obj("protocolVersion" -> "2025-11-25"))
        assertEquals(initRes("result")("serverInfo")("name").str, "atc")
        mcpNotify("notifications/initialized", ujson.Obj())
        val listed = mcpPost("tools/list", ujson.Obj())
        assertEquals(listed("result")("tools").arr.map(_("name").str).toList, List("run_scala"))

    /** Handle `session/set_config_option` and `session/set_model` until the next `session/prompt`
      * arrives; returns all prompt content blocks. */
    def nextPromptBlocks(): ujson.Arr =
      var msg = read()
      while msg("method").str != "session/prompt" do
        msg("method").str match
          case "session/set_config_option" =>
            val cid = msg("params")("configId").str
            val v = msg("params")("value").str
            configCalls :+= (cid -> v)
            if cid == "model" then activeModel = v
            if cid == "thought_level" then activeEffort = Some(v)
            reply(msg("id"), ujson.Obj("configOptions" -> configOptionsFor(activeModel, activeEffort)))
          case "session/set_model" =>
            val m = msg("params")("modelId").str
            setModelCalls :+= m
            activeModel = m
            reply(msg("id"), ujson.Obj())
          case other => fail(s"unexpected method while waiting for prompt: $other")
        msg = read()
      lastPromptId = msg("id")
      msg("params")("prompt").arr

    /** Handle `session/set_config_option` and `session/set_model` until the next `session/prompt`
      * arrives; returns the prompt text. */
    def nextPrompt(): String = nextPromptBlocks()(0)("text").str

    /** Answer config option queries until the host closes stdin (used by `listModels`). */
    def serveConfigUntilClose(): Unit =
      while true do
        val msg = read()
        msg("method").str match
          case "session/set_config_option" =>
            val cid = msg("params")("configId").str
            val v = msg("params")("value").str
            configCalls :+= (cid -> v)
            if cid == "model" then activeModel = v
            reply(msg("id"), ujson.Obj("configOptions" -> configOptionsFor(activeModel, None)))
          case _ => reply(msg("id"), ujson.Obj())

    /** Ask the host for permission on `toolName`; returns the chosen `optionId` (or `"cancelled"`). */
    def askPermission(
      toolName: String,
      options: ujson.Arr = ujson.Arr(
        ujson.Obj("optionId" -> "allow-1", "kind" -> "allow_once", "name" -> "Allow"),
        ujson.Obj("optionId" -> "reject-1", "kind" -> "reject_once", "name" -> "Reject"),
      ),
    ): String = askPermissionFor(ujson.Obj("name" -> toolName), options)

    /** Ask permission for `call_mcp_tool`, as newer CLIs (e.g. 1.5.29) send every MCP tool call; `rawInput`
      * defaults to the same target as `args`. */
    def askMcpPermission(server: String, tool: String, rawInput: Option[(String, String)] = None): String =
      def input(s: String, t: String) =
        ujson.Obj("Arguments" -> ujson.Obj("code" -> "1"), "ServerName" -> s, "ToolName" -> t)
      val (rawServer, rawTool) = rawInput.getOrElse(server -> tool)
      askPermissionFor(ujson.Obj(
        "name" -> "call_mcp_tool",
        "args" -> input(server, tool),
        "rawInput" -> input(rawServer, rawTool),
      ))

    private def askPermissionFor(
      toolCall: ujson.Obj,
      options: ujson.Arr = ujson.Arr(
        ujson.Obj("optionId" -> "allow-1", "kind" -> "allow_once", "name" -> "Allow"),
        ujson.Obj("optionId" -> "reject-1", "kind" -> "reject_once", "name" -> "Reject"),
      ),
    ): String =
      nextServerId += 1
      val id = nextServerId
      toolCall("toolCallId") = s"tc-$id"
      send(ujson.Obj(
        "jsonrpc" -> "2.0",
        "id" -> id,
        "method" -> "session/request_permission",
        "params" -> ujson.Obj(
          "sessionId" -> "sess-1",
          "toolCall" -> toolCall,
          "options" -> options,
        ),
      ))
      val resp = read()
      assertEquals(resp("id").num.toInt, id)
      val outcome = resp("result")("outcome")
      outcome.obj.get("optionId").flatMap(_.strOpt).getOrElse(outcome("outcome").str)

    /** Send an unsupported server-to-client JSON-RPC request and return its error code. */
    def askUnsupported(method: String): Int =
      nextServerId += 1
      val id = nextServerId
      send(ujson.Obj("jsonrpc" -> "2.0", "id" -> id, "method" -> method, "params" -> ujson.Obj()))
      val resp = read()
      assertEquals(resp("id").num.toInt, id)
      resp("error")("code").num.toInt

    /** Stream thinking, text, and finish the current `session/prompt`. */
    def answer(
      text: String,
      thinking: String = "",
      stopReason: String = "end_turn",
      usage: ujson.Obj = DefaultUsage,
    ): Unit =
      if thinking.nonEmpty then
        notifyUpdate(ujson.Obj(
          "sessionUpdate" -> "agent_thought_chunk",
          "content" -> ujson.Obj("type" -> "text", "text" -> thinking),
        ))
      if text.nonEmpty then
        notifyUpdate(ujson.Obj(
          "sessionUpdate" -> "agent_message_chunk",
          "content" -> ujson.Obj("type" -> "text", "text" -> text),
        ))
      reply(lastPromptId, ujson.Obj("stopReason" -> stopReason, "usage" -> usage))

    /** Fail the current `session/prompt` with a JSON-RPC error. */
    def failPrompt(code: Int, message: String): Unit =
      replyError(lastPromptId, code, message)

    /** Call our real loopback HTTP MCP server `tools/call` for `run_scala` and return its result object. */
    def mcpCall(code: String): ujson.Value =
      mcpPost("tools/call", ujson.Obj("name" -> "run_scala", "arguments" -> ujson.Obj("code" -> code)))("result")

    private val mcpReqId = AtomicInteger(0)
    def mcpPost(method: String, params: ujson.Obj, authOverride: Option[String] = None): ujson.Value =
      val payload =
        ujson.Obj("jsonrpc" -> "2.0", "id" -> mcpReqId.incrementAndGet(), "method" -> method, "params" -> params)
      val (status, body) = httpPost(mcpUrl.get, authOverride.orElse(mcpAuth), ujson.write(payload))
      assertEquals(status, 200, s"MCP $method returned HTTP $status: $body")
      ujson.read(body)

    def mcpNotify(method: String, params: ujson.Obj): Unit =
      val payload = ujson.Obj("jsonrpc" -> "2.0", "method" -> method, "params" -> params)
      val (status, _) = httpPost(mcpUrl.get, mcpAuth, ujson.write(payload))
      assertEquals(status, 202)

    def rawMcpPost(auth: Option[String], body: String): Int =
      httpPost(mcpUrl.get, auth, body)._1

    def rawMcpRequest(method: String, auth: Option[String]): Int =
      val conn = URI.create(mcpUrl.get).toURL.openConnection().nn.asInstanceOf[HttpURLConnection]
      conn.setRequestMethod(method)
      auth.foreach(conn.setRequestProperty("Authorization", _))
      val status = conn.getResponseCode
      conn.disconnect()
      status

    private def httpPost(url: String, auth: Option[String], body: String): (Int, String) =
      val conn = URI.create(url).toURL.openConnection().nn.asInstanceOf[HttpURLConnection]
      conn.setRequestMethod("POST")
      conn.setDoOutput(true)
      conn.setRequestProperty("Content-Type", "application/json")
      auth.foreach(conn.setRequestProperty("Authorization", _))
      val out = conn.getOutputStream.nn
      out.write(body.getBytes(UTF_8))
      out.close()
      val status = conn.getResponseCode
      val stream = if status >= 400 then Option(conn.getErrorStream) else Option(conn.getInputStream)
      val text = stream.map(s => String(s.readAllBytes().nn, UTF_8)).getOrElse("")
      conn.disconnect()
      (status, text)

  private val DefaultUsage = ujson.Obj(
    "inputTokens" -> 10,
    "outputTokens" -> 4,
    "cachedReadTokens" -> 5,
    "cachedWriteTokens" -> 2,
    "thoughtTokens" -> 1,
    "totalTokens" -> 21,
  )

  private val ModelEfforts: Map[String, List[String]] = Map(
    "gemini-4-neon" -> List("low", "medium", "high", "xhigh"),
    "gemini-4-carbon" -> List("low", "medium", "high"),
    "gemini-pro-orchestrator-neon" -> Nil,
  )

  private def configOptionsFor(model: String, effort: Option[String]): ujson.Arr =
    val modelsOpt = ujson.Obj(
      "id" -> "model",
      "name" -> "Model",
      "type" -> "select",
      "currentValue" -> model,
      "options" -> ujson.Arr(
        ujson.Obj("value" -> "gemini-4-neon", "name" -> "Gemini 4 Neon"),
        ujson.Obj("value" -> "gemini-4-carbon", "name" -> "Gemini 4 Carbon"),
        ujson.Obj("value" -> "gemini-pro-orchestrator-neon", "name" -> "Orchestrator (Neon)"),
      ),
    )
    val levels = ModelEfforts.getOrElse(model, Nil)
    if levels.isEmpty then ujson.Arr(modelsOpt)
    else
      ujson.Arr(
        modelsOpt,
        ujson.Obj(
          "id" -> "thought_level",
          "name" -> "Thinking Level",
          "type" -> "select",
          "currentValue" -> effort.getOrElse(levels.head),
          "options" -> ujson.Arr.from(levels.map(l => ujson.Obj("value" -> l, "name" -> l.capitalize))),
        ),
      )

  private val DefaultSession: ujson.Obj = ujson.Obj(
    "sessionId" -> "sess-1",
    "models" -> ujson.Obj(
      "availableModels" -> ujson.Arr(
        ujson.Obj("modelId" -> "gemini-4-neon-high", "name" -> "Gemini 4 Neon (High)"),
        ujson.Obj("modelId" -> "gemini-4-carbon-medium", "name" -> "Gemini 4 Carbon (Medium)"),
      ),
      "currentModelId" -> "gemini-4-neon-high",
    ),
    "configOptions" -> configOptionsFor("gemini-4-neon", Some("high")),
  )

  /** A model whose launches run `scripts` in order, each on its own thread. */
  private final class Harness(modelSpec: ModelSpec, scripts: (FakeCli => Unit)*):
    val launches = ConcurrentLinkedQueue[FakeCli]()
    val failure = AtomicReference[Throwable]()
    private val remaining = scripts.iterator
    val model = AntigravityModel(modelSpec, launch)
    def launch(spec: AntigravityCli.LaunchSpec): CliProcess.Handle =
      val cli = FakeCli(spec)
      launches.add(cli)
      val script = synchronized(if remaining.hasNext then remaining.next() else (_: FakeCli) => ())
      val thread = Thread { () =>
        try script(cli)
        catch
          case _: IOException if cli.stopped.get() => ()
          case NonFatal(e) =>
            failure.set(e)
            cli.process.stop()
      }
      thread.setDaemon(true)
      thread.start()
      cli.process
    def check(): Unit = Option(failure.get()).foreach(e => throw e)

  private val spec = ModelSpec("ag", "neon", "antigravity", "gemini-4-neon", None, None, ModelConfig())
  private val tools =
    List(ToolSpec("run_scala", "Run Scala.", """{"type":"object","properties":{"code":{"type":"string"}}}"""))
  private val quiet = StreamSink(_ => ())

  private def completion(h: Harness, history: List[Msg], sink: StreamSink = quiet): Completion =
    val c =
      try h.model.complete("system prompt", history, tools, sink, () => false)
      finally h.check()
    h.check()
    c

  private def assistant(c: Completion): Msg.Assistant = Msg.Assistant(c.text, c.toolCalls, c.native)

  test("the CLI starts in ACP mode with isolated custom agent, telemetry off, and loopback MCP server"):
    val h = Harness(spec, cli => { cli.handshake(); assertEquals(cli.nextPrompt(), "hello"); cli.answer("hi") })
    completion(h, List(Msg.User("hello")))
    val launched = h.launches.peek().nn
    val args = launched.launch.args
    assertEquals(
      args,
      List(
        "acp",
        "--agent",
        "atc",
        "--include-default-customizations=false",
        "--disable-telemetry",
        "--process-per-session"
      ),
    )
    assertEquals(launched.launch.system, "system prompt")
    assertEquals(launched.launch.webSearch, false)
    assert(launched.mcpUrl.exists(_.startsWith("http://127.0.0.1:")), launched.mcpUrl)
    assert(launched.mcpAuth.exists(_.startsWith("Bearer ")), launched.mcpAuth)

  test("custom agent markdown disables built-in tools by default and enables search_web only when web search is on"):
    val off = AntigravityCli.agentDefinition("Be helpful.", webSearch = false)
    assert(off.contains("name: atc"), off)
    assert(off.contains("tools: []"), off)
    assert(!off.contains("search_web"), off)
    assert(off.endsWith("---\nBe helpful.\n"), off)
    val on = AntigravityCli.agentDefinition("Be helpful.\n---\nMore.", webSearch = true)
    assert(on.contains("tools:\n  - search_web"), on)
    assert(on.endsWith("---\nBe helpful.\n---\nMore.\n"), on)
    val piped = AntigravityCli.agentDefinition("Header\n  | pipe line\n|second", webSearch = false)
    assert(piped.endsWith("---\nHeader\n  | pipe line\n|second\n"), piped)

  test("the CLI environment strips API key variables so the user's Antigravity plan is used"):
    for name <- List("GEMINI_API_KEY", "GOOGLE_API_KEY", "GOOGLE_GENAI_USE_VERTEXAI", "NODE_OPTIONS") do
      assert(AntigravityCli.Removed.contains(name), name)

  test("a tool call over loopback HTTP MCP returns to the agent, and the next request answers it in the same session"):
    // ACP updates and HTTP tool calls arrive on independent connections. Establish
    // the ordering this test asserts before the fake CLI issues its first tool call.
    val streamedFirst = CountDownLatch(1)
    val r1 = AtomicReference[ujson.Value]()
    val r2 = AtomicReference[ujson.Value]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        assertEquals(cli.nextPrompt(), "compute")
        cli.notifyUpdate(ujson.Obj(
          "sessionUpdate" -> "agent_message_chunk",
          "content" -> ujson.Obj("type" -> "text", "text" -> "Running..."),
        ))
        assert(streamedFirst.await(5, TimeUnit.SECONDS), "the first text update was not delivered")
        r1.set(cli.mcpCall("1 + 1"))
        r2.set(cli.mcpCall("2 + 2"))
        cli.answer("2 and 4")
        assertEquals(cli.nextPrompt(), "thanks")
        cli.answer("welcome")
      ,
    )
    val first = List(Msg.User("compute"))
    val call1 = completion(h, first, StreamSink(_ => streamedFirst.countDown()))
    assertEquals(call1.text, "Running...")
    assertEquals(call1.toolCalls.map(_.name), List("run_scala"))
    assertEquals(ujson.read(call1.toolCalls.head.arguments)("code").str, "1 + 1")
    assertEquals(call1.stop, CompletionStop.Complete)

    val step2 = first :+ assistant(call1) :+
      Msg.ToolResults(List(ToolResult(call1.toolCalls.head.id, "2", isError = false)))
    val call2 = completion(h, step2)
    assertEquals(call2.toolCalls.map(_.name), List("run_scala"))
    assertEquals(ujson.read(call2.toolCalls.head.arguments)("code").str, "2 + 2")

    val step3 = step2 :+ assistant(call2) :+
      Msg.ToolResults(List(ToolResult(call2.toolCalls.head.id, "boom", isError = true)))
    val streamed = StringBuilder()
    val answer = completion(h, step3, StreamSink(streamed.append(_)))
    assertEquals(answer.text, "2 and 4")
    assertEquals(streamed.toString, "2 and 4")
    assertEquals(answer.usage, TokenUsage(17, 4, 5))
    assertEquals(r1.get()("content")(0)("text").str, "2")
    assertEquals(r1.get()("isError").bool, false)
    assertEquals(r2.get()("content")(0)("text").str, "boom")
    assertEquals(r2.get()("isError").bool, true)

    assertEquals(completion(h, step3 :+ assistant(answer) :+ Msg.User("thanks")).text, "welcome")
    assertEquals(h.launches.size, 1)

  test("the loopback HTTP MCP server enforces bearer auth and HTTP methods"):
    val statuses = AtomicReference[(Int, Int, Int, Int)]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        val noAuth = cli.rawMcpPost(None, """{"jsonrpc":"2.0","id":1,"method":"tools/list"}""")
        val badAuth = cli.rawMcpPost(Some("Bearer wrong-token"), """{"jsonrpc":"2.0","id":1,"method":"tools/list"}""")
        val getStatus = cli.rawMcpRequest("GET", cli.mcpAuth)
        val deleteStatus = cli.rawMcpRequest("DELETE", cli.mcpAuth)
        statuses.set((noAuth, badAuth, getStatus, deleteStatus))
        cli.nextPrompt()
        cli.answer("ok")
      ,
    )
    completion(h, List(Msg.User("hi")))
    assertEquals(statuses.get(), (401, 401, 405, 200))

  test("concurrent MCP tool calls are served one by one without losing either result"):
    val r1 = AtomicReference[ujson.Value]()
    val r2 = AtomicReference[ujson.Value]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        assertEquals(cli.nextPrompt(), "both")
        val t1 = Thread(() => r1.set(cli.mcpCall("1 + 1")))
        val t2 = Thread(() => r2.set(cli.mcpCall("2 + 2")))
        t1.start()
        t2.start()
        t1.join(5000)
        t2.join(5000)
        assert(!t1.isAlive && !t2.isAlive, "both concurrent MCP calls should finish")
        cli.answer("done")
      ,
    )
    val first = List(Msg.User("both"))
    val call1 = completion(h, first)
    val code1 = ujson.read(call1.toolCalls.head.arguments)("code").str
    val out1 = if code1 == "1 + 1" then "2" else "4"
    val step2 = first :+ assistant(call1) :+
      Msg.ToolResults(List(ToolResult(call1.toolCalls.head.id, out1, isError = false)))
    val call2 = completion(h, step2)
    val code2 = ujson.read(call2.toolCalls.head.arguments)("code").str
    val out2 = if code2 == "1 + 1" then "2" else "4"
    val step3 = step2 :+ assistant(call2) :+
      Msg.ToolResults(List(ToolResult(call2.toolCalls.head.id, out2, isError = false)))
    assertEquals(completion(h, step3).text, "done")
    assertEquals(Set(code1, code2), Set("1 + 1", "2 + 2"))
    assertEquals(r1.get()("content")(0)("text").str, "2")
    assertEquals(r2.get()("content")(0)("text").str, "4")
    assertEquals(h.launches.size, 1)

  test("thinking streams to the sink and stays out of the answer"):
    val h = Harness(spec, cli => { cli.handshake(); cli.nextPrompt(); cli.answer("ten", thinking = "Count primes.") })
    val thought = StringBuilder()
    val streamed = StringBuilder()
    val reply = completion(h, List(Msg.User("how many?")), StreamSink(streamed.append(_), _ => (), thought.append(_)))
    assertEquals(thought.toString, "Count primes.")
    assertEquals(streamed.toString, "ten")
    assertEquals(reply.text, "ten")

  test("web search emits a note and toggling web search starts a new session"):
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.notifyUpdate(ujson.Obj("sessionUpdate" -> "tool_call", "name" -> "search_web", "toolCallId" -> "w1"))
        cli.answer("found it")
      ,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.answer("offline")
      ,
    )
    h.model.useWebSearch(true)
    val notes = scala.collection.mutable.ListBuffer[String]()
    val first = List(Msg.User("search"))
    val reply = completion(h, first, StreamSink(_ => (), notes += _))
    assert(notes.contains("web search"), notes)
    h.model.useWebSearch(false)
    completion(h, first :+ assistant(reply) :+ Msg.User("again"))
    assertEquals(h.launches.size, 2)
    assertEquals(h.launches.asScala.toList.map(_.launch.webSearch), List(true, false))

  test(
    "permission requests allow only offered ATC MCP tools (allow_once) and optional search_web, rejecting everything else"
  ):
    val decisionsOff = AtomicReference[List[String]]()
    val unsupportedCode = AtomicReference[Int]()
    val h1 = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        val allowAlwaysOnly = ujson.Arr(
          ujson.Obj("optionId" -> "always-1", "kind" -> "allow_always", "name" -> "Always"),
          ujson.Obj("optionId" -> "reject-1", "kind" -> "reject_once", "name" -> "Reject"),
        )
        decisionsOff.set(List(
          cli.askPermission("mcp_atc_run_scala"),
          cli.askPermission("mcp_atc_run_scala", allowAlwaysOnly),
          cli.askPermission("mcp_atc_other"),
          cli.askPermission("search_web"),
          cli.askPermission("run_command"),
          cli.askPermission("write_to_file"),
          cli.askMcpPermission("atc", "run_scala"),
          cli.askMcpPermission("atc", "other"),
          cli.askMcpPermission("evil", "run_scala"),
          cli.askMcpPermission("atc", "run_scala", rawInput = Some("atc" -> "other")),
          cli.askMcpPermission("atc", "run_scala", rawInput = Some("evil" -> "run_scala")),
          cli.askPermission("call_mcp_tool"),
        ))
        unsupportedCode.set(cli.askUnsupported("fs/read_text_file"))
        cli.answer("done")
      ,
    )
    completion(h1, List(Msg.User("hi")))
    assertEquals(
      decisionsOff.get(),
      List("allow-1", "cancelled", "reject-1", "reject-1", "reject-1", "reject-1")
        ++ List("allow-1", "reject-1", "reject-1", "reject-1", "reject-1", "reject-1"),
    )
    assertEquals(unsupportedCode.get(), -32601)

    val decisionSearchOn = AtomicReference[String]()
    val h2 = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        decisionSearchOn.set(cli.askPermission("search_web"))
        cli.answer("done")
      ,
    )
    h2.model.useWebSearch(true)
    completion(h2, List(Msg.User("hi")))
    assertEquals(decisionSearchOn.get(), "allow-1")

    val decisionsNoTools = AtomicReference[List[String]]()
    val h3 = Harness(
      spec,
      cli =>
        cli.handshake(connectMcp = false)
        cli.nextPrompt()
        decisionsNoTools.set(List(
          cli.askPermission("mcp_atc_run_scala"),
          cli.askMcpPermission("atc", "run_scala"),
          cli.askPermission("search_web"),
        ))
        cli.answer("summary")
      ,
    )
    h3.model.useWebSearch(true)
    h3.model.complete("compact", List(Msg.User("summarize")), Nil, quiet, () => false)
    h3.check()
    assertEquals(h3.launches.peek().nn.launch.webSearch, false)
    assertEquals(decisionsNoTools.get(), List("reject-1", "reject-1", "reject-1"))

  test("a history the session has not seen starts a new one, given the history as a transcript"):
    val transcript = AtomicReference[String]()
    val h = Harness(
      spec,
      cli => { cli.handshake(); cli.nextPrompt(); cli.answer("first") },
      cli => { cli.handshake(); transcript.set(cli.nextPrompt()); cli.answer("second") },
    )
    val first = List(Msg.User("hello"))
    completion(h, first)
    val rewritten = List(Msg.User("summary of hello"), Msg.Assistant("first", Nil, None), Msg.User("next"))
    assertEquals(completion(h, rewritten).text, "second")
    assertEquals(h.launches.size, 2)
    assert(h.launches.peek().nn.stopped.get(), "the replaced session is stopped")
    assert(transcript.get().contains("[user]\nsummary of hello"), transcript.get())
    assert(transcript.get().endsWith("[user, the latest message]\nnext"), transcript.get())

  test("a transcript beyond agy's prompt cap drops the oldest entries and keeps the latest message"):
    val transcript = AtomicReference[String]()
    val h = Harness(
      spec,
      cli => { cli.handshake(); cli.nextPrompt(); cli.answer("first") },
      cli => { cli.handshake(); transcript.set(cli.nextPrompt()); cli.answer("second") },
    )
    completion(h, List(Msg.User("hello")))
    val bulk = "é" * 20000 // 40 KB of UTF-8 each
    val older = (1 to 10).toList.flatMap(i =>
      List(Msg.User(s"question $i $bulk"), Msg.Assistant(s"answer $i", Nil, None))
    )
    assertEquals(completion(h, older :+ Msg.User("the follow-up")).text, "second")
    val text = transcript.get()
    assert(text.getBytes(UTF_8).length <= AntigravityCli.MaxPromptBytes, text.length)
    assert(text.endsWith("[user, the latest message]\nthe follow-up"), text.takeRight(200))
    assert(text.contains("[assistant]\nanswer 10"), "the newest entries stay")
    assert(!text.contains("question 1 "), "the oldest entries go first")
    assert(text.contains("earlier transcript entries were omitted to fit the prompt size limit"))

  test("an over-long prompt keeps its start and end within the byte limit, never splitting a character"):
    val text = "start " + ("😀" * 50000) + " end"
    val fitted = Providers.truncateMiddle(text, 10000)
    assert(fitted.getBytes(UTF_8).length <= 10000)
    assert(fitted.startsWith("start ") && fitted.endsWith(" end"))
    assert(fitted.contains("bytes omitted to fit the prompt size limit"))
    assertEquals(String(fitted.getBytes(UTF_8), UTF_8), fitted, "no code point is split")
    assertEquals(Providers.truncateMiddle("short", 10000), "short")
    val capped = Providers.transcriptWithImages(
      List(Msg.User("a"), Msg.Assistant("b", Nil, None), Msg.User("head " + ("x" * 300000) + " tail")),
      Some(20000),
    )._1
    assert(capped.getBytes(UTF_8).length <= 20000)
    assert(capped.contains("[user, the latest message]\nhead ") && capped.endsWith(" tail"))

  test("an out-of-turn MCP tool call is rejected and does not leak into the next turn"):
    val early = AtomicReference[ujson.Value]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        early.set(cli.mcpCall("1 + 1"))
        assertEquals(cli.nextPrompt(), "hello")
        cli.answer("hi")
      ,
    )
    assertEquals(completion(h, List(Msg.User("hello"))).text, "hi")
    assertEquals(early.get()("isError").bool, true)
    assert(early.get()("content")(0)("text").str.contains("only within a model turn"), early.get())

  test("a CLI that exits while idle recovers by starting a fresh session with a transcript"):
    val transcript = AtomicReference[String]()
    val idleExited = CountDownLatch(1)
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.answer("first")
        cli.process.stop()
        idleExited.countDown()
      ,
      cli =>
        cli.handshake()
        transcript.set(cli.nextPrompt())
        cli.answer("second")
      ,
    )
    val first = List(Msg.User("hello"))
    val reply = completion(h, first)
    assert(idleExited.await(5, TimeUnit.SECONDS))
    // Wait until the reader thread observes EOF and marks the CLI gone.
    TestHelpers.eventually("idle CLI exit to mark session unhealthy", timeoutMs = 5000L, pollMs = 5L)(
      !h.model.hasHealthySession
    )
    assertEquals(completion(h, first :+ assistant(reply) :+ Msg.User("again")).text, "second")
    assertEquals(h.launches.size, 2)
    assert(transcript.get().contains("[assistant]\nfirst"), transcript.get())
    assert(transcript.get().endsWith("[user, the latest message]\nagain"), transcript.get())

  test("a turn that finishes with an unanswered MCP call recovers on the next completion"):
    val orphaned = AtomicReference[ujson.Value]()
    val transcript = AtomicReference[String]()
    val callSeen = CountDownLatch(1)
    val desyncedDone = CountDownLatch(1)
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        val callThread = Thread(() => orphaned.set(cli.mcpCall("1 + 1")))
        callThread.start()
        if !callSeen.await(5, TimeUnit.SECONDS) then throw IOException("host did not receive MCP call")
        cli.answer("gave up")
        callThread.join(5000)
        if callThread.isAlive then throw IOException("orphaned MCP call did not unblock when turn finished")
        desyncedDone.countDown()
      ,
      cli =>
        cli.handshake()
        transcript.set(cli.nextPrompt())
        cli.answer("recovered")
      ,
    )
    val first = List(Msg.User("compute"))
    val call1 = completion(h, first)
    assertEquals(call1.toolCalls.map(_.name), List("run_scala"))
    callSeen.countDown()
    val finished = desyncedDone.await(5, TimeUnit.SECONDS)
    h.check()
    assert(finished, "desynced CLI script should finish")
    assertEquals(orphaned.get()("isError").bool, true)
    val nextHistory = first :+ assistant(call1) :+
      Msg.ToolResults(List(ToolResult(call1.toolCalls.head.id, "2", isError = false)))
    assertEquals(completion(h, nextHistory).text, "recovered")
    assertEquals(h.launches.size, 2)
    assert(transcript.get().contains("[tool result, id " + call1.toolCalls.head.id + "]\n2"), transcript.get())

  test("another system prompt or effort starts a new session"):
    val h = Harness(
      spec,
      cli => { cli.handshake(); cli.nextPrompt(); cli.answer("one") },
      cli => { cli.handshake(); cli.nextPrompt(); cli.answer("two") },
    )
    val first = List(Msg.User("hello"))
    val reply = completion(h, first)
    h.model.effort = Some("xhigh")
    completion(h, first :+ assistant(reply) :+ Msg.User("again"))
    assertEquals(h.launches.size, 2)
    assert(h.launches.asScala.last.configCalls.contains("thought_level" -> "xhigh"))

  test("a variant model id falls back to session/set_model without sending thought_level"):
    val variantSpec = spec.copy(modelId = "gemini-4-neon-xhigh")
    val h = Harness(variantSpec, cli => { cli.handshake(); cli.nextPrompt(); cli.answer("hi") })
    h.model.effort = Some("high")
    completion(h, List(Msg.User("hello")))
    val launched = h.launches.peek().nn
    assertEquals(launched.setModelCalls, List("gemini-4-neon-xhigh"))
    assertEquals(launched.configCalls, Nil)

  test("a failed ACP turn is an error with the CLI's message, and ends the session"):
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.failPrompt(-32001, "quota exceeded")
      ,
    )
    val error = intercept[IOException](h.model.complete("system", List(Msg.User("hi")), tools, quiet, () => false))
    assertEquals(error.getMessage, "Antigravity: quota exceeded")
    assert(h.launches.peek().nn.stopped.get())

  test("a CLI that exits reports its last stderr line"):
    val h = Harness(spec, cli => { cli.handshake(); cli.nextPrompt(); cli.process.stop() })
    val error = intercept[IOException](h.model.complete("system", List(Msg.User("hi")), tools, quiet, () => false))
    assertEquals(error.getMessage, "Antigravity exited: fake stderr line")

  test("a CLI that exits before it answers the first request reports its last stderr line too"):
    val h = Harness(spec, cli => cli.process.stop())
    val error = intercept[IOException](h.model.complete("system", List(Msg.User("hi")), tools, quiet, () => false))
    assertEquals(error.getMessage, "Antigravity exited: fake stderr line")

  test("a request sent after the CLI's output has ended fails at once"):
    val process = CliProcess.Handle(
      java.io.ByteArrayOutputStream(),
      java.io.ByteArrayInputStream(Array.emptyByteArray),
      () => (),
      () => "fake stderr line",
      java.nio.file.Path.of("/tmp/fake").nn,
    )
    val cli = AntigravityCli.start(process, Nil, allowWebSearch = false)
    intercept[IOException](cli.next())
    val error = intercept[IOException](cli.initialize())
    assertEquals(error.getMessage, "Antigravity exited: fake stderr line")

  test("close unblocks pending requests immediately and rejects later tool calls"):
    val stalled = TestPipe()
    val sent = CountDownLatch(1)
    val input = new java.io.ByteArrayOutputStream:
      override def flush(): Unit =
        super.flush()
        sent.countDown()
    val process = CliProcess.Handle(
      input,
      stalled.in,
      () => (), // intentionally does not close stdout
      () => "still running",
      java.nio.file.Path.of("/tmp/fake").nn,
    )
    val cli = AntigravityCli.start(process, Nil, allowWebSearch = false)
    val failure = AtomicReference[Throwable]()
    val caller = Thread(() =>
      try cli.initialize()
      catch case NonFatal(e) => failure.set(e)
      ()
    )
    caller.start()
    assert(sent.await(5, TimeUnit.SECONDS), "initialize() should write its request before close()")
    cli.close()
    caller.join(2000)
    assert(!caller.isAlive, "close() should unblock initialize() even when stdout stays open")
    assert(failure.get().isInstanceOf[IOException], String.valueOf(failure.get()))
    val late = cli.enqueueToolCall(ToolCall("agy-late", "run_scala", "{}")).get(1, TimeUnit.SECONDS)
    assert(late.isError)
    stalled.out.close()

  test("cancelling a request stops its CLI"):
    val waiting = CountDownLatch(1)
    val h = Harness(spec, cli => { cli.handshake(); cli.nextPrompt(); waiting.countDown() })
    val cancelled = AtomicBoolean(false)
    val request = ModelRequest()
    val error = AtomicReference[Throwable]()
    val caller = Thread(() =>
      try
        request.run(() => cancelled.get())(h.model.complete("system", List(Msg.User("hi")), tools, quiet, () => false))
      catch case NonFatal(e) => error.set(e)
      ()
    )
    caller.start()
    assert(waiting.await(5, TimeUnit.SECONDS))
    cancelled.set(true)
    request.recheck()
    caller.join(2000)
    assert(error.get().isInstanceOf[CancelledException], String.valueOf(error.get()))
    assert(h.launches.peek().nn.stopped.get())

  test("a one-shot call runs in its own CLI without MCP and picks the lowest effort when thinking is off"):
    val h = Harness(
      spec,
      cli =>
        cli.handshake(connectMcp = false)
        assertEquals(cli.nextPrompt(), "name it")
        cli.answer("Atlas")
      ,
    )
    assertEquals(h.model.simple(Some("be brief"), "name it", thinking = false).text, "Atlas")
    h.check()
    val launched = h.launches.peek().nn
    assertEquals(launched.mcpUrl, None)
    assert(!launched.launch.args.contains("--process-per-session"))
    assert(launched.configCalls.contains("thought_level" -> "low"), launched.configCalls)
    assert(launched.stopped.get())

  test("listed models come from session/new configOptions with each model's supported thinking levels"):
    val h = Harness(
      spec.copy(alias = "", modelId = ""),
      cli =>
        cli.handshake(connectMcp = false)
        cli.serveConfigUntilClose()
      ,
    )
    val listed = h.model.listModels()
    h.check()
    assertEquals(listed.map(_.modelId), List("gemini-4-neon", "gemini-4-carbon", "gemini-pro-orchestrator-neon"))
    assertEquals(listed.map(_.ref), List("ag/gemini-4-neon", "ag/gemini-4-carbon", "ag/gemini-pro-orchestrator-neon"))
    assertEquals(
      listed.map(_.displayName),
      List(Some("Gemini 4 Neon"), Some("Gemini 4 Carbon"), Some("Orchestrator (Neon)")),
    )
    assertEquals(
      listed.map(_.settings.efforts),
      List(
        Some(List("low", "medium", "high", "xhigh")),
        Some(List("low", "medium", "high")),
        Some(Nil),
      ),
    )

  test("listing falls back to availableModels when configOptions omits models"):
    val fallbackSession = ujson.Obj(
      "sessionId" -> "sess-1",
      "models" -> ujson.Obj(
        "availableModels" -> ujson.Arr(
          ujson.Obj("modelId" -> "gemini-4-neon-high", "name" -> "Gemini 4 Neon (High)"),
          ujson.Obj("modelId" -> "gemini-3.8-flash-low", "name" -> "Gemini 3.8 Flash (Low)"),
        )
      ),
    )
    val listed = AntigravityModel.models(spec.copy(alias = "", modelId = ""), fallbackSession, _ => Nil)
    assertEquals(listed.map(_.modelId), List("gemini-4-neon-high", "gemini-3.8-flash-low"))
    assertEquals(listed.map(_.displayName), List(Some("Gemini 4 Neon (High)"), Some("Gemini 3.8 Flash (Low)")))

  test("unauthenticated session/new tells the user how to sign in to Antigravity"):
    val h = Harness(
      spec,
      cli =>
        val init = cli.read()
        cli.reply(init("id"), ujson.Obj("protocolVersion" -> 1))
        val sess = cli.read()
        cli.replyError(sess("id"), -32000, "Authentication required")
      ,
    )
    val error = intercept[IOException](h.model.listModels())
    assert(error.getMessage.contains("agy"), error.getMessage)
    assert(error.getMessage.contains("agy acp --login"), error.getMessage)

  test("unauthenticated session/prompt tells the user how to sign in to Antigravity"):
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.failPrompt(-32000, "Authentication required")
      ,
    )
    val error = intercept[IOException](h.model.complete("system", List(Msg.User("hi")), tools, quiet, () => false))
    assertEquals(error.getMessage, AntigravityCli.AuthErrorMessage)
    assert(h.launches.peek().nn.stopped.get())

  test("token usage includes cached read and write tokens in input"):
    assertEquals(AntigravityCli.usageOf(DefaultUsage), TokenUsage(17, 4, 5))

  test("ACP stopReason values map to CompletionStop, keeping cancelled and max_turn_requests incomplete"):
    val cases = List(
      "end_turn" -> CompletionStop.Complete,
      "max_tokens" -> CompletionStop.Truncated,
      "refusal" -> CompletionStop.Blocked,
      "cancelled" -> CompletionStop.Incomplete,
      "max_turn_requests" -> CompletionStop.Incomplete,
    )
    for (reason, expected) <- cases do
      val h = Harness(spec, cli => { cli.handshake(); cli.nextPrompt(); cli.answer("partial", stopReason = reason) })
      val c = completion(h, List(Msg.User("hi")))
      assertEquals(c.stop, expected, reason)
      assertEquals(c.stopReason, reason)

  test("null JSON-RPC notification id and null MCP tool arguments are handled safely"):
    val streamedFirst = CountDownLatch(1)
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.send(ujson.Obj(
          "jsonrpc" -> "2.0",
          "id" -> ujson.Null,
          "method" -> "session/update",
          "params" -> ujson.Obj(
            "sessionId" -> "sess-1",
            "update" -> ujson.Obj(
              "sessionUpdate" -> "agent_message_chunk",
              "content" -> ujson.Obj("type" -> "text", "text" -> "Before call."),
            ),
          ),
        ))
        // ACP and HTTP are independent transports; make the asserted order explicit.
        assert(streamedFirst.await(5, TimeUnit.SECONDS), "the null-id notification was not delivered")
        val res = cli.mcpPost("tools/call", ujson.Obj("name" -> "run_scala", "arguments" -> ujson.Null))("result")
        if res("content")(0)("text").str != "ok" then throw IOException(s"unexpected tool result: $res")
        cli.answer("After call.")
      ,
    )
    val first = List(Msg.User("hi"))
    val call1 = completion(h, first, StreamSink(_ => streamedFirst.countDown()))
    assertEquals(call1.text, "Before call.")
    assertEquals(call1.toolCalls.map(_.arguments), List("{}"))
    val step2 = first :+ assistant(call1) :+
      Msg.ToolResults(List(ToolResult(call1.toolCalls.head.id, "ok", isError = false)))
    assertEquals(completion(h, step2).text, "After call.")

  test("ChatModel.create builds AntigravityModel for antigravity and agy APIs"):
    for api <- List("antigravity", "Antigravity", "agy", " AGY ") do
      val created = ChatModel.create(spec.copy(api = api))
      assert(created.isInstanceOf[AntigravityModel], api)
      created.close()

  test("loopback MCP server rejects unknown tools and methods, handles ping, and validates JSON"):
    val pingRes = AtomicReference[ujson.Value]()
    val unknownMethodRes = AtomicReference[ujson.Value]()
    val unknownToolRes = AtomicReference[ujson.Value]()
    val nonObjToolRes = AtomicReference[ujson.Value]()
    val badStatuses = AtomicReference[(Int, Int)]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        pingRes.set(cli.mcpPost("ping", ujson.Obj()))
        unknownMethodRes.set(cli.mcpPost("resources/list", ujson.Obj()))
        unknownToolRes.set(cli.mcpPost("tools/call", ujson.Obj("name" -> "run_command", "arguments" -> ujson.Obj())))
        badStatuses.set((
          cli.rawMcpPost(cli.mcpAuth, "{not valid json"),
          cli.rawMcpPost(cli.mcpAuth, "[1, 2, 3]"),
        ))
        nonObjToolRes.set(
          cli.mcpPost("tools/call", ujson.Obj("name" -> "run_scala", "arguments" -> ujson.Str("nope")))("result")
        )
        cli.answer("done")
      ,
    )
    val first = List(Msg.User("test"))
    val call1 = completion(h, first)
    assertEquals(call1.toolCalls.map(_.name), List("run_scala"))
    assertEquals(call1.toolCalls.map(_.arguments), List("{}"))
    val step2 = first :+ assistant(call1) :+
      Msg.ToolResults(List(ToolResult(call1.toolCalls.head.id, "ok", isError = false)))
    assertEquals(completion(h, step2).text, "done")
    assertEquals(pingRes.get()("result"), ujson.Obj())
    assertEquals(unknownMethodRes.get()("error")("code").num.toInt, -32601)
    assertEquals(unknownToolRes.get()("result")("isError").bool, true)
    assert(unknownToolRes.get()("result")("content")(0)("text").str.contains("Unknown tool"), unknownToolRes.get())
    assertEquals(nonObjToolRes.get()("content")(0)("text").str, "ok")
    assertEquals(badStatuses.get(), (400, 400))

  test("JSON-RPC responses with explicit null error succeed"):
    val h = Harness(
      spec,
      cli =>
        val init = cli.read()
        cli.send(ujson.Obj(
          "jsonrpc" -> "2.0",
          "id" -> init("id"),
          "result" -> ujson.Obj("protocolVersion" -> 1),
          "error" -> ujson.Null
        ))
        val sess = cli.read()
        cli.send(ujson.Obj("jsonrpc" -> "2.0", "id" -> sess("id"), "result" -> DefaultSession, "error" -> ujson.Null))
        val setModel = cli.read()
        cli.send(ujson.Obj(
          "jsonrpc" -> "2.0",
          "id" -> setModel("id"),
          "result" -> ujson.Obj("configOptions" -> configOptionsFor("gemini-4-neon", Some("high"))),
          "error" -> ujson.Null
        ))
        val prompt = cli.read()
        cli.notifyUpdate(ujson.Obj(
          "sessionUpdate" -> "agent_message_chunk",
          "content" -> ujson.Obj("type" -> "text", "text" -> "ok"),
        ))
        cli.send(ujson.Obj(
          "jsonrpc" -> "2.0",
          "id" -> prompt("id"),
          "result" -> ujson.Obj("stopReason" -> "end_turn", "usage" -> DefaultUsage),
          "error" -> ujson.Null
        ))
      ,
    )
    assertEquals(completion(h, List(Msg.User("hi"))).text, "ok")

  test("listed models sanitize multiline display names and normalize/filter effort levels"):
    val rawSession = ujson.Obj(
      "sessionId" -> "sess-1",
      "configOptions" -> ujson.Arr(
        ujson.Obj(
          "id" -> "model",
          "options" -> ujson.Arr(
            ujson.Obj("value" -> "gemini-4-neon", "name" -> "  Gemini 4 Neon\nwith extra line  "),
          ),
        ),
      ),
    )
    val listed = AntigravityModel.models(
      spec.copy(alias = "", modelId = ""),
      rawSession,
      _ => List("LOW", "bad effort", "minimal", "low", "High", "Ultra", "--flag"),
    )
    assertEquals(listed.map(_.displayName), List(Some("Gemini 4 Neon")))
    assertEquals(listed.map(_.settings.efforts), List(Some(List("low", "minimal", "high", "ultra"))))

    val fallback = ujson.Obj(
      "sessionId" -> "sess-1",
      "models" -> ujson.Obj(
        "availableModels" -> ujson.Arr(
          ujson.Obj("modelId" -> "m1", "name" -> "Line one\nLine two"),
        ),
      ),
    )
    val fallbackListed = AntigravityModel.models(spec.copy(alias = "", modelId = ""), fallback, _ => Nil)
    assertEquals(fallbackListed.map(_.displayName), List(Some("Line one")))

  test("continuation requires matching native turn identity and exact tool result count"):
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.answer("first")
      ,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.answer("second")
      ,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        // Intentionally aborted when the next completion rejects duplicated tool results and replaces this session.
        val _ = cli.rawMcpPost(
          cli.mcpAuth,
          """{"jsonrpc":"2.0","id":99,"method":"tools/call","params":{"name":"run_scala","arguments":{"code":"1 + 1"}}}""",
        )
      ,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        cli.answer("fresh-after-dup")
      ,
    )
    val first = List(Msg.User("hello"))
    val reply1 = completion(h, first)
    val foreignNative = reply1.native.map(_.copy(providerKey = "other-provider"))
    val foreignHistory = first :+ Msg.Assistant(reply1.text, reply1.toolCalls, foreignNative) :+ Msg.User("next")
    assertEquals(completion(h, foreignHistory).text, "second")
    assertEquals(h.launches.size, 2)

    val callStart = List(Msg.User("run"))
    val call1 = completion(h, callStart)
    val callId = call1.toolCalls.head.id
    val duplicated = callStart :+ assistant(call1) :+ Msg.ToolResults(List(
      ToolResult(callId, "2", isError = false),
      ToolResult(callId, "2", isError = false),
    ))
    assertEquals(completion(h, duplicated).text, "fresh-after-dup")
    assertEquals(h.launches.size, 4)

  test("MCP server rejects Origin and non-loopback Host headers"):
    val statuses = AtomicReference[(Int, Int)]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        cli.nextPrompt()
        val url = cli.mcpUrl.get
        val auth = cli.mcpAuth.get
        val client = okhttp3.OkHttpClient()
        val body =
          okhttp3.RequestBody.create(
            """{"jsonrpc":"2.0","id":1,"method":"ping"}""",
            okhttp3.MediaType.get("application/json")
          )
        val withOrigin = okhttp3.Request.Builder()
          .url(url)
          .header("Authorization", auth)
          .header("Origin", "https://evil.example")
          .post(body)
          .build()
        val originCode = scala.util.Using.resource(client.newCall(withOrigin).execute())(_.code)
        val wrongHost = okhttp3.Request.Builder()
          .url(url)
          .header("Authorization", auth)
          .header("Host", "evil.example")
          .post(body)
          .build()
        val hostCode = scala.util.Using.resource(client.newCall(wrongHost).execute())(_.code)
        statuses.set((originCode, hostCode))
        cli.answer("ok")
      ,
    )
    assertEquals(completion(h, List(Msg.User("ping"))).text, "ok")
    assertEquals(statuses.get(), (403, 403))

  test("AntigravityMcp serves concurrent ping requests immediately while a tools/call is blocked"):
    val callEntered = CountDownLatch(1)
    val releaseCall = CountDownLatch(1)
    val server = AntigravityMcp.create(
      tools,
      _ =>
        callEntered.countDown()
        CompletableFuture.supplyAsync(() =>
          releaseCall.await(5, TimeUnit.SECONDS)
          ToolResult("c1", "ok", isError = false)
        ),
    )
    server.start()
    val client = okhttp3.OkHttpClient.Builder().callTimeout(Duration.ofSeconds(3)).build()
    try
      val endpoint = server.endpoint
      val jsonType = okhttp3.MediaType.get("application/json")
      val callReq = okhttp3.Request.Builder()
        .url(endpoint.url)
        .header("Authorization", s"Bearer ${endpoint.token}")
        .post(
          okhttp3.RequestBody.create(
            """{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"run_scala","arguments":{"code":"1"}}}""",
            jsonType,
          )
        )
        .build()
      val callFuture = CompletableFuture.supplyAsync(() =>
        Using.resource(client.newCall(callReq).execute())(_.code)
      )
      assert(callEntered.await(3, TimeUnit.SECONDS))
      val pingReq = okhttp3.Request.Builder()
        .url(endpoint.url)
        .header("Authorization", s"Bearer ${endpoint.token}")
        .post(okhttp3.RequestBody.create("""{"jsonrpc":"2.0","id":2,"method":"ping"}""", jsonType))
        .build()
      val pingCode = Using.resource(client.newCall(pingReq).execute())(_.code)
      assertEquals(pingCode, 200)
      releaseCall.countDown()
      assertEquals(callFuture.get(3, TimeUnit.SECONDS), 200)
    finally
      Providers.closeOkHttp(client)
      server.close()

  test("ACP session/prompt and MCP tools/call carry image content blocks"):
    val sample = ImageInput("image/png", "iVBORw0KGgo=", label = "ui.png", width = 10, height = 10, byteSize = 8)
    val receivedPrompt = AtomicReference[ujson.Value]()
    val receivedMcp = AtomicReference[ujson.Value]()
    val h = Harness(
      spec,
      cli =>
        cli.handshake()
        receivedPrompt.set(cli.nextPromptBlocks())
        val mcpRes = cli.mcpPost(
          "tools/call",
          ujson.Obj("name" -> "run_scala", "arguments" -> ujson.Obj("code" -> "viewImage(\"ui.png\")")),
        )
        receivedMcp.set(mcpRes("result")("content"))
        cli.answer("saw it")
      ,
    )
    val start = List(Msg.User("describe", List(sample)))
    val first = completion(h, start)
    assertEquals(first.toolCalls.size, 1)
    val promptBlocks = receivedPrompt.get().nn.arr
    assertEquals(promptBlocks.map(_("type").str).toList, List("text", "image"))
    assertEquals(promptBlocks(1)("mimeType").str, "image/png")
    assertEquals(promptBlocks(1)("data").str, "iVBORw0KGgo=")

    val next = start :+ assistant(first) :+ Msg.ToolResults(
      List(ToolResult(first.toolCalls.head.id, "attached", isError = false, images = List(sample)))
    )
    assertEquals(completion(h, next).text, "saw it")
    val mcpBlocks = receivedMcp.get().nn.arr
    assertEquals(mcpBlocks.map(_("type").str).toList, List("text", "image"))
    assertEquals(mcpBlocks(1)("mimeType").str, "image/png")
    assertEquals(mcpBlocks(1)("data").str, "iVBORw0KGgo=")

  test("AntigravityCli.close does not call diagnostics when idle and finishes only once"):
    val diagCalls = java.util.concurrent.atomic.AtomicInteger(0)
    val toCli = TestPipe()
    val fromCli = TestPipe()
    val process = CliProcess.Handle(
      input = toCli.out,
      output = fromCli.in,
      stop = () => { toCli.out.close(); fromCli.out.close() },
      diagnostics = () => { diagCalls.incrementAndGet(); "" },
      directory = java.nio.file.Path.of("/tmp").nn,
    )
    val cli = AntigravityCli.start(process, Nil, allowWebSearch = false)
    cli.close()
    cli.close()
    assertEquals(diagCalls.get(), 0, "idle close must not invoke diagnostics()")
