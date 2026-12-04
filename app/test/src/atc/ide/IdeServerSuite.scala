package atc.ide

import atc.{Cli, TestEnv}
import atc.perms.{Access, Decision, ExecRequest, FileRequest, NetRequest, Perm}

import java.io.{ByteArrayOutputStream, InputStream, OutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.util.control.NonFatal

/** Unit tests for [[IdeProtocol]] and end-to-end tests for [[IdeServer]] over in-memory JSONL streams. */
class IdeServerSuite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  /** Thread-safe in-memory InputStream without `PipedInputStream`'s single-writer thread affinity. */
  private final class QueueInputStream extends InputStream:
    private val chunks = LinkedBlockingQueue[Array[Byte]]()
    private val eofSentinel = new Array[Byte](0)
    private var current: Array[Byte] = eofSentinel
    private var pos: Int = 0
    private var eof: Boolean = false

    def pushLine(line: String): Unit =
      val bytes = (line + "\n").getBytes(UTF_8)
      if bytes.nonEmpty then chunks.put(bytes)

    def closeInput(): Unit = chunks.put(eofSentinel)

    private def ensureChunk(): Boolean =
      if eof then false
      else if pos < current.length then true
      else
        val next = chunks.take()
        if next eq eofSentinel then
          eof = true
          false
        else
          current = next
          pos = 0
          true

    override def read(): Int =
      if !ensureChunk() then -1
      else
        val b = current(pos) & 0xff
        pos += 1
        b

    override def read(b: Array[Byte], off: Int, len: Int): Int =
      if len == 0 then 0
      else if !ensureChunk() then -1
      else
        val n = math.min(len, current.length - pos)
        System.arraycopy(current, pos, b, off, n)
        pos += n
        n

  /** Drives an in-process [[IdeServer]] over thread-safe UTF-8 JSONL streams. */
  private final class IdeHarness(args: Cli.Args, globalDir: Path):
    private val clientToServer = QueueInputStream()
    private val events = LinkedBlockingQueue[ujson.Obj]()

    private val eventOut = new OutputStream:
      private val lineBuf = ByteArrayOutputStream()
      override def write(b: Int): Unit = synchronized:
        if b == '\n' then flushLine()
        else lineBuf.write(b)
      override def write(b: Array[Byte], off: Int, len: Int): Unit = synchronized:
        var i = off
        val end = off + len
        while i < end do
          val ch = b(i)
          if ch == '\n' then flushLine()
          else lineBuf.write(ch)
          i += 1
      private def flushLine(): Unit =
        val line = lineBuf.toString(UTF_8).trim
        lineBuf.reset()
        if line.nonEmpty then events.put(ujson.read(line).obj)

    @volatile var exitCode: Option[Int] = None
    @volatile var failure: Option[Throwable] = None

    private val serverThread = Thread(() =>
      try
        val ps = PrintStream(eventOut, true, UTF_8)
        exitCode = Some(IdeServer(args, clientToServer, ps, globalDir).run())
      catch case NonFatal(e) => failure = Some(e)
    )
    serverThread.setDaemon(true)
    serverThread.start()

    def send(obj: ujson.Obj): Unit = clientToServer.pushLine(ujson.write(obj))

    def nextEvent(timeoutSec: Long = 20): ujson.Obj =
      val ev = events.poll(timeoutSec, TimeUnit.SECONDS)
      assert(ev != null, s"Timed out waiting for IDE event (failure=$failure)")
      ev.nn

    def collectUntil(predicate: ujson.Obj => Boolean, timeoutSec: Long = 120): List[ujson.Obj] =
      val buf = scala.collection.mutable.ListBuffer[ujson.Obj]()
      val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(timeoutSec)
      var matched = false
      while !matched do
        val remainingMs = TimeUnit.NANOSECONDS.toMillis(deadline - System.nanoTime()).max(1L)
        val ev = events.poll(remainingMs, TimeUnit.MILLISECONDS)
        assert(ev != null, s"Timed out waiting for matching event. Collected so far: ${buf.map(_("type").str)}")
        val obj = ev.nn
        buf += obj
        if predicate(obj) then matched = true
      buf.toList

    def close(): Unit =
      try send(ujson.Obj("type" -> "quit"))
      catch case NonFatal(_) => ()
      clientToServer.closeInput()
      serverThread.join(10000)
      failure.foreach(throw _)

  private def setupEchoProject(extraProjectConfig: String = ""): (Path, Path) =
    val home = TestEnv.tempDir("atc-ide-home").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    Files.createDirectories(globalDir)
    Files.writeString(
      globalDir.resolve("config.json"),
      """{
        |  "providers": {
        |    "echo": { "api": "echo", "models": { "echo": {} } }
        |  },
        |  "model": "echo",
        |  "predictInput": false
        |}
        |""".stripMargin,
    )
    val project = TestEnv.tempDir("atc-ide-proj").toRealPath().nn
    val projectAtc = project.resolve(".atc").nn
    Files.createDirectories(projectAtc)
    val extra = if extraProjectConfig.isEmpty then "" else ",\n" + extraProjectConfig
    Files.writeString(
      projectAtc.resolve("config.json"),
      s"""{
         |  "files": [
         |    { "path": ".", "access": "write" },
         |    { "path": "secrets", "classified": true }
         |  ]$extra
         |}
         |""".stripMargin,
    )
    (project, globalDir)

  test("IdeProtocol encodes permission requests with visible escaping and fails closed on unknown decisions"):
    val req = FileRequest(
      Path.of("a\nb.txt").nn,
      Access.Write,
      Perm(Access.Read, classified = false, locked = false),
      "bad\u202ereason\nline2",
    )
    val encoded = IdeProtocol.permissionRequest("req-1", req, Some(".atc/config.json"))
    assertEquals(encoded("type").str, "permission_request")
    assertEquals(encoded("kind").str, "file")
    assertEquals(encoded("saveTarget").str, ".atc/config.json")
    assert(!encoded("reason").str.contains('\n'))
    assert(!encoded("reason").str.contains('\u202e'))
    assert(encoded("reason").str.contains("\\u202e"))

    val execReq = ExecRequest(List("npm test"), "run tests")
    assertEquals(IdeProtocol.permissionRequest("req-2", execReq, None)("kind").str, "exec")
    val netReq = NetRequest(List("example.com"), "fetch docs")
    assertEquals(IdeProtocol.permissionRequest("req-3", netReq, None)("kind").str, "network")

    assertEquals(IdeProtocol.parsePermissionDecision(ujson.Obj("decision" -> "allow_once"), true), Decision.AllowOnce)
    assertEquals(
      IdeProtocol.parsePermissionDecision(ujson.Obj("decision" -> "allow_always"), allowAlwaysPermitted = true),
      Decision.AllowAlways,
    )
    assertEquals(
      IdeProtocol.parsePermissionDecision(ujson.Obj("decision" -> "allow_always"), allowAlwaysPermitted = false),
      Decision.AllowSession,
    )
    assertEquals(
      IdeProtocol.parsePermissionDecision(ujson.Obj("decision" -> "revise", "instructions" -> "use read only"), true),
      Decision.Revise("use read only"),
    )
    assertEquals(IdeProtocol.parsePermissionDecision(ujson.Obj("decision" -> "bogus"), true), Decision.Deny)
    // Skill approval never permits session-wide grants.
    assertEquals(IdeProtocol.parseSkillDecision(ujson.Obj("decision" -> "allow_session")), Decision.Deny)
    assertEquals(IdeProtocol.parseSkillDecision(ujson.Obj("decision" -> "allow_once")), Decision.AllowOnce)

  test("end-to-end IDE session runs REPL turns, permissions, askUser, classified print, mode switch, and resume"):
    val (project, globalDir) = setupEchoProject()
    val outside = TestEnv.outsideDir("secret-outside")
    Files.createDirectories(project.resolve("secrets"))
    Files.writeString(project.resolve("secrets/token.txt"), "sk-live-12345")

    val harness = IdeHarness(Cli.Args(cwd = project, ide = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last
      assertEquals(ready("protocolVersion").num.toInt, IdeProtocol.ProtocolVersion)
      assertEquals(ready("state")("mode").str, "full")
      assertEquals(ready("state")("cwdReadable").bool, true)

      // 1. Run a persistent Scala REPL turn that writes a file and prints classified data.
      harness.send(
        ujson.Obj(
          "type" -> "prompt",
          "text" ->
            """run: val answer = 40; write("hello.txt", "hi\n"); println(readClassified("secrets/token.txt").map(_.startsWith("sk-live"))); answer""",
        )
      )
      val turn1 = harness.collectUntil(_("type").str == "turn_end")
      assert(turn1.exists(_("type").str == "tool_start"), s"Expected tool_start in $turn1")
      val fileChanged = turn1.find(_("type").str == "file_changed")
      assert(fileChanged.isDefined, s"Expected file_changed in $turn1")
      assertEquals(fileChanged.get("path").str, "hello.txt")
      assert(fileChanged.get("preview").str.contains("+ hi"))

      val classifiedPrint = turn1.find(e => e("type").str == "tool_print" && e("classified").bool)
      assert(classifiedPrint.isDefined, s"Expected classified tool_print in $turn1")
      assert(classifiedPrint.get("text").str.contains("true"))

      val toolEnd = turn1.find(_("type").str == "tool_end").get
      assertEquals(toolEnd("success").bool, true)
      assert(!toolEnd("output").str.contains("sk-live-12345"), "Secret must never leak into model tool output")

      // 2. Direct /run reuses REPL state from turn 1 (`answer`).
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> "answer + 2"))
      val runEvents = harness.collectUntil(_("type").str == "turn_end")
      val runEnd = runEvents.find(_("type").str == "tool_end").get
      assertEquals(runEnd("success").bool, true)
      assert(runEnd("output").str.contains("42"), s"Expected 42 in ${runEnd("output").str}")

      // 3. Interactive permission prompt: requestFiles for outside file, allow once.
      val outsideFile = outside.resolve("o.txt").toString.replace("\\", "\\\\")
      harness.send(
        ujson.Obj(
          "type" -> "run_scala",
          "code" -> s"""requestFiles("$outsideFile", Access.Read, "read external note") { read("$outsideFile") }""",
        )
      )
      val permReq = harness.collectUntil(_("type").str == "permission_request").last
      assertEquals(permReq("kind").str, "file")
      assertEquals(permReq("reason").str, "read external note")
      harness.send(ujson.Obj("type" -> "permission_response", "id" -> permReq("id").str, "decision" -> "allow_once"))
      val permDone = harness.collectUntil(_("type").str == "turn_end")
      val permToolEnd = permDone.find(_("type").str == "tool_end").get
      assertEquals(permToolEnd("success").bool, true)
      assert(permToolEnd("output").str.contains("secret-outside"))

      // 4. Interactive askUser prompt.
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> """ask("Color?", List("red", "blue"))"""))
      val askReq = harness.collectUntil(_("type").str == "ask_request").last
      assertEquals(askReq("question").str, "Color?")
      assertEquals(askReq("options").arr.map(_.str).toList, List("red", "blue"))
      harness.send(ujson.Obj("type" -> "ask_response", "id" -> askReq("id").str, "answer" -> "blue"))
      val askDone = harness.collectUntil(_("type").str == "turn_end")
      val askEnd = askDone.find(_("type").str == "tool_end").get
      assert(askEnd("output").str.contains("Some(\"blue\")"), askEnd("output").str)

      // 4b. Slash commands return structured output blocks.
      harness.send(ujson.Obj("type" -> "command", "line" -> "/help"))
      val helpEvt = harness.collectUntil(_("type").str == "output_block").last
      assertEquals(helpEvt("title").str, "ATC Commands")
      assertEquals(helpEvt("language").str, "markdown")
      assert(helpEvt("content").str.contains("/mode"))

      harness.send(ujson.Obj("type" -> "command", "line" -> "/interface read"))
      val apiEvt = harness.collectUntil(_("type").str == "output_block").last
      assertEquals(apiEvt("language").str, "scala")
      assert(apiEvt("content").str.contains("def read"))

      // 5. Switch mode to read-only and verify compile-time write rejection.
      harness.send(ujson.Obj("type" -> "set_mode", "mode" -> "readonly"))
      val modeState = harness.collectUntil(e => e("type").str == "state" && e("mode").str == "read-only").last
      assertEquals(modeState("mode").str, "read-only")

      harness.send(ujson.Obj("type" -> "run_scala", "code" -> """write("blocked.txt", "no")"""))
      val roDone = harness.collectUntil(_("type").str == "turn_end")
      val roEnd = roDone.find(_("type").str == "tool_end").get
      assertEquals(roEnd("success").bool, false)

      // 6. Save, clear, and resume session.
      val saveFile = project.resolve("saved-session.json").toString
      harness.send(ujson.Obj("type" -> "save_session", "path" -> saveFile))
      harness.collectUntil(e => e("type").str == "success" && e("message").str.contains("Saved conversation"))

      harness.send(ujson.Obj("type" -> "new_session"))
      harness.collectUntil(_("type").str == "session_cleared")

      harness.send(ujson.Obj("type" -> "resume_session", "path" -> saveFile))
      val resumed = harness.collectUntil(_("type").str == "history_restored").last
      assert(resumed("messages").arr.nonEmpty, "Expected restored messages")
    finally harness.close()

  test("untrusted project grants trigger trust_request and fail closed when declined"):
    val (project, globalDir) = setupEchoProject("""  "commands": ["echo *"]""")
    val harness = IdeHarness(Cli.Args(cwd = project, ide = true), globalDir)
    try
      val trustReq = harness.collectUntil(_("type").str == "trust_request").last
      assertEquals(trustReq("changed").bool, false)
      assert(trustReq("diff").arr.nonEmpty)

      // Decline trust -> runs without untrusted command pre-approval.
      harness.send(ujson.Obj("type" -> "trust_response", "id" -> trustReq("id").str, "choice" -> "without"))
      val ready = harness.collectUntil(_("type").str == "ready").last
      assert(!ready("state")("policySummary").str.contains("echo *"))
    finally harness.close()

    // Second run: explicitly trust -> grants load and subsequent run no longer prompts.
    val harness2 = IdeHarness(Cli.Args(cwd = project, ide = true), globalDir)
    try
      val trustReq2 = harness2.collectUntil(_("type").str == "trust_request").last
      harness2.send(ujson.Obj("type" -> "trust_response", "id" -> trustReq2("id").str, "choice" -> "trust"))
      val ready2 = harness2.collectUntil(_("type").str == "ready").last
      assert(ready2("state")("policySummary").str.contains("echo *"))
    finally harness2.close()

  test("first-run setup_required transitions seamlessly into a ready session with provider and project init"):
    val home = TestEnv.tempDir("atc-ide-firstrun-home").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    val project = TestEnv.tempDir("atc-ide-firstrun-proj").toRealPath().nn

    val harness = IdeHarness(Cli.Args(cwd = project, ide = true), globalDir)
    try
      val setup = harness.collectUntil(_("type").str == "setup_required").last
      assertEquals(setup("reason").str, "first_run")
      assertEquals(setup("globalConfigExists").bool, false)
      assertEquals(setup("projectConfigExists").bool, false)
      assert(setup("presets").arr.exists(_("name").str == "anthropic"))
      assert(setup("presets").arr.exists(_("name").str == "openai"))
      assert(setup("presets").arr.exists(_("name").str == "chatgpt"))

      harness.send(
        ujson.Obj(
          "type" -> "save_provider",
          "name" -> "local-echo",
          "api" -> "echo",
          "selectModel" -> "demo",
          "initProject" -> true,
        )
      )
      val events = harness.collectUntil(_("type").str == "ready")
      val savedEvt = events.find(_("type").str == "provider_saved")
      assert(savedEvt.isDefined, s"Expected provider_saved in $events")
      assertEquals(savedEvt.get("provider").str, "local-echo")
      assertEquals(savedEvt.get("createdGlobal").bool, true)

      val ready = events.last
      assertEquals(ready("state")("model")("ref").str, "local-echo/demo")
      assertEquals(ready("state")("projectConfigExists").bool, true)
      assertEquals(ready("state")("cwdReadable").bool, true)
      assert(Files.isRegularFile(globalDir.resolve("config.json")))
      assert(Files.isRegularFile(project.resolve(".atc/config.json")))
    finally harness.close()

  test("in-session provider, model, key, and scoped effort configuration never leaks API keys"):
    val (project, globalDir) = setupEchoProject()
    val harness = IdeHarness(Cli.Args(cwd = project, ide = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last
      assert(ready("state")("providers").arr.exists(_("name").str == "echo"))

      // 1. Add custom OpenAI-compatible provider with secret key (saved to keys.properties, never echoed back).
      val secretValue = "sk-super-secret-do-not-leak-999"
      harness.send(
        ujson.Obj(
          "type" -> "save_provider",
          "name" -> "ollama",
          "api" -> "openai",
          "url" -> "http://localhost:11434/v1",
          "apiKey" -> secretValue,
        )
      )
      val addEvents =
        harness.collectUntil(e => e("type").str == "state" && e("providers").arr.exists(_("name").str == "ollama"))
      val rawEventsStr = addEvents.map(ujson.write(_)).mkString("\n")
      assert(!rawEventsStr.contains(secretValue), "API key must never appear in emitted IDE events")
      val ollama = addEvents.last("providers").arr.find(_("name").str == "ollama").get
      assertEquals(ollama("keyBound").bool, true)
      assertEquals(ollama("url").str, "http://localhost:11434/v1")
      assert(Files.readString(globalDir.resolve("keys.properties")).nn.contains(secretValue))

      // 2. Configure an explicit model with custom displayName, reasoning effort, efforts list, and contextWindow.
      harness.send(
        ujson.Obj(
          "type" -> "configure_model",
          "provider" -> "ollama",
          "alias" -> "qwen",
          "modelId" -> "qwen2.5-coder:32b",
          "displayName" -> "Qwen Coder",
          "reasoning" -> "high",
          "efforts" -> ujson.Arr("low", "medium", "high"),
          "contextWindow" -> "128k",
          "webSearch" -> false,
        )
      )
      val modelState =
        harness.collectUntil(e =>
          e("type").str == "state" && e("models").arr.exists(_("ref").str == "ollama/qwen")
        ).last
      val qwenSpec = modelState("models").arr.find(_("ref").str == "ollama/qwen").get
      assertEquals(qwenSpec("displayName").str, "Qwen Coder")
      assertEquals(qwenSpec("reasoning").str, "high")
      assertEquals(qwenSpec("contextWindow").str, "128k")

      // 3. Switch to ollama/qwen and set effort with global scope.
      harness.send(ujson.Obj("type" -> "set_model", "model" -> "ollama/qwen", "scope" -> "session"))
      val switched = harness.collectUntil(e => e("type").str == "state" && e("model")("ref").str == "ollama/qwen").last
      assertEquals(switched("model")("effort").str, "high")

      harness.send(ujson.Obj("type" -> "set_effort", "effort" -> "low", "scope" -> "global"))
      val effState = harness.collectUntil(e => e("type").str == "state" && e("model")("effort").str == "low").last
      assertEquals(effState("defaultEffort").str, "low")

      // 4. Attempting to disable active provider fails safely; switching back allows disabling it.
      harness.send(ujson.Obj("type" -> "toggle_provider", "name" -> "ollama", "enabled" -> false))
      val blockedErr = harness.collectUntil(_("type").str == "error").last
      assert(blockedErr("message").str.contains("switch to another model"), blockedErr("message").str)

      harness.send(ujson.Obj("type" -> "set_model", "model" -> "echo/echo", "scope" -> "session"))
      harness.collectUntil(e => e("type").str == "state" && e("model")("ref").str == "echo/echo")

      harness.send(ujson.Obj("type" -> "toggle_provider", "name" -> "ollama", "enabled" -> false))
      val disabledState = harness.collectUntil(e =>
        e("type").str == "state" && e("providers").arr.exists(p => p("name").str == "ollama" && !p("enabled").bool)
      ).last
      assertEquals(disabledState("providers").arr.find(_("name").str == "ollama").get("enabled").bool, false)

      // 5. /providers, /cost, and /perms slash commands emit open_panel events, and state includes breakdown/policy fields.
      assert(disabledState("context").obj.contains("fixedTokens"))
      assert(disabledState("context").obj.contains("historyTokens"))
      assert(disabledState("usage").obj.contains("byPurpose"))
      assert(disabledState("policy").obj.contains("fileRules"))
      assert(disabledState("policy")("fileRules").arr.nonEmpty)

      harness.send(ujson.Obj("type" -> "command", "line" -> "/providers"))
      val panelEvt = harness.collectUntil(_("type").str == "open_panel").last
      assertEquals(panelEvt("panel").str, "providers")

      harness.send(ujson.Obj("type" -> "command", "line" -> "/cost"))
      val costPanelEvt = harness.collectUntil(_("type").str == "open_panel").last
      assertEquals(costPanelEvt("panel").str, "cost")

      harness.send(ujson.Obj("type" -> "command", "line" -> "/perms"))
      val permsPanelEvt = harness.collectUntil(_("type").str == "open_panel").last
      assertEquals(permsPanelEvt("panel").str, "permissions")
    finally harness.close()
