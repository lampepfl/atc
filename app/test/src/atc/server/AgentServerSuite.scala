package atc.server

import atc.{Cli, ProcessFixture, ScalaSource, SessionCore, TestEnv, TestImages}
import atc.agent.{AgentMessages, SessionSnapshot, SessionStore, StreamRate}
import atc.commands.ConfigCommands
import atc.config.{ModelConfig, ModelSpec, ProviderEdits}
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.{ImageInput, Images, LocalServer, Msg, TokenUsage, ToolCall, ToolResult}
import atc.perms.{Access, Decision, ExecRequest, FileRequest, MemoryRequest, NetRequest, Perm, PermissionRequest}
import atc.platform.PlatformPath
import atc.protocol.Wire
import atc.skills.{DiffLineKind, SkillDiffLine, SkillFileAction, SkillFilePreview, SkillWritePreview}

import java.io.StringReader
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import scala.util.control.NonFatal

/** Unit tests for [[ServerProtocol]] and end-to-end tests for [[AgentServer]] over in-memory JSONL streams. */
class AgentServerSuite extends munit.FunSuite, ServerFixture:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  test("state usage totals include exactly the listed purposes, including cached input"):
    val rows = List("turns" -> TokenUsage(100, 8, 40), "prediction" -> TokenUsage(12, 3, 5))
    val usage = ServerProtocol.sessionUsage(rows, toolCalls = 2)
    assertEquals(usage.byPurpose.map(_.purpose), rows.map(_._1))
    assertEquals((usage.input, usage.output, usage.cacheRead), (112L, 11L, 45L))
    assertEquals(usage.toolCalls, 2)
    assertEquals(ServerProtocol.sessionUsage(Nil, 0).input, 0L)

  test("image parsing stops at the first invalid attachment or cancellation"):
    val invalid = ujson.Arr(0, ujson.Obj("data" -> ""))
    var checks = 0
    def cancelled(): Boolean =
      checks += 1
      checks > 1
    val parsed = ServerProtocol.parseImagesValue(Some(invalid), cancelled)
    assert(parsed.left.exists(_.contains("Each entry")))
    assertEquals(checks, 1)
    assertEquals(ServerProtocol.parseImagesValue(Some(invalid), () => true), Right(Nil))
    val tooMany = ujson.Arr.from(List.fill(Images.MaxImagesPerMessage + 1)(ujson.Null))
    assert(ServerProtocol.parseImagesValue(Some(tooMany)).left.exists(_.contains("Too many images")))

  test("IDE speed samples span reasoning and reply chunks but exclude searches and prior responses"):
    var now = 0L
    val events = scala.collection.mutable.ListBuffer.empty[ujson.Obj]
    val ui = ServerAgentUi(event => events += Wire.encode(event), AtomicInteger(), StreamRate(() => now))
    def hasRate = events.last.obj.contains("tokensPerSecond")
    ui.thinkingDelta("first chunk")
    assert(!hasRate)
    now += 100_000_000L
    (1 to 60).foreach(_ => ui.thinkingDelta("x"))
    assert(!hasRate)
    now += 150_000_000L
    ui.thinkingDelta("x" * 60)
    assertEquals(events.last("tokensPerSecond").num, 120.0)
    ui.assistantNote("")
    now += 250_000_000L
    ui.assistantDelta("x" * 40)
    assertEquals(events.last("tokensPerSecond").num, 80.0)
    ui.assistantNote("web search")
    now += 500_000_000L
    ui.assistantDelta("after search")
    assert(!hasRate)
    ui.assistantEnd()
    now += 500_000_000L
    ui.assistantDelta("next response")
    assert(!hasRate)

  test("ServerProtocol encodes permission, ask, and skill requests with visible escaping and fails closed"):
    // Use a Windows-portable Path here and verify control/newline/bidi escaping directly so the
    // test passes across Linux, macOS, and Windows (Windows rejects `\n` inside Path.of).
    assertEquals(PermissionRequest.visible("a\nb.txt"), "a\\nb.txt")
    val req = FileRequest(
      Path.of("notes.txt").nn,
      Access.Write,
      Perm(Access.Read, classified = false, locked = false),
      "bad\u202ereason\nline2",
    )
    val encoded = Wire.encode(ServerProtocol.permissionRequest("req-1", req, Some(".atc/config.json")))
    assertEquals(encoded("type").str, "permission_request")
    assertEquals(encoded("kind").str, "file")
    assertEquals(encoded("saveTarget").str, ".atc/config.json")
    assert(!encoded("reason").str.contains('\n'))
    assert(!encoded("reason").str.contains('\u202e'))
    assert(encoded("reason").str.contains("\\u202e"))

    val askEnc =
      Wire.encode(ServerProtocol.askRequest("req-ask", "Pick\u202eone\nnow", List("opt\u202e1"), multiple = false))
    assert(!askEnc.value.contains("startupRememberLabel"))
    assert(!askEnc("question").str.contains('\u202e'))
    assert(!askEnc("options").arr.head.str.contains('\u202e'))

    val skillPreview = SkillWritePreview(
      name = "demo",
      isUpdate = false,
      displayDir = ".atc/skills/demo",
      disableModelInvocation = true,
      reason = "why\u202e",
      notes = List("note\u202e"),
      files = List(
        SkillFilePreview(
          relativePath = "SKILL\u202e.md",
          action = SkillFileAction.Create,
          addedLines = 1,
          removedLines = 0,
          lines = List(SkillDiffLine(DiffLineKind.Added, "hidden\u202einstruction")),
        )
      ),
    )
    val skillEnc = Wire.encode(ServerProtocol.skillRequest("req-skill", skillPreview))
    assert(!skillEnc("reason").str.contains('\u202e'))
    assert(!skillEnc("files").arr.head("relativePath").str.contains('\u202e'))
    assert(!skillEnc("files").arr.head("lines").arr.head("text").str.contains('\u202e'))

    val execReq = ExecRequest(List("npm test"), "run tests")
    assertEquals(Wire.encode(ServerProtocol.permissionRequest("req-2", execReq, None))("kind").str, "exec")
    val netReq = NetRequest(List("example.com"), "fetch docs")
    assertEquals(Wire.encode(ServerProtocol.permissionRequest("req-3", netReq, None))("kind").str, "network")
    val memReq = MemoryRequest("global/prefs", Access.Read, Perm(Access.None, false), "read\u202eprefs")
    val memEnc = Wire.encode(ServerProtocol.permissionRequest("req-4", memReq, None))
    assertEquals(memEnc("kind").str, "memory")
    assertEquals(memEnc("memory")("namespace").str, "global/prefs")
    assert(!memEnc("reason").str.contains('\u202e'))

    assertEquals(
      ServerProtocol.parsePermissionDecision(ujson.Obj("decision" -> "allow_once"), true),
      Decision.AllowOnce
    )
    assertEquals(
      ServerProtocol.parsePermissionDecision(ujson.Obj("decision" -> "allow_always"), allowAlwaysPermitted = true),
      Decision.AllowAlways,
    )
    assertEquals(
      ServerProtocol.parsePermissionDecision(ujson.Obj("decision" -> "allow_always"), allowAlwaysPermitted = false),
      Decision.AllowSession,
    )
    assertEquals(
      ServerProtocol.parsePermissionDecision(
        ujson.Obj("decision" -> "revise", "instructions" -> "use read only"),
        true
      ),
      Decision.Revise("use read only"),
    )
    assertEquals(ServerProtocol.parsePermissionDecision(ujson.Obj("decision" -> "bogus"), true), Decision.Deny)
    // Skill approval never permits session-wide grants.
    for raw <- List("allow_session", "allow_always", "bogus") do
      assertEquals(ServerProtocol.parseSkillDecision(ujson.Obj("decision" -> raw)), Decision.Deny)
    val revise = ujson.Obj("decision" -> "revise", "instructions" -> "  fix typo  ")
    assertEquals(ServerProtocol.parseSkillDecision(revise), Decision.Revise("fix typo"))
    assertEquals(ServerProtocol.parseSkillDecision(ujson.Obj("decision" -> "revise")), Decision.Deny)
    assertEquals(ServerProtocol.parseSkillDecision(ujson.Obj("decision" -> "timed_out")), Decision.TimedOut)
    assertEquals(ServerProtocol.parseSkillDecision(ujson.Obj("decision" -> "allow_once")), Decision.AllowOnce)

  test("a new session reports a checkpoint it could not remove after clearing the timeline"):
    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      val file = SessionStore.autoSavePath(globalDir.getParent.nn, project)
      Files.createDirectories(file.resolve("keep"))
      harness.send(ujson.Obj("type" -> "new_session"))
      harness.collectUntil(_("type").str == "session_cleared", 15)
      harness.collectUntil(e => e("type").str == "warn" && e("message").str.contains("checkpoint"), 15)
    finally harness.close()

  test("startup choices persist across IDE launches and never replay a saved turn"):
    val (project, globalDir) = setupEchoProject()
    val file = SessionStore.autoSavePath(globalDir.getParent.nn, project)
    val saved = SessionSnapshot(
      List(Msg.User("run: 1 + 1"), Msg.Assistant("Previous reply", Nil, None)),
      List("saved note"),
      List("run: 1 + 1"),
      TaskNotes("saved goal", List("keep it small"), List("read"), List("verify")),
      List(Todo("verify", TodoStatus.InProgress)),
      "echo/echo",
      title = Some("Previous work"),
    )
    SessionStore.checkpoint(file, saved)

    def launch(expected: String)(run: ServerHarness => Unit): Unit =
      val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
      try
        val ready = harness.collectUntil(_("type").str == "ready", 15).last
        assertEquals(ready("state")("settings")("startup").str, expected)
        val spec = ready("settingSpecs").arr.find(_("key").str == "startup").get
        assertEquals(spec("choices").arr.map(_.str).toList, List("resume", "fresh", "ask"))
        run(harness)
      finally harness.close()

    def choose(h: ServerHarness, answer: String, remember: Boolean = false): Unit =
      val question = h.collectUntil(_("type").str == "ask_request", 10).last
      assertEquals(question("options").arr.map(_.str).toList, List("Resume last session", "Start fresh"))
      assertEquals(question("startupRememberLabel").str, "Don't ask again for this project")
      val reply = ujson.Obj("type" -> "ask_response", "id" -> question("id"), "answer" -> answer)
      if remember then reply("remember") = true
      h.send(reply)

    def set(h: ServerHarness, value: String, scope: String): Unit =
      h.send(ujson.Obj("type" -> "command", "line" -> s"/config startup $value $scope"))
      val events = h.collectUntil(e => e("type").str == "state" && e("settings")("startup").str == value, 10)
      assert(!events.exists(e => Set("ask_request", "history_restored", "session_cleared").contains(e("type").str)))

    def checkRestored(h: ServerHarness): Unit =
      val events = h.collectUntil(e => e("type").str == "state" && e("task")("goal").str == "saved goal", 10)
      assertEquals(events.count(_("type").str == "history_restored"), 1)
      val history = events.find(_("type").str == "history_restored").get
      assertEquals(history("messages").arr.map(_("text").str).toList, List("run: 1 + 1", "Previous reply"))
      assert(events.exists(e => e("type").str == "title" && e("title").str == "Previous work"))
      assertEquals(events.last("title").str, "Previous work")
      assertEquals(events.last("task"), Wire.writeJs(ServerProtocol.taskInfo(saved.task)))
      assertEquals(events.last("todos"), Wire.writeJs(ServerProtocol.todoItems(saved.todos)))
      assert(!events.exists(e => Set("ask_request", "turn_start", "tool_start").contains(e("type").str)))
      assert(events.last("sessionGrants").arr.isEmpty)

    val globalBefore = Files.readString(globalDir.resolve("config.json"))
    launch("ask"): h =>
      choose(h, "invalid custom answer", remember = true)
      h.send(ujson.Obj("type" -> "get_state"))
      val events = h.collectUntil(_("type").str == "state", 10)
      assertEquals(events.last("settings")("startup").str, "ask")
      assert(!events.exists(_("type").str == "history_restored"))
    launch("ask"): h =>
      choose(h, "Start fresh")
      h.send(ujson.Obj("type" -> "command", "line" -> "/config startup fresh session"))
      assert(h.collectUntil(_("type").str == "error", 10).last("message").str.contains("global"))
    launch("ask"): h =>
      choose(h, "Start fresh", remember = true)
      h.collectUntil(e => e("type").str == "state" && e("settings")("startup").str == "fresh", 10)
    launch("fresh"): h =>
      set(h, "resume", "project")
    assertEquals(SessionStore.read(file), saved)
    launch("resume"): h =>
      checkRestored(h)
      set(h, "fresh", "project")
    assertEquals(SessionStore.read(file).title, saved.title)
    launch("fresh"): h =>
      h.send(ujson.Obj("type" -> "get_state"))
      val events = h.collectUntil(_("type").str == "state", 10)
      assert(!events.exists(e => Set("ask_request", "history_restored").contains(e("type").str)))
      assertEquals(events.last("task")("goal").str, "")
      h.send(ujson.Obj("type" -> "resume_session"))
      checkRestored(h)
      set(h, "ask", "project")
    launch("ask"): h =>
      choose(h, "Resume last session", remember = true)
      checkRestored(h)
      h.collectUntil(e => e("type").str == "state" && e("settings")("startup").str == "resume", 10)
    launch("resume"): h =>
      checkRestored(h)
      set(h, "ask", "project")
    launch("ask"): h =>
      choose(h, "Start fresh", remember = true)
      val events = h.collectUntil(e => e("type").str == "state" && e("settings")("startup").str == "fresh", 10)
      assert(!events.exists(_("type").str == "history_restored"))
    launch("fresh"): h =>
      h.send(ujson.Obj("type" -> "get_state"))
      val events = h.collectUntil(_("type").str == "state", 10)
      assert(!events.exists(e => Set("ask_request", "history_restored").contains(e("type").str)))
    assertEquals(SessionStore.read(file).title, saved.title)
    assertEquals(Files.readString(globalDir.resolve("config.json")), globalBefore)

  test("end-to-end IDE session runs REPL turns, permissions, askUser, classified print, mode switch, and resume"):
    val (project, globalDir) = setupEchoProject()
    val outside = TestEnv.outsideDir("secret-outside")
    Files.createDirectories(project.resolve("secrets"))
    Files.writeString(project.resolve("secrets/token.txt"), "sk-live-12345")

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last
      assertEquals(ready("protocolVersion").num.toInt, ServerProtocol.ProtocolVersion)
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
      assertEquals(turn1.last("toolCalls").num.toInt, 1)
      assertEquals(turn1.last("usage")("input").num.toInt, 2)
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
      assert(
        !toolEnd("output").str.contains("Classified(***)"),
        s"Already-emitted classified tool_print should not be duplicated in tool_end: ${toolEnd("output").str}",
      )
      assert(
        toolEnd("output").str.contains("40"),
        s"REPL return echo should remain in tool_end: ${toolEnd("output").str}"
      )

      // 2. Direct /run reuses REPL state from turn 1 (`answer`).
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> "answer + 2"))
      val runEvents = harness.collectUntil(_("type").str == "turn_end")
      assertEquals(runEvents.last("toolCalls").num.toInt, 1)
      assertEquals(runEvents.last("usage")("input").num.toInt, 0)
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
      harness.send(ujson.Obj("type" -> "command", "line" -> "/title Saved work"))
      harness.collectUntil(e => e("type").str == "title" && e("title").str == "Saved work")
      val saveFile = project.resolve("saved-session.json").toString
      harness.send(ujson.Obj("type" -> "save_session", "path" -> saveFile))
      harness.collectUntil(e => e("type").str == "success" && e("message").str.contains("Saved conversation"))

      harness.send(ujson.Obj("type" -> "new_session"))
      val cleared = harness.collectUntil(_("type").str == "session_cleared")
      assert(cleared.exists(e => e("type").str == "title" && e("title").str != "Saved work"))

      harness.send(ujson.Obj("type" -> "resume_session", "path" -> saveFile))
      val resumed = harness.collectUntil(_("type").str == "history_restored").last
      assert(resumed("messages").arr.nonEmpty, "Expected restored messages")
      val state = harness.collectUntil(_("type").str == "state").last
      assertEquals(state("title").str, "Saved work")
      assertEquals(state("mode").str, "read-only")
      assert(state("sessionGrants").arr.isEmpty)
    finally harness.close()

  test("untrusted project grants trigger trust_request and fail closed when declined"):
    val (project, globalDir) = setupEchoProject("""  "commands": ["echo *"]""")
    val file = SessionStore.autoSavePath(globalDir.getParent.nn, project)
    SessionStore.checkpoint(file, SessionSnapshot(List(Msg.User("saved")), Nil, Nil, TaskNotes(), Nil, "echo/echo"))
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val trustReq = harness.collectUntil(_("type").str == "trust_request").last
      assertEquals(trustReq("changed").bool, false)
      assert(trustReq("diff").arr.nonEmpty)

      // Decline trust -> runs without untrusted command pre-approval.
      harness.send(ujson.Obj("type" -> "trust_response", "id" -> trustReq("id").str, "choice" -> "without"))
      val ready = harness.collectUntil(_("type").str == "ready").last
      assert(!ready("state")("policySummary").str.contains("echo *"))
      val question = harness.collectUntil(_("type").str == "ask_request").last
      harness.send(ujson.Obj(
        "type" -> "ask_response",
        "id" -> question("id"),
        "answer" -> "Resume last session",
        "remember" -> true,
      ))
      val resumed = harness.collectUntil(e => e("type").str == "warn" && e("message").str.contains("project trust"), 10)
      assert(resumed.exists(_("type").str == "history_restored"))
      assertEquals(ujson.read(Files.readString(project.resolve(".atc/config.json")).nn)("startup").str, "resume")
    finally harness.close()

    // Second run: explicitly trust -> grants load and subsequent run no longer prompts.
    val harness2 = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val trustReq2 = harness2.collectUntil(_("type").str == "trust_request").last
      assertEquals(trustReq2("changed").bool, false)
      harness2.send(ujson.Obj("type" -> "trust_response", "id" -> trustReq2("id").str, "choice" -> "trust"))
      val ready2 = harness2.collectUntil(_("type").str == "ready").last
      assert(ready2("state")("policySummary").str.contains("echo *"))
      assertEquals(ready2("state")("settings")("startup").str, "resume")
    finally harness2.close()

  test("first-run setup_required transitions seamlessly into a ready session with provider and project init"):
    val home = TestEnv.tempDir("atc-server-firstrun-home").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    val project = TestEnv.tempDir("atc-server-firstrun-proj").toRealPath().nn

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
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

  test("a failed startup listing marks cached models unavailable until the next successful refresh"):
    val attempts = java.util.concurrent.atomic.AtomicInteger()
    LocalServer.withServer { _ =>
      if attempts.incrementAndGet() == 1 then
        (401, "application/json", """{"error":{"message":"private provider response"}}""")
      else (200, "application/json", """{"object":"list","data":[{"id":"cached","object":"model"}]}""")
    } { (url, _) =>
      val (project, globalDir) = setupEchoProject()
      val config = globalDir.resolve("config.json").nn
      val json = ujson.read(Files.readString(config).nn)
      json("providers")("remote") = ujson.Obj("api" -> "openai", "url" -> url)
      Files.writeString(config, ujson.write(json))
      val endpoint = ModelSpec("remote", "", "openai", "", Some(url), None, ModelConfig())
      atc.config.ModelListStore.in(globalDir).save(endpoint, List(endpoint.listed("cached", ModelConfig())))
      val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
      try
        def provider(state: ujson.Value) = state("providers").arr.find(_("name").str == "remote").get
        def model(state: ujson.Value) = state("models").arr.find(_("ref").str == "remote/cached").get
        val ready = harness.collectUntil(_("type").str == "ready").last("state")
        val failed =
          if provider(ready).obj.contains("unavailableReason") then ready
          else
            harness.collectUntil(
              e => e("type").str == "state" && provider(e).obj.contains("unavailableReason"),
              15
            ).last
        assertEquals(provider(failed)("unavailableReason").str, "model list failed")
        assertEquals(model(failed)("unavailableReason").str, "model list failed")
        assert(!ujson.write(failed).contains("private provider response"))
        harness.send(ujson.Obj("type" -> "command", "line" -> "/providers refresh remote"))
        val recovered = harness.collectUntil(
          e =>
            e("type").str == "state" && e.obj.get("modelRefresh").exists(r => !r("running").bool),
          15
        ).last
        assert(!provider(recovered).obj.contains("unavailableReason"))
        assert(!model(recovered).obj.contains("unavailableReason"))
        assertEquals(attempts.get(), 2)
      finally harness.close()
    }

  test("provider refresh updates live and classified model metadata without changing the shortlist or config"):
    val version = java.util.concurrent.atomic.AtomicInteger()
    LocalServer.withServer { _ =>
      val n = version.incrementAndGet()
      val id = if n == 3 then "replacement" else "remote"
      val body =
        s"""{"object":"list","data":[
           |{"id":"$id","object":"model","name":"Version $n","context_length":${n * 32000}},
           |{"id":"other","object":"model"}]}""".stripMargin
      (200, "application/json", body)
    } { (url, requests) =>
      val (project, globalDir) = setupEchoProject()
      val config = globalDir.resolve("config.json").nn
      val before =
        s"""{"providers":{"local":{"api":"openai","url":"$url","models":{"mine":{"name":"remote"}}}},
           |"model":"local/mine","predictInput":false}""".stripMargin
      Files.writeString(config, before)
      val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
      try
        harness.collectUntil(_("type").str == "ready")
        assertEquals(requests().size, 0)
        for (command, n) <- List("/providers refresh" -> 1, "/providers refresh local" -> 2) do
          harness.send(ujson.Obj("type" -> "command", "line" -> command))
          def status(event: ujson.Obj, running: Boolean): Boolean =
            event("type").str == "state" && event.obj.get("modelRefresh").exists(_("running").bool == running)
          harness.collectUntil(status(_, true), 15)
          val state = harness.collectUntil(status(_, false), 15).last
          assert(!state("modelRefresh")("warning").bool)
          assert(state("providers").arr.head("canRefresh").bool)
          assertEquals(state("model")("ref").str, "local/mine")
          assertEquals(state("model")("displayName").str, s"Version $n")
          for field <- List("models", "classifiedModels") do
            val rows = state(field).arr.toList
            assertEquals(rows.map(_("ref").str), List("local/mine"))
            assertEquals(rows.head("contextWindow").str, s"${n * 32}k")
        harness.send(ujson.Obj("type" -> "command", "line" -> "/providers refresh local"))
        val missing = harness.collectUntil(
          e =>
            e("type").str == "state" && e("model").obj.contains("unavailableReason"),
          15
        ).last
        val provider = missing("providers").arr.head
        assert(!provider.obj.contains("unavailableReason"))
        assertEquals(provider("models").arr.head("unavailableReason").str, "not listed by provider")
        assertEquals(missing("model")("ref").str, "local/mine")
        assertEquals(missing("models").arr.head("unavailableReason").str, "not listed by provider")
        assertEquals(requests().map(_.path), List.fill(3)("/models"))
        assertEquals(Files.readString(config).nn, before)
      finally harness.close()
    }

  test("project model selection uses the enclosing config for both settings and model changes"):
    val (project, globalDir) = setupEchoProject(""" "effort": "default" """)
    val nested = Files.createDirectory(project.resolve("nested")).nn
    val file = project.resolve(".atc/config.json").nn
    val harness = ServerHarness(Cli.Args(cwd = nested, server = true), globalDir)
    try
      val state = harness.collectUntil(_("type").str == "ready").last("state")
      assert(!state("projectConfigExists").bool)
      assert(state("projectScopeAvailable").bool)
      assert(state("parentProjectConfig").str.endsWith("config.json"))
      harness.send(ujson.Obj("type" -> "command", "line" -> "/config apiReference full project"))
      harness.collectUntil(e => e("type").str == "state" && e("settings")("apiReference").str == "full")
      harness.send(ujson.Obj("type" -> "set_model", "model" -> "echo/echo", "scope" -> "project"))
      val events = harness.collectUntil(e => Set("success", "error").contains(e("type").str))
      assertEquals(events.last("type").str, "success")
      val config = ujson.read(Files.readString(file).nn)
      assertEquals(config("apiReference").str, "full")
      assertEquals(config("model").str, "echo")
      assert(!config.obj.contains("effort"))
      assert(!Files.exists(nested.resolve(".atc/config.json")))
    finally harness.close()

  test("a keys-only parent does not advertise a nonexistent project settings file"):
    val (_, globalDir) = setupEchoProject()
    val project = TestEnv.tempDir("atc-keys-only")
    Files.createDirectory(project.resolve(".atc"))
    Files.createFile(project.resolve(".atc/keys.properties"))
    val nested = Files.createDirectory(project.resolve("nested")).nn
    val harness = ServerHarness(Cli.Args(cwd = nested, server = true), globalDir)
    try
      val state = harness.collectUntil(_("type").str == "ready").last("state")
      assert(!state("projectScopeAvailable").bool)
      assert(!state.obj.contains("parentProjectConfig"))
    finally harness.close()

  test("project model fallback leaves last-model unchanged across restarts, including in the home directory"):
    val (_, globalDir) = setupEchoProject()
    val global = globalDir.resolve("config.json").nn
    val last = globalDir.resolve("last-model").nn
    val original = """{"providers":{"echo":{"api":"echo","models":{"alpha":{},"beta":{}}}},"predictInput":false}"""
    Files.writeString(global, original)
    for cwd <- List(TestEnv.tempDir("atc-no-project"), globalDir.getParent.nn) do
      Files.writeString(last, "echo/alpha\n")
      val args = Cli.Args(cwd = cwd, server = true)
      val harness = ServerHarness(args, globalDir)
      try
        val ready = harness.collectUntil(_("type").str == "ready").last("state")
        assertEquals(ready("model")("ref").str, "echo/alpha")
        harness.send(ujson.Obj("type" -> "set_model", "model" -> "echo/beta", "scope" -> "project"))
        val events = harness.collectUntil(e => e("type").str == "state" && e("model")("ref").str == "echo/beta")
        assert(events.exists(e => e("type").str == "warn" && e("message").str.contains("No project")))
        assert(events.exists(e => e("type").str == "success" && e("message").str.contains("this session only")))
        assertEquals(Files.readString(last).nn.trim, "echo/alpha")
        assertEquals(Files.readString(global), original)
        assert(!ready("projectScopeAvailable").bool)
      finally harness.close()

      val restarted = ServerHarness(args, globalDir)
      try
        val ready = restarted.collectUntil(_("type").str == "ready").last("state")
        assertEquals(ready("model")("ref").str, "echo/alpha")
        // An unscoped /model still remembers the selection as the next default.
        restarted.send(ujson.Obj("type" -> "command", "line" -> "/model echo/beta"))
        restarted.collectUntil(e => e("type").str == "state" && e("model")("ref").str == "echo/beta")
        assertEquals(Files.readString(last).nn.trim, "echo/beta")
      finally restarted.close()

  test("first direct Scala run publishes its checkpoint in the first idle state after turn_end"):
    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last("state")
      assert(!ready("hasAutoSave").bool)
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> "val x = 42", "requestId" -> "first-run"))
      val events = harness.collectUntil(e => e("type").str == "request_done" && e("requestId").str == "first-run")
      val turnStart = events.indexWhere(_("type").str == "turn_start")
      val turnEnd = events.indexWhere(_("type").str == "turn_end")
      val idle = events.indexWhere(e => e("type").str == "state" && !e("busy").bool, turnStart)
      assert(turnStart >= 0 && turnEnd > turnStart && idle > turnEnd)
      assert(events(idle)("hasAutoSave").bool)
      val file = SessionStore.autoSavePath(globalDir.getParent.nn, project)
      assert(SessionStore.read(file).pendingNotes.nonEmpty)
    finally harness.close()

  test("in-session provider, model, key, and scoped effort configuration never leaks API keys"):
    val (project, globalDir) = setupEchoProject()
    val globalConfig = globalDir.resolve("config.json").nn
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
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

      // 4. Attempting to disable or remove the active provider fails safely; switching back allows both.
      for request <- List(
          ujson.Obj("type" -> "toggle_provider", "name" -> "ollama", "enabled" -> false),
          ujson.Obj("type" -> "remove_provider", "name" -> "ollama"),
        )
      do
        harness.send(request)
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

      // 6. The state names the config file a removal changes; removing keeps the saved key.
      val listed = disabledState("providers").arr.find(_("name").str == "ollama").get
      assertEquals(listed("configFiles").arr.map(_.str).toList, List(PlatformPath.display(globalConfig)))
      harness.send(ujson.Obj("type" -> "remove_provider", "name" -> "ollama"))
      harness.collectUntil(e => e("type").str == "state" && !e("providers").arr.exists(_("name").str == "ollama"))
      assertEquals(ujson.read(Files.readString(globalConfig).nn)("providers").obj.keySet.toSet, Set("echo"))
      assert(Files.readString(globalDir.resolve("keys.properties")).nn.contains(secretValue))
      harness.send(ujson.Obj("type" -> "remove_provider", "name" -> "ollama"))
      assertEquals(harness.collectUntil(_("type").str == "error").last("message").str, "Unknown provider 'ollama'.")
    finally harness.close()

  test("mismatched response types are rejected, cancel emits prompt_cancelled, and EOF exits cleanly"):
    val (project, globalDir) = setupEchoProject()
    val outside = TestEnv.outsideDir("cancel-outside")
    val outsideFile = outside.resolve("o.txt").toString.replace("\\", "\\\\")

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")

      harness.send(
        ujson.Obj(
          "type" -> "run_scala",
          "code" -> s"""requestFiles("$outsideFile", Access.Read, "need file") { read("$outsideFile") }""",
        )
      )
      val permReq = harness.collectUntil(_("type").str == "permission_request").last
      val reqId = permReq("id").str
      // Request IDs include a per-process random hex prefix (`req-<8hex>-<n>`).
      assert(reqId.matches("req-[0-9a-f]{8}-\\d+"), s"Unexpected request id format: $reqId")

      // A mismatched response type must be ignored and warn rather than completing the permission future.
      harness.send(ujson.Obj("type" -> "skill_response", "id" -> reqId, "decision" -> "allow_once"))
      val warnEvt = harness.collectUntil(_("type").str == "warn").last
      assert(warnEvt("message").str.contains("mismatched response"), warnEvt("message").str)

      // Canceling aborts the pending prompt, emits prompt_cancelled, and ends the turn interrupted.
      harness.send(ujson.Obj("type" -> "cancel"))
      val afterCancel = harness.collectUntil(_("type").str == "turn_end")
      val cancelledEvt = afterCancel.find(_("type").str == "prompt_cancelled")
      assert(cancelledEvt.isDefined, s"Expected prompt_cancelled in $afterCancel")
      assert(cancelledEvt.get("ids").arr.map(_.str).contains(reqId))
      assertEquals(afterCancel.last("outcome").str, "interrupted")

      // EOF while blocked on a new prompt exits cleanly with exit code 0 without hanging.
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> """ask("Still there?")"""))
      harness.collectUntil(_("type").str == "ask_request")
      harness.closeEofOnly()
    catch
      case NonFatal(e) =>
        harness.close(expectExitCode = None)
        throw e

  test(
    "save_session errors stay recoverable, grant revocation uses identity, and check_path_policy reports classified files"
  ):
    val (project, globalDir) = setupEchoProject()
    val outsideA = TestEnv.outsideDir("grant-a")
    val outsideB = TestEnv.outsideDir("grant-b")
    Files.createDirectories(project.resolve("secrets"))
    Files.writeString(project.resolve("secrets/token.txt"), "top-secret")
    Files.writeString(project.resolve("readme.txt"), "public")

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")

      // 1. Saving to an existing directory causes an I/O error that must emit `error` without crashing the loop.
      harness.send(ujson.Obj("type" -> "save_session", "path" -> project.toString))
      val saveErr = harness.collectUntil(_("type").str == "error").last
      assert(saveErr("message").str.contains("Could not save session") || saveErr("message").str.contains("exists"))

      // Server remains responsive after the error.
      harness.send(ujson.Obj("type" -> "get_state"))
      harness.collectUntil(_("type").str == "state")

      // 2. Grant two separate session file permissions, then revoke the first by stable identity.
      val pathA = outsideA.resolve("o.txt").toString.replace("\\", "\\\\")
      val pathB = outsideB.resolve("o.txt").toString.replace("\\", "\\\\")
      for p <- List(pathA, pathB) do
        harness.send(ujson.Obj(
          "type" -> "run_scala",
          "code" -> s"""requestFiles("$p", Access.Read, "grant") { read("$p") }"""
        ))
        val req = harness.collectUntil(_("type").str == "permission_request").last
        harness.send(ujson.Obj("type" -> "permission_response", "id" -> req("id").str, "decision" -> "allow_session"))
        harness.collectUntil(_("type").str == "turn_end")

      harness.send(ujson.Obj("type" -> "get_state"))
      val stateWithTwo = harness.collectUntil(_("type").str == "state").last
      val grants = stateWithTwo("sessionGrants").arr.toList
      assertEquals(grants.size, 2)
      val secondGrant = grants(1)

      harness.send(
        ujson.Obj(
          "type" -> "revoke_grant",
          "kind" -> secondGrant("kind").str,
          "target" -> secondGrant("target").str,
          "access" -> secondGrant("access").str,
        )
      )
      val stateAfterRevoke =
        harness.collectUntil(e => e("type").str == "state" && e("sessionGrants").arr.size == 1).last
      assertEquals(stateAfterRevoke("sessionGrants").arr.head("target").str, grants.head("target").str)

      // 3. check_path_policy reports classified, workspace, and external files accurately.
      harness.send(
        ujson.Obj(
          "type" -> "check_path_policy",
          "requestId" -> "p1",
          "path" -> project.resolve("secrets/token.txt").toString
        )
      )
      val p1 = harness.collectUntil(e => e("type").str == "path_policy" && e("requestId").str == "p1").last
      assertEquals(p1("classified").bool, true)
      assertEquals(p1("withinWorkspace").bool, true)

      // Whitespace is part of a POSIX filename. Trimming this name would check the public file.
      if !atc.platform.Platform.isWindows then
        val link = project.resolve("readme.txt ").nn
        Files.createSymbolicLink(link, project.resolve("secrets/token.txt"))
        harness.send(ujson.Obj("type" -> "check_path_policy", "requestId" -> "link", "path" -> link.toString))
        val result = harness.collectUntil(e => e("type").str == "path_policy" && e("requestId").str == "link").last
        assert(result("classified").bool)

      harness.send(
        ujson.Obj("type" -> "check_path_policy", "requestId" -> "p2", "path" -> outsideA.resolve("o.txt").toString)
      )
      val p2 = harness.collectUntil(e => e("type").str == "path_policy" && e("requestId").str == "p2").last
      assertEquals(p2("withinWorkspace").bool, false)
    finally harness.close()

  test(
    "literal key rotation migrates to env ref, session-scoped model switch skips last-model, and probe isolates origins"
  ):
    val (project, globalDir) = setupEchoProject()
    Files.writeString(
      globalDir.resolve("config.json"),
      """{
        |  "providers": {
        |    "echo": { "api": "echo", "models": { "echo": {}, "alt": {} } },
        |    "legacy": { "api": "openai", "url": "http://127.0.0.1:9/v1", "key": "sk-old-literal" }
        |  },
        |  "model": "echo/echo",
        |  "predictInput": false
        |}
        |""".stripMargin,
    )

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")

      // 1. Session-scoped model switch does NOT write ~/.atc/last-model.
      val lastModelPath = globalDir.resolve("last-model")
      Files.deleteIfExists(lastModelPath)
      harness.send(ujson.Obj("type" -> "set_model", "model" -> "echo/alt", "scope" -> "session"))
      harness.collectUntil(e => e("type").str == "state" && e("model")("ref").str == "echo/alt")
      assert(!Files.exists(lastModelPath), "Session-scoped switch must not write global last-model")

      // 2. Rotating an existing provider with a literal key migrates config.json to `${...}` + keys.properties.
      val rotatedSecret = "sk-rotated-fresh-secret"
      harness.send(
        ujson.Obj(
          "type" -> "save_provider",
          "name" -> "legacy",
          "apiKey" -> rotatedSecret,
        )
      )
      harness.collectUntil(e => e("type").str == "provider_saved" && e("provider").str == "legacy")
      val updatedCfg = Files.readString(globalDir.resolve("config.json")).nn
      assert(!updatedCfg.contains("sk-old-literal"), s"Old literal key must be migrated away: $updatedCfg")
      assert(updatedCfg.contains("${LEGACY_API_KEY}"), s"Expected env ref in config.json: $updatedCfg")
      assert(Files.readString(globalDir.resolve("keys.properties")).nn.contains(rotatedSecret))

      // Neither probing nor saving a different port may reuse the existing key.
      harness.send(
        ujson.Obj(
          "type" -> "probe_provider",
          "requestId" -> "pr-origin",
          "name" -> "legacy",
          "url" -> "http://127.0.0.1:10/v1",
          "isNew" -> false,
        )
      )
      val probeRes =
        harness.collectUntil(e => e("type").str == "provider_models" && e("requestId").str == "pr-origin").last
      assertEquals(probeRes("ok").bool, false)
      assert(probeRes("error").str.contains("new server"))
      def saveUrl(url: String): String =
        harness.send(ujson.Obj("type" -> "save_provider", "name" -> "legacy", "url" -> url))
        harness.collectUntil(e => Set("error", "provider_saved").contains(e("type").str)).last("type").str
      assertEquals(saveUrl("http://127.0.0.1:10/v1"), "error")
      assertEquals(Files.readString(globalDir.resolve("config.json")).nn, updatedCfg)
      assertEquals(saveUrl("http://127.0.0.1:9/v2"), "provider_saved")
      harness.send(ujson.Obj(
        "type" -> "save_provider",
        "name" -> "legacy",
        "url" -> "http://127.0.0.1:10/v1",
        "apiKey" -> "new-server-key",
      ))
      val changed = harness.collectUntil(e => Set("error", "provider_saved").contains(e("type").str)).last
      assertEquals(changed("type").str, "provider_saved")
      val keys = atc.config.KeyBindings.load(List(globalDir.resolve("keys.properties").nn))
      assertEquals(keys.get("LEGACY_API_KEY"), Some(rotatedSecret))
      assertEquals(keys.get("LEGACY_API_KEY_2"), Some("new-server-key"))
    finally harness.close()

  test("provider probes and saves keep stored headers and ChatGPT sign-in on the original server"):
    val (project, globalDir) = setupEchoProject()
    val config = globalDir.resolve("config.json").nn
    val json = ujson.read(Files.readString(config).nn)
    json("providers")("gateway") = ujson.Obj(
      "api" -> "openai",
      "url" -> "http://127.0.0.1:9/v1",
      "headers" -> ujson.Obj("X-Token" -> "private-value"),
      "models" -> ujson.Obj("m" -> ujson.Obj()),
    )
    val before = ujson.write(json)
    Files.writeString(config, before)
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      for name <- List("gateway", "chatgpt") do
        val fields = ujson.Obj("name" -> name, "url" -> "http://127.0.0.1:10/v1", "apiKey" -> "replacement")
        if name == "chatgpt" then fields("preset") = name
        fields("type") = "probe_provider"
        fields("requestId") = name
        harness.send(fields)
        val result = harness.collectUntil(_("type").str == "provider_models").last
        assert(!result("ok").bool && result("error").str.contains("different server"))
        fields("type") = "save_provider"
        harness.send(fields)
        val saved = harness.collectUntil(e => Set("error", "provider_saved").contains(e("type").str)).last
        assertEquals(saved("type").str, "error")
        assert(!ujson.write(saved).contains("private-value"))
      assertEquals(Files.readString(config).nn, before)
      assert(!Files.exists(globalDir.resolve("keys.properties")))
    finally harness.close()

  test("declining project trust during setup is remembered without re-prompting"):
    val home = TestEnv.tempDir("atc-server-trust-setup-home").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    val project = TestEnv.tempDir("atc-server-trust-setup-proj").toRealPath().nn
    Files.createDirectories(project.resolve(".atc"))
    Files.writeString(
      project.resolve(".atc/config.json"),
      """{ "files": [{ "path": ".", "access": "write" }], "commands": ["echo *"] }""",
    )

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val trustReq = harness.collectUntil(_("type").str == "trust_request").last
      harness.send(ujson.Obj("type" -> "trust_response", "id" -> trustReq("id").str, "choice" -> "without"))
      harness.collectUntil(_("type").str == "setup_required")

      // Writing starter config reloads configuration; must NOT emit a second trust_request.
      harness.send(ujson.Obj("type" -> "write_starter_config"))
      val events = harness.collectUntil(_("type").str == "setup_required")
      assert(!events.exists(_("type").str == "trust_request"), s"Unexpected repeated trust_request in $events")
    finally harness.close()

  test("IDE /skills command, toggle_skill, and delete_skill manage user and project skills"):
    val globalDir = TestEnv.tempDir("atc-server-skills-global").toRealPath().nn
    val project = TestEnv.tempDir("atc-server-skills-proj").toRealPath().nn
    Files.writeString(
      globalDir.resolve("config.json"),
      """{
        |  "providers": { "echo": { "api": "echo", "models": { "echo": {} } } },
        |  "model": "echo/echo",
        |  "predictInput": false
        |}
        |""".stripMargin,
    )
    val projSkills = Files.createDirectories(project.resolve(".atc/skills")).nn
    val bumpDir = Files.createDirectories(projSkills.resolve("bump")).nn
    Files.writeString(
      bumpDir.resolve("SKILL.md"),
      "---\nname: bump\ndescription: Bump version\n---\n\nBump it.\n",
    )
    Files.writeString(
      projSkills.resolve("temp.md"),
      "---\ndescription: Temporary skill\ndisable-model-invocation: true\n---\n\nDo temp task.\n",
    )

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last
      val initialSkills = ready("state")("skills").arr.toList
      assertEquals(initialSkills.map(_("name").str), List("bump", "temp"))
      assertEquals(initialSkills.map(_("enabled").bool), List(true, true))
      assertEquals(initialSkills.find(_("name").str == "temp").get("disableModelInvocation").bool, true)

      // 1. `/skills` opens the native skills panel; `/skills list` emits an output block.
      harness.send(ujson.Obj("type" -> "command", "line" -> "/skills"))
      val openEv = harness.collectUntil(_("type").str == "open_panel").last
      assertEquals(openEv("panel").str, "skills")

      harness.send(ujson.Obj("type" -> "command", "line" -> "/skills list"))
      val listEv = harness.collectUntil(_("type").str == "output_block").last
      assertEquals(listEv("title").str, "Skills")
      assert(listEv("content").str.contains("/bump"), listEv("content").str)
      assert(listEv("content").str.contains("manual only"), listEv("content").str)

      // 2. Disabling `bump` via `toggle_skill` removes it from `commands` and blocks `/bump`.
      harness.send(ujson.Obj("type" -> "toggle_skill", "name" -> "bump", "source" -> "project", "enabled" -> false))
      val afterDisable = harness.collectUntil(e =>
        e("type").str == "state" &&
          e("skills").arr.exists(s => s("name").str == "bump" && !s("enabled").bool)
      ).last
      assert(!afterDisable("commands").arr.exists(_("name").str == "/bump"))

      harness.send(ujson.Obj("type" -> "command", "line" -> "/bump"))
      val disabledErr = harness.collectUntil(_("type").str == "error").last
      assert(disabledErr("message").str.contains("disabled"), disabledErr("message").str)

      // 3. Re-enabling via `/skills enable bump` restores it to `commands`.
      harness.send(ujson.Obj("type" -> "command", "line" -> "/skills enable bump"))
      val afterEnable = harness.collectUntil(e =>
        e("type").str == "state" &&
          e("skills").arr.exists(s => s("name").str == "bump" && s("enabled").bool)
      ).last
      assert(afterEnable("commands").arr.exists(_("name").str == "/bump"))

      // 4. A cancelled deletion keeps the file. Only an explicit "Delete" removes it.
      def answerDelete(answer: String): Unit =
        harness.send(ujson.Obj("type" -> "command", "line" -> "/skills delete temp"))
        val askEv = harness.collectUntil(_("type").str == "ask_request").last
        assert(askEv("question").str.contains("/temp"), askEv("question").str)
        harness.send(ujson.Obj("type" -> "ask_response", "id" -> askEv("id").str, "answer" -> answer))
      answerDelete("Cancel")
      harness.collectUntil(e => e("type").str == "info" && e("message").str == "Cancelled.")
      assert(Files.exists(projSkills.resolve("temp.md")))
      answerDelete("Delete")
      val afterAskDelete = harness.collectUntil(e =>
        e("type").str == "state" && !e("skills").arr.exists(_("name").str == "temp")
      ).last
      assert(!Files.exists(projSkills.resolve("temp.md")))
      assertEquals(afterAskDelete("skills").arr.map(_("name").str).toList, List("bump"))

      // 5. `delete_skill` (used after inline panel confirmation) deletes `bump` directory directly.
      harness.send(ujson.Obj("type" -> "delete_skill", "name" -> "bump", "source" -> "project"))
      val afterDirectDelete = harness.collectUntil(e =>
        e("type").str == "state" && e("skills").arr.isEmpty
      ).last
      assert(!Files.exists(bumpDir))
      assertEquals(afterDirectDelete("skills").arr.size, 0)
    finally harness.close()

  test(
    "IDE protocol accepts user image attachments, rejects invalid image data, and emits tool_end images from viewImage"
  ):
    val pngBytes = TestImages.pngBytes(10, 12)
    val pngB64 = java.util.Base64.getEncoder.nn.encodeToString(pngBytes).nn

    val globalDir = TestEnv.tempDir("atc-server-img-global")
    val project = TestEnv.tempDir("atc-server-img-proj")
    Files.write(project.resolve("sample.png"), pngBytes)
    Files.writeString(
      globalDir.resolve("config.json"),
      """{
        |  "providers": { "echo": { "api": "echo", "models": { "echo": {} } } },
        |  "model": "echo/echo",
        |  "files": [{ "path": ".", "access": "write" }]
        |}
        |""".stripMargin,
    )
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")

      // 1. Prompt with an image attachment emits turn_start.images and echoes the image placeholder.
      harness.send(ujson.Obj(
        "type" -> "prompt",
        "text" -> "check layout",
        "images" -> ujson.Arr(ujson.Obj("mediaType" -> "image/png", "data" -> pngB64, "label" -> "mock.png")),
      ))
      val events1 = harness.collectUntil(_("type").str == "turn_end")
      val turnStart1 = events1.find(_("type").str == "turn_start").get
      val startImages = turnStart1("images").arr
      assertEquals(startImages.size, 1)
      assertEquals(startImages(0)("label").str, "mock.png")
      assertEquals(startImages(0)("width").num.toInt, 10)
      assertEquals(startImages(0)("height").num.toInt, 12)
      val deltaText1 = events1.filter(_("type").str == "delta").map(_("text").str).mkString
      assert(deltaText1.contains("[image: mock.png, image/png, 10x12]"), deltaText1)

      // 2. Image-only prompt (empty text) succeeds.
      harness.send(ujson.Obj(
        "type" -> "prompt",
        "text" -> "",
        "images" -> ujson.Arr(ujson.Obj(
          "mediaType" -> "image/png",
          "data" -> s"data:image/png;base64,$pngB64",
          "label" -> "only.png"
        )),
      ))
      val events2 = harness.collectUntil(_("type").str == "turn_end")
      assertEquals(events2.last("usage")("input").num.toInt, 1, "Usage should only count the current turn")
      val deltaText2 = events2.filter(_("type").str == "delta").map(_("text").str).mkString
      assert(deltaText2.contains("[image: only.png, image/png, 10x12]"), deltaText2)

      // 3. Invalid image data emits an error without crashing the server.
      harness.send(ujson.Obj(
        "type" -> "prompt",
        "text" -> "bad",
        "images" ->
          ujson.Arr(ujson.Obj("mediaType" -> "image/png", "data" -> "bm90IGFuIGltYWdl", "label" -> "bad.png")),
      ))
      val errEv = harness.collectUntil(_("type").str == "error").last
      assert(errEv("message").str.contains("Unsupported image format"), errEv("message").str)

      // 4. Agent calling viewImage in run_scala emits tool_end.images and passes the image back to the model.
      harness.send(ujson.Obj("type" -> "prompt", "text" -> """run: viewImage("sample.png")"""))
      val events4 = harness.collectUntil(_("type").str == "turn_end")
      val toolEnd4 = events4.find(_("type").str == "tool_end").get
      assert(toolEnd4("success").bool, toolEnd4.toString)
      val toolImages = toolEnd4("images").arr
      assertEquals(toolImages.size, 1)
      assertEquals(toolImages(0)("label").str, "sample.png")
      assertEquals(toolImages(0)("width").num.toInt, 10)
      assertEquals(toolImages(0)("height").num.toInt, 12)
      val deltaText4 = events4.filter(_("type").str == "delta").map(_("text").str).mkString
      assert(deltaText4.contains("[image: sample.png, image/png, 10x12]"), deltaText4)
    finally harness.close()

  test(
    "ready emits settingSpecs/reasoningEfforts/imageLimits, state.revision is strictly monotonic, and list_sessions echoes requestId"
  ):
    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last

      // 1. Dynamic capability metadata in `ready` stays in sync with Scala definitions.
      val specs = ready("settingSpecs").arr.toList
      assertEquals(specs.map(_("key").str), ConfigCommands.Setting.values.map(_.key).toList)
      val predictSpec = specs.find(_("key").str == "predictInput").get
      assertEquals(predictSpec("kind").str, "toggle")
      val apiRefSpec = specs.find(_("key").str == "apiReference").get
      assertEquals(apiRefSpec("kind").str, "select")
      assertEquals(apiRefSpec("choices").arr.map(_.str).toList, List("compact", "full"))

      assertEquals(ready("reasoningEfforts").arr.map(_.str).toList, ModelConfig.ReasoningEfforts)
      val limits = ready("imageLimits").obj
      assertEquals(limits("maxImagesPerMessage").num.toInt, Images.MaxImagesPerMessage)
      assertEquals(limits("maxRawBytesPerImage").num.toInt, Images.MaxRawInputBytes)
      assertEquals(limits("maxTotalRawBytes").num.toInt, ServerProtocol.MaxTotalRawImageBytes)

      // 2. Monotonic state.revision across ready, turn_start, turn_end (single post-turn state), and get_state.
      val revisions = scala.collection.mutable.ListBuffer[Long]()
      revisions += ready("state")("revision").num.toLong
      assert(revisions.head >= 1L)

      harness.send(ujson.Obj("type" -> "prompt", "text" -> "hello revision"))
      val turnEvents = harness.collectUntil(e => e("type").str == "state" && !e("busy").bool)
      val turnEndIdx = turnEvents.indexWhere(_("type").str == "turn_end")
      assert(turnEndIdx >= 0, s"Expected turn_end before idle state: ${turnEvents.map(_("type").str)}")
      val statesAfterTurnEnd = turnEvents.drop(turnEndIdx + 1).filter(_("type").str == "state")
      assertEquals(statesAfterTurnEnd.size, 1, "Expected single state snapshot after turn_end")
      for ev <- turnEvents if ev("type").str == "state" do revisions += ev("revision").num.toLong

      harness.send(ujson.Obj("type" -> "get_state"))
      val stateAfterGet = harness.collectUntil(_("type").str == "state").last
      revisions += stateAfterGet("revision").num.toLong

      assert(revisions.size >= 3, s"Expected multiple revisions, got $revisions")
      assert(
        revisions.zip(revisions.drop(1)).forall((a, b) => a < b),
        s"Expected strictly monotonic state revisions, got $revisions",
      )

      // 3. list_sessions echoes requestId onto sessions_list.
      harness.send(ujson.Obj("type" -> "list_sessions", "requestId" -> "ls-req-42"))
      val listed = harness.collectUntil(_("type").str == "sessions_list").last
      assertEquals(listed("requestId").str, "ls-req-42")
      assert(listed("sessions").arr.nonEmpty, "Expected auto-saved session in sessions_list")
    finally harness.close()

  test("write_starter_config emits config_written and custom provider rejects built-in preset name collisions"):
    // Unit check on shared ProviderEdits.validateProviderName.
    assert(ProviderEdits.validateProviderName("openai").isLeft)
    assert(ProviderEdits.validateProviderName("Anthropic").isLeft)
    assert(ProviderEdits.validateProviderName("my-custom", Set("my-custom")).isLeft)
    assertEquals(ProviderEdits.validateProviderName("my-gateway"), Right("my-gateway"))

    val home = TestEnv.tempDir("atc-server-starter-home").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    val project = TestEnv.tempDir("atc-server-starter-proj").toRealPath().nn

    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "setup_required")

      // 1. Custom provider attempting to hijack a built-in preset name must be rejected.
      harness.send(
        ujson.Obj(
          "type" -> "save_provider",
          "name" -> "openai",
          "api" -> "openai",
          "url" -> "http://localhost:11434/v1",
        )
      )
      val collisionErr = harness.collectUntil(_("type").str == "error").last
      assert(collisionErr("message").str.contains("preset"), collisionErr("message").str)

      // 2. write_starter_config writes ~/.atc/config.json and emits config_written.
      harness.send(ujson.Obj("type" -> "write_starter_config"))
      val events = harness.collectUntil(_("type").str == "setup_required")
      val writtenEvt = events.find(_("type").str == "config_written")
      assert(writtenEvt.isDefined, s"Expected config_written in ${events.map(_("type").str)}")
      assertEquals(writtenEvt.get("scope").str, "global")
      assert(writtenEvt.get("path").str.endsWith("config.json"), writtenEvt.get("path").str)
      assert(Files.isRegularFile(globalDir.resolve("config.json")))
    finally harness.close()

  test("historyRestored shows the original prompt and the same code and text labels as a live tool"):
    val input = AgentMessages.userMessage(AgentMessages.resumeNotices, "continue")
    val call = ToolCall("a", "run_scala", """{"code":"1 + 1","texts":{"sample":"example"}}""")
    val history = List(
      Msg.User(input),
      Msg.Assistant("**Checking**", List(call), None),
      Msg.ToolResults(List(ToolResult("a", "2", false))),
    )
    val session = SessionSnapshot(history, Nil, Nil, TaskNotes(), Nil, "echo/echo")
    val messages = Wire.encode(ServerProtocol.historyRestored(session))("messages").arr
    assertEquals(messages.head("text").str, "continue")
    assertEquals(messages(1)("text").str, "**Checking**")
    val saved = messages(1)("calls")(0)
    val live = Wire.encode(ServerProtocol.toolStart(1, "run_scala", "1 + 1", List("sample" -> "example")))
    assertEquals(saved("code"), live("code"))
    assertEquals(saved("texts"), live("texts"))

  test("historyRestored preserves user image metadata placeholders for both live and saved sessions"):
    val liveImg = ImageInput("image/png", "AAAA", label = "diagram.png", width = 640, height = 480, byteSize = 1234)
    val liveSnap = SessionSnapshot(
      history = List(
        Msg.User("explain this", List(liveImg)),
        Msg.User("", List(liveImg.copy(label = ""))),
      ),
      pendingNotes = Nil,
      userRequests = List("explain this"),
      task = TaskNotes(),
      todos = Nil,
      model = "echo/echo",
    )
    val liveRestored = Wire.encode(ServerProtocol.historyRestored(liveSnap))("messages").arr
    assertEquals(liveRestored(0)("text").str, "explain this")
    assertEquals(liveRestored(0)("imageCount").num.toInt, 1)
    assertEquals(liveRestored(0)("imageLabels").arr.map(_.str).toList, List("diagram.png, image/png, 640x480"))
    assertEquals(liveRestored(1)("text").str, "")
    assertEquals(liveRestored(1)("imageCount").num.toInt, 1)
    assertEquals(liveRestored(1)("imageLabels").arr.map(_.str).toList, List("image/png, 640x480"))

    // Round-trip through SessionStore on disk (where images are serialized as `[image: ...]` placeholders).
    val pngB64 = java.util.Base64.getEncoder.nn.encodeToString(TestImages.pngBytes(8, 6))

    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      harness.send(
        ujson.Obj(
          "type" -> "prompt",
          "text" -> "review screenshot",
          "images" -> ujson.Arr(ujson.Obj("mediaType" -> "image/png", "data" -> pngB64, "label" -> "shot.png")),
        )
      )
      harness.collectUntil(e => e("type").str == "state" && !e("busy").bool)

      val saveFile = project.resolve("img-session.json").toString
      harness.send(ujson.Obj("type" -> "save_session", "path" -> saveFile))
      harness.collectUntil(e => e("type").str == "success" && e("message").str.contains("Saved conversation"))

      harness.send(ujson.Obj("type" -> "new_session"))
      harness.collectUntil(_("type").str == "session_cleared")

      harness.send(ujson.Obj("type" -> "resume_session", "path" -> saveFile))
      val resumed = harness.collectUntil(_("type").str == "history_restored").last
      val userMsg = resumed("messages").arr.find(_("role").str == "user").get
      assertEquals(userMsg("text").str, "review screenshot")
      assertEquals(userMsg("imageCount").num.toInt, 1)
      assertEquals(userMsg("imageLabels").arr.map(_.str).toList, List("shot.png, image/png, 8x6"))
    finally harness.close()

  test("memory permissions, session grants, rules JSON contract, and /memory delete confirmation"):
    val (project, globalDir) = setupEchoProject(
      """  "memory": [
        |    { "pattern": "project/notes/**", "access": "write" },
        |    { "pattern": "project/vault/**", "classified": true }
        |  ]""".stripMargin
    )
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      val ready = harness.collectUntil(_("type").str == "ready").last
      val policyObj = ready("state")("policy").obj
      val memRules = policyObj("memoryRules").arr.toList
      assert(
        memRules.exists(r =>
          r("pattern").str == "project/notes/**" && r("access").str == "write" && r("projectScoped").bool
        ),
        memRules,
      )
      assert(policyObj("classifiedMemoryPatterns").arr.map(_.str).contains("project/vault/**"))

      // 1. Live requestMemory emits permission_request with kind="memory" and records a memory session grant.
      harness.send(
        ujson.Obj(
          "type" -> "run_scala",
          "code" ->
            """requestMemory("global/prefs", Access.Write, "store user preference") { remember("global/prefs/theme", "dark"); recall("global/prefs/theme").map(_.content) }""",
        )
      )
      val memReq = harness.collectUntil(_("type").str == "permission_request").last
      assertEquals(memReq("kind").str, "memory")
      assertEquals(memReq("memory")("namespace").str, "global/prefs")
      assertEquals(memReq("memory")("access").str, "write")
      assert(memReq("memory").obj.contains("current"))
      assert(memReq("memory").obj.contains("alsoChanges"))

      harness.send(ujson.Obj("type" -> "permission_response", "id" -> memReq("id").str, "decision" -> "allow_session"))
      val done = harness.collectUntil(e => e("type").str == "state" && !e("busy").bool)
      val grantState = done.last
      val memGrant = grantState("sessionGrants").arr.find(_("kind").str == "memory")
      assert(memGrant.isDefined, s"Expected memory session grant in ${grantState("sessionGrants")}")
      assertEquals(memGrant.get("target").str, "global/prefs")
      assertEquals(memGrant.get("access").str, "write")

      // 2. Revoking the memory grant by identity removes it from sessionGrants.
      harness.send(
        ujson.Obj("type" -> "revoke_grant", "kind" -> "memory", "target" -> "global/prefs", "access" -> "write")
      )
      val afterRevoke = harness.collectUntil(e => e("type").str == "state" && e("sessionGrants").arr.isEmpty).last
      assertEquals(afterRevoke("sessionGrants").arr.size, 0)

      // 3. /memory add on a policy-classified key notes policy classification; /memory delete confirms via ask_request.
      harness.send(ujson.Obj("type" -> "command", "line" -> "/memory add project/vault/token super-secret"))
      val addSuccess =
        harness.collectUntil(e => e("type").str == "success" && e("message").str.contains("project/vault/token")).last
      assert(addSuccess("message").str.contains("(marked classified by policy)"), addSuccess("message").str)

      harness.send(ujson.Obj("type" -> "command", "line" -> "/memory delete global/prefs/theme"))
      val delAsk = harness.collectUntil(_("type").str == "ask_request").last
      assert(delAsk("question").str.contains("global/prefs/theme"), delAsk("question").str)
      harness.send(ujson.Obj("type" -> "ask_response", "id" -> delAsk("id").str, "answer" -> "Delete"))
      val delSuccess = harness.collectUntil(e => e("type").str == "success" && e("message").str.contains("Deleted"))
      assert(delSuccess.nonEmpty)
    finally harness.close()

  test("interrupting a turn returns an image-only correction to the draft"):
    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> """ask("Wait?")"""))
      harness.collectUntil(_("type").str == "ask_request")
      val data = java.util.Base64.getEncoder.nn.encodeToString(TestImages.pngBytes(4, 3))
      harness.send(ujson.Obj(
        "type" -> "steer",
        "text" -> "",
        "images" -> ujson.Arr(ujson.Obj("mediaType" -> "image/png", "data" -> data, "label" -> "plot.png")),
      ))
      harness.collectUntil(e => e("type").str == "state" && e("queuedInputs").num == 1)
      harness.send(ujson.Obj("type" -> "cancel"))
      val events = harness.collectUntil(_("type").str == "turn_end")
      assertEquals(events.last("outcome").str, "interrupted")
      assertEquals(events.count(_("type").str == "input_returned"), 1)
      val returned = events.find(_("type").str == "input_returned").get
      assertEquals(returned("text").str, "")
      assertEquals(returned("images")(0)("label").str, "plot.png")
      assert(returned("images")(0)("dataUri").str.startsWith("data:image/png;base64,"))
    finally harness.close()

  test(
    "cancel stays non-blocking during kill_process and image decoding, and BoundedLineReader handles chunks/overflow"
  ):
    // 1. Unit tests for BoundedLineReader (multi-line chunk, CRLF, EOF tail, exact max, and Long overflow).
    val reader = BoundedLineReader(StringReader("ok\r\n12345\n1234567\ntail"), maxChars = 5)
    assertEquals(reader.nextLine(), Right(Some("ok")))
    assertEquals(reader.nextLine(), Right(Some("12345")))
    assertEquals(reader.nextLine(), Left(7L))
    assertEquals(reader.nextLine(), Right(Some("tail")))
    assertEquals(reader.nextLine(), Right(None))

    val chunks = BoundedLineReader(StringReader("a\rb\n" + "x" * 16384 + "\nnext\r\n"), maxChars = 4)
    assertEquals(chunks.nextLine(), Right(Some("ab")))
    assertEquals(chunks.nextLine(), Left(16384L))
    assertEquals(chunks.nextLine(), Right(Some("next")))
    assertEquals(chunks.nextLine(), Right(None))

    // 2. End-to-end non-blocking cancel during offloaded kill_process and mid-turn steer image decoding.
    val sleepPatternJson = ujson.write(ujson.Str(ProcessFixture.pattern("sleep")))
    val sleepCmdScala = ScalaSource.stringLiteral(ProcessFixture.command("sleep", "60000"))
    val (project, globalDir) = setupEchoProject(s"""  "commands": [$sleepPatternJson]""")
    val bigPngB64 = java.util.Base64.getEncoder.nn.encodeToString(TestImages.pngBytes(2400, 1600))

    val harness = ServerHarness(Cli.Args(cwd = project, server = true, approveAll = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")

      // Spawn a long-lived background child process.
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> s"spawn($sleepCmdScala).id"))
      val spawnDone = harness.collectUntil(e => e("type").str == "state" && !e("busy").bool)
      assert(
        spawnDone.exists(_("type").str == "turn_end"),
        s"Expected turn_end before idle state: ${spawnDone.map(_("type").str)}",
      )
      val spawnEnd = spawnDone.find(_("type").str == "tool_end").get
      assert(spawnEnd("success").bool, s"Expected spawn to succeed: $spawnEnd")
      assertEquals(spawnDone.last("processes")("count").num.toInt, 1)

      // Block on an interactive ask_request, then fire kill_process + large-image steer + cancel back-to-back.
      harness.send(ujson.Obj("type" -> "run_scala", "code" -> """ask("Wait?")"""))
      val askReq = harness.collectUntil(_("type").str == "ask_request").last
      val cancelStart = System.nanoTime()
      harness.send(ujson.Obj("type" -> "kill_process", "target" -> "p1"))
      harness.send(
        ujson.Obj(
          "type" -> "steer",
          "text" -> "mid-turn image",
          "images" -> ujson.Arr(ujson.Obj("mediaType" -> "image/png", "data" -> bigPngB64, "label" -> "big.png")),
        )
      )
      harness.send(ujson.Obj("type" -> "cancel"))

      val cancelledEvents = harness.collectUntil(_("type").str == "turn_end")
      val cancelMs = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - cancelStart)
      assert(
        cancelledEvents.exists(e =>
          e("type").str == "prompt_cancelled" && e("ids").arr.map(_.str).contains(askReq("id").str)
        ),
        s"Expected prompt_cancelled for ${askReq("id").str} in ${cancelledEvents.map(_("type").str)}",
      )
      assertEquals(cancelledEvents.last("outcome").str, "interrupted")
      assert(cancelMs < 5000L, s"cancel should not stall behind kill_process or image decoding (took ${cancelMs}ms)")

      // Verify the offloaded kill_process still completes cleanly.
      harness.collectUntil(e => e("type").str == "state" && e("processes")("count").num.toInt == 0)
    finally harness.close()

  test(
    "createSkill under --approve-all refreshes skills immediately, withBoundKey cleans up new files, and Listed carries webSearch"
  ):
    // 1. Listed provider choice preserves webSearch setting.
    val listedSpec = ModelSpec(
      provider = "p",
      alias = "m1",
      api = "openai",
      modelId = "m1",
      baseUrl = None,
      apiKey = None,
      settings = ModelConfig(webSearch = Some(true)),
    )
    assertEquals(
      ServerProtocol.providerChoice(ProviderEdits.Choice.Listed(listedSpec), inUse = false).webSearch,
      Some(true),
    )

    // 2. Rolling back a newly created keys.properties deletes it instead of leaving an empty file behind.
    val keyDir = TestEnv.tempDir("atc-key-rollback")
    val freshKeys = keyDir.resolve("keys.properties").nn
    assert(!Files.exists(freshKeys))
    assertEquals(
      SessionCore.withBoundKey(freshKeys, Some("NEW_API_KEY" -> "secret"))(Left("config failed")),
      Left("config failed"),
    )
    assert(!Files.exists(freshKeys), "rollback must remove a newly created keys.properties")

    // 3. createSkill under --approve-all fires HostOutput.skillsChanged and refreshes IDE skills immediately.
    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true, approveAll = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      harness.send(
        ujson.Obj(
          "type" -> "run_scala",
          "code" -> """createSkill(Skill("auto-skill", "Created automatically", "Run $ARGUMENTS"))""",
        )
      )
      val createEvents =
        harness.collectUntil(e =>
          e("type").str == "state" && !e("busy").bool && e("skills").arr.exists(_("name").str == "auto-skill")
        )
      assert(
        createEvents.exists(_("type").str == "turn_end"),
        s"Expected turn_end before idle state: ${createEvents.map(_("type").str)}",
      )
      val stateAfterCreate = createEvents.last
      assert(stateAfterCreate("commands").arr.exists(_("name").str == "/auto-skill"))

      harness.send(ujson.Obj("type" -> "run_scala", "code" -> """readSkill("auto-skill").map(_.name)"""))
      val readDone = harness.collectUntil(_("type").str == "turn_end")
      val readEnd = readDone.find(_("type").str == "tool_end").get
      assertEquals(readEnd("success").bool, true)
      assert(readEnd("output").str.contains("Some(\"auto-skill\")"), readEnd("output").str)
    finally harness.close()

  test("/skills refreshes newly added skills on disk before opening the editor panel"):
    val (project, globalDir) = setupEchoProject()
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      val skillDir = project.resolve(".atc/skills/smoke").nn
      Files.createDirectories(skillDir)
      Files.writeString(
        skillDir.resolve("SKILL.md"),
        "---\nname: smoke\ndescription: Smoke test skill\n---\n\nRun smoke.\n",
      )
      harness.send(ujson.Obj("type" -> "command", "line" -> "/skills"))
      val events = harness.collectUntil(e => e("type").str == "open_panel" && e("panel").str == "skills")
      val latestState = events.findLast(_("type").str == "state")
      assert(
        latestState.exists(_("skills").arr.exists(s => s("name").str == "smoke" && s("enabled").bool)),
        s"expected refreshed smoke skill before open_panel: ${events.map(_("type").str)}",
      )
    finally harness.close()

  test("ServerProtocol.parsePermissionAnswer decodes optional hosts and fails closed on malformed hosts"):
    assertEquals(
      ServerProtocol.parsePermissionAnswer(
        ujson.Obj("decision" -> "allow_always", "hosts" -> ujson.Arr("https://github.com/lampepfl/atc")),
        allowAlwaysPermitted = true,
      ),
      atc.perms.PermissionAnswer(Decision.AllowAlways, Some(List("https://github.com/lampepfl/atc"))),
    )
    assertEquals(
      ServerProtocol.parsePermissionAnswer(
        ujson.Obj("decision" -> "deny", "hosts" -> ujson.Arr("https://github.com/lampepfl/atc")),
        allowAlwaysPermitted = true,
      ),
      atc.perms.PermissionAnswer(Decision.Deny, None),
    )
    assertEquals(
      ServerProtocol.parsePermissionAnswer(
        ujson.Obj("decision" -> "allow_once", "hosts" -> ujson.Str("not-an-array")),
        allowAlwaysPermitted = true,
      ),
      atc.perms.PermissionAnswer(Decision.AllowOnce, Some(Nil)),
    )

  test("network permission prompt supports narrowing hosts to URLs on Allow Always and rejects invalid edits"):
    val (project, globalDir) = setupEchoProject()
    val projectCfg = project.resolve(".atc/config.json").nn
    // Add a denyHosts entry so we can verify an edited grant colliding with denyHosts is rejected before saving.
    Files.writeString(
      projectCfg,
      """{ "files": [{ "path": ".", "access": "write" }], "denyHosts": ["https://blocked.example/secret/*"] }""",
    )
    val harness = ServerHarness(Cli.Args(cwd = project, server = true), globalDir)
    try
      harness.collectUntil(_("type").str == "ready")
      // 1. Agent asks for broad FQDNs; user narrows them to specific repo URLs and chooses allow_always.
      harness.send(
        ujson.Obj(
          "type" -> "run_scala",
          "code" -> """requestNetwork(List("github.com", "raw.githubusercontent.com"), "read ATC") { "ok" }""",
        )
      )
      val permEvent = harness.collectUntil(_("type").str == "permission_request").last
      assertEquals(permEvent("kind").str, "network")
      assertEquals(permEvent("hosts").arr.map(_.str).toList, List("github.com", "raw.githubusercontent.com"))
      harness.send(
        ujson.Obj(
          "type" -> "permission_response",
          "id" -> permEvent("id").str,
          "decision" -> "allow_always",
          "hosts" -> ujson.Arr(
            "https://github.com/lampepfl/atc/",
            "https://raw.githubusercontent.com/lampepfl/atc",
          ),
        )
      )
      val done = harness.collectUntil(_("type").str == "turn_end")
      val toolEnd = done.find(_("type").str == "tool_end").get
      assertEquals(toolEnd("success").bool, true)
      val savedHosts = ujson.read(Files.readString(projectCfg).nn)("hosts").arr.map(_.str).toList
      assertEquals(
        savedHosts,
        List("https://github.com/lampepfl/atc", "https://raw.githubusercontent.com/lampepfl/atc"),
      )

      // 2. An edited grant colliding with denyHosts is rejected without modifying .atc/config.json.
      harness.send(
        ujson.Obj(
          "type" -> "run_scala",
          "code" -> """requestNetwork(List("example.com"), "fetch") { "ok" }""",
        )
      )
      val perm2 = harness.collectUntil(_("type").str == "permission_request").last
      harness.send(
        ujson.Obj(
          "type" -> "permission_response",
          "id" -> perm2("id").str,
          "decision" -> "allow_always",
          "hosts" -> ujson.Arr("https://blocked.example/secret/key"),
        )
      )
      val done2 = harness.collectUntil(_("type").str == "turn_end")
      assert(done2.exists(e => e("type").str == "error" && e("message").str.contains("rejected")), done2.toString)
      val toolEnd2 = done2.find(_("type").str == "tool_end").get
      assertEquals(toolEnd2("success").bool, false)
      assertEquals(
        ujson.read(Files.readString(projectCfg).nn)("hosts").arr.map(_.str).toList,
        savedHosts,
        "rejected edit must not be written to .atc/config.json",
      )
    finally harness.close()
