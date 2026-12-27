package atc.server

import atc.{Cli, TestEnv, TestImages}
import atc.agent.{SessionSnapshot, SessionStore}
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.{LocalServer, Msg}
import atc.protocol.{ClientMessage, ServerEvent, Wire}

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.CompletableFuture

/** End-to-end tests for terminal-client server behavior: menus for bare commands, `request_done`
  * tracking, `ClientUi` popup helpers, image loading and completions, `-p` runs, and first-run setup. */
class ServerTerminalSuite extends munit.FunSuite, ServerFixture:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  private def decodeStrict(raw: ujson.Obj): ServerEvent =
    Wire.decodeEvent(ujson.write(raw)).fold(err => fail(s"Undecodable server event ($err): $raw"), identity)

  extension (h: ServerHarness)
    private def tell(message: ClientMessage): Unit = h.send(Wire.encode(message))
    private def until[E <: ServerEvent](pick: PartialFunction[ServerEvent, E]): E =
      def decoded(raw: ujson.Obj): Option[E] = pick.lift(decodeStrict(raw))
      decoded(h.collectUntil(decoded(_).isDefined, 20).last).get
    /** Every event up to the `request_done` for `id`. */
    private def finish(id: String): List[ServerEvent] =
      h.collectUntil(e => e("type").str == "request_done" && e("requestId").str == id, 40).map(decodeStrict)
    private def command(line: String, id: String): Unit = h.tell(ClientMessage.Command(line, Some(id)))
    private def pick(row: String => Boolean): ServerEvent.MenuRequest =
      val menu = h.until { case m: ServerEvent.MenuRequest => m }
      val index = menu.options.indexWhere(row)
      assert(index >= 0, s"no such row in ${menu.options}")
      h.tell(ClientMessage.MenuResponse(menu.id, Some(List(index))))
      menu

  private def withServer(args: Cli.Args, globalDir: Path)(body: ServerHarness => Unit): Unit =
    val harness = ServerHarness(args, globalDir)
    try
      harness.until { case r: ServerEvent.Ready => r }
      body(harness)
    finally harness.close()

  private def menus(cwd: Path): Cli.Args = Cli.Args(cwd = cwd, server = true, client = Cli.Client.Menus)

  test("bare commands open menus whose choices run the same actions as typed arguments"):
    val (project, globalDir) = setupEchoProject()
    val skillDir = project.resolve(".atc/skills/demo").nn
    Files.createDirectories(skillDir)
    Files.writeString(skillDir.resolve("SKILL.md"), "---\nname: demo\ndescription: Demo skill\n---\nBody\n")
    withServer(menus(project), globalDir): h =>
      // Settings menu returns after each change; Done leaves it and ends the request.
      h.command("/config", "settings")
      h.pick(_.startsWith("autoCompactThreshold "))
      val values = h.until { case m: ServerEvent.MenuRequest => m }
      assert(values.options(values.initial).endsWith("(current)"), values)
      assertEquals(values.options.last, "Back")
      h.tell(ClientMessage.MenuResponse(values.id, Some(List(values.options.size - 1))))
      h.pick(_ == "Done")
      h.finish("settings")

      h.command("/classifiedmodel", "classified")
      h.pick(_.startsWith("echo/echo"))
      assert(h.finish("classified").exists { case _: ServerEvent.Success => true; case _ => false })

      h.command("/providers", "providers")
      h.pick(_.startsWith("echo "))
      h.pick(_ == "Turn off")
      val refused = h.until { case e: ServerEvent.Error => e }
      assert(refused.message.contains("switch to another model"), refused)
      h.pick(_ == "Back") // refused, so the provider's own menu is back
      h.pick(_ == "Done")
      h.finish("providers")

      // Skills menu toggles a project skill off, then exits via Done.
      h.command("/skills", "skills")
      h.pick(_.startsWith("demo "))
      h.pick(_ == "Disable")
      assert(
        h.until { case s: ServerEvent.Success => s }.message.toLowerCase(java.util.Locale.ROOT).contains("disabled")
      )
      h.pick(_ == "Done")
      h.finish("skills")

      // Memories menu shows content and deletes an entry cleanly (exits automatically when empty).
      h.command("/memory add project/note keep this", "m-add")
      h.finish("m-add")
      h.command("/memory", "m-menu")
      h.pick(_.contains("project/note"))
      h.pick(_ == "Show content")
      assert(h.until { case o: ServerEvent.OutputBlock => o }.content.contains("keep this"))
      h.pick(_.contains("project/note"))
      h.pick(_ == "Delete")
      h.pick(_ == "Delete")
      h.finish("m-menu")

      // Left without a choice: nothing changes, and the request still ends.
      h.command("/model", "model")
      val models = h.until { case m: ServerEvent.MenuRequest => m }
      h.tell(ClientMessage.MenuResponse(models.id, None))
      assert(h.finish("model").exists { case i: ServerEvent.Info => i.message.startsWith("model:"); case _ => false })

  /** A config with the `echo` model in use and a `gateway` provider holding `fields`. */
  private def gatewayConfig(fields: (String, ujson.Value)*): String =
    ujson.write(
      ujson.Obj(
        "providers" -> ujson.Obj(
          "echo" -> ujson.Obj("api" -> "echo", "models" -> ujson.Obj("echo" -> ujson.Obj())),
          "gateway" -> ujson.Obj.from(("api" -> ujson.Str("openai")) :: fields.toList),
        ),
        "model" -> "echo",
        "predictInput" -> false,
      ),
      indent = 2,
    )

  private def modelList = """{"object":"list","data":[{"id":"m","object":"model"}]}"""

  test("/providers removes a provider from every config file, unless one of its models is in use"):
    val (project, globalDir) = setupEchoProject(""" "providers": { "gateway": { "models": { "b": {} } } } """)
    val files = List(globalDir.resolve("config.json").nn, project.resolve(".atc/config.json").nn)
    val keys = globalDir.resolve("keys.properties").nn
    Files.writeString(
      files.head,
      gatewayConfig(
        "url" -> "http://127.0.0.1:9/v1",
        "key" -> "${GATEWAY_KEY}",
        "models" -> ujson.Obj("a" -> ujson.Obj()),
      ),
    )
    Files.writeString(keys, "GATEWAY_KEY=secret\n")
    def providers(file: Path) = ujson.read(Files.readString(file).nn)("providers").obj.keySet.toSet
    withServer(menus(project), globalDir): h =>
      h.command("/providers", "remove")
      h.pick(_.startsWith("echo "))
      h.pick(_ == "Remove this provider")
      assert(h.until { case e: ServerEvent.Error => e }.message.contains("switch to another model"))
      h.pick(_ == "Back")

      h.pick(_.startsWith("gateway "))
      h.pick(_ == "Remove this provider")
      val question = h.pick(_ == "Back").title
      assert(question.contains("gateway and its 2 model entries") && question.contains(" and "), question)
      assert(question.contains("GATEWAY_KEY") && !question.contains("secret"), question)
      assertEquals(files.map(providers), List(Set("echo", "gateway"), Set("gateway")), "nothing removed yet")

      h.pick(_ == "Remove this provider")
      h.pick(_ == "Remove")
      assert(h.until { case s: ServerEvent.Success => s }.message.startsWith("gateway removed"))
      assert(!h.pick(_ == "Done").options.exists(_.startsWith("gateway ")))
      h.finish("remove")
    assertEquals(files.map(providers), List(Set("echo"), Set.empty[String]))
    assertEquals(Files.readString(keys).nn, "GATEWAY_KEY=secret\n")

  test("/providers changes a provider's key and base URL, and asks for a new key for another server"):
    LocalServer.withServer(_ => (200, "application/json", modelList)): (first, firstRequests) =>
      LocalServer.withServer(_ => (200, "application/json", modelList)): (second, secondRequests) =>
        val (project, globalDir) = setupEchoProject()
        val config = globalDir.resolve("config.json").nn
        Files.writeString(config, gatewayConfig("url" -> first, "key" -> "${ATC_TEST_GATEWAY_KEY}"))
        def gateway = ujson.read(Files.readString(config).nn)("providers")("gateway")
        withServer(menus(project), globalDir): h =>
          def answer(text: Option[String]): ServerEvent.InputRequest =
            val input = h.until { case i: ServerEvent.InputRequest => i }
            h.tell(ClientMessage.InputResponse(input.id, text))
            input
          def refreshed(): Unit =
            h.until { case s: ServerEvent.Success if s.message.startsWith("Refreshed models: gateway") => s }
            ()

          h.command("/providers", "edit")
          h.pick(_.startsWith("gateway "))
          h.pick(_ == "Set API key (ATC_TEST_GATEWAY_KEY)")
          assert(answer(Some("first-key")).secret)
          refreshed()
          assertEquals(firstRequests().last.headers("authorization"), "Bearer first-key")

          // Another path on the same server keeps the key.
          h.pick(_.startsWith("gateway "))
          h.pick(_ == s"Change base URL ($first)")
          assert(!answer(Some(s"$first/v2")).secret)
          refreshed()
          assertEquals(gateway("url").str, s"$first/v2")
          assertEquals(firstRequests().last.headers("authorization"), "Bearer first-key")

          // Another server needs its own key; without one nothing changes.
          h.pick(_.startsWith("gateway "))
          h.pick(_.startsWith("Change base URL"))
          answer(Some(second))
          assert(answer(None).secret)
          h.pick(_.startsWith("Change base URL"))
          assertEquals(gateway("url").str, s"$first/v2")
          assertEquals(secondRequests(), Nil)
          answer(Some(second))
          answer(Some("second-key"))
          refreshed()
          assertEquals(gateway("url").str, second)
          assertEquals(secondRequests().map(_.headers("authorization")).distinct, List("Bearer second-key"))
          h.pick(_ == "Done")
          h.finish("edit")
        val keys = atc.config.KeyBindings.load(List(globalDir.resolve("keys.properties").nn))
        assertEquals(keys.get("ATC_TEST_GATEWAY_KEY"), Some("first-key"))
        assertEquals(gateway("key").str, "${GATEWAY_API_KEY}")
        assertEquals(keys.get("GATEWAY_API_KEY"), Some("second-key"))

  test("a provider is reconfigured without a global config, and a project key that wins is reported"):
    LocalServer.withServer(_ => (200, "application/json", modelList)): (url, _) =>
      val (project, globalDir) = setupEchoProject()
      Files.delete(globalDir.resolve("config.json"))
      Files.writeString(project.resolve(".atc/keys.properties"), "ATC_TEST_GATEWAY_KEY=project-key\n")
      val explicit = TestEnv.tempDir("atc-explicit").resolve("mine.json").nn
      Files.writeString(explicit, gatewayConfig("url" -> url, "key" -> "${ATC_TEST_GATEWAY_KEY}"))
      withServer(menus(project).copy(config = Some(explicit), approveAll = true), globalDir): h =>
        h.command("/providers", "edit")
        h.pick(_.startsWith("gateway "))
        h.pick(_.startsWith("Change base URL"))
        val address = h.until { case i: ServerEvent.InputRequest => i }
        h.tell(ClientMessage.InputResponse(address.id, Some(s"$url/v2")))
        h.pick(_.startsWith("gateway "))
        h.pick(_ == "Replace API key (ATC_TEST_GATEWAY_KEY)")
        val key = h.until { case i: ServerEvent.InputRequest => i }
        h.tell(ClientMessage.InputResponse(key.id, Some("global-key")))
        val warning = h.until { case w: ServerEvent.Warn => w }.message
        assert(warning.contains("keys.properties") && !warning.contains("project-key"), warning)
        h.pick(_ == "Done")
        h.finish("edit")
      assertEquals(ujson.read(Files.readString(explicit).nn)("providers")("gateway")("url").str, s"$url/v2")
      assert(!Files.exists(globalDir.resolve("config.json")), "the edit belongs to the -c file")

  test("ClientUi.chooseMany filters out-of-range indices and askSecretOrWait withdraws when done completes"):
    val cwd = TestEnv.tempDir("atc-clientui").toRealPath().nn
    val pipe = atc.TestPipe()
    val out = ByteArrayOutputStream()
    val transport = ServerTransport(cwd, pipe.in, PrintStream(out, true, UTF_8))
    transport.start()
    val ui = ClientUi(transport, menusAvailable = true)
    try
      @volatile var chosen = Option.empty[Set[Int]]
      val t1 = Thread(() => chosen = ui.chooseMany("Pick", List("a", "b"), Set(1)))
      t1.start()
      atc.TestHelpers.eventually("menu_request")(out.toString(UTF_8).contains("\"menu_request\""))
      val req = ujson.read(out.toString(UTF_8).linesIterator.toList.last).obj
      assertEquals(req("multiple").bool, true)
      assertEquals(req("checked").arr.map(_.num.toInt).toList, List(1))
      pipe.writeLine(
        ujson.write(ujson.Obj("type" -> "menu_response", "id" -> req("id").str, "selected" -> ujson.Arr(0, 99)))
      )
      t1.join(5000)
      assertEquals(chosen, Some(Set(0)))

      // askSecretOrWait withdraws the input prompt if `done` completes first.
      out.reset()
      val done = CompletableFuture[Unit]()
      @volatile var secret = Option("unassigned")
      val t2 = Thread(() => secret = ui.askSecretOrWait("Paste token", done))
      t2.start()
      atc.TestHelpers.eventually("input_request")(out.toString(UTF_8).contains("\"input_request\""))
      done.complete(())
      t2.join(5000)
      assertEquals(secret, None)
      assert(out.toString(UTF_8).contains("\"prompt_cancelled\""), out.toString(UTF_8))
    finally
      pipe.close()
      transport.close()

  test("a request ends after everything that followed from it, and Ctrl-C takes its question back"):
    val (project, globalDir) = setupEchoProject()
    withServer(menus(project), globalDir): h =>
      h.tell(ClientMessage.Prompt("run: 40 + 2", requestId = Some("p1")))
      val turn = h.finish("p1")
      assertEquals(turn.collect { case t: ServerEvent.ToolEnd => t.success }, List(true))
      assert(turn.indexWhere(_.isInstanceOf[ServerEvent.TurnEnd]) < turn.size - 1)
      h.command("/memory add project/note keep this", "add")
      h.finish("add")
      h.command("/memory clear all", "clear")
      val question = h.until { case c: ServerEvent.ConfirmRequest => c }
      h.tell(ClientMessage.Cancel())
      val after = h.finish("clear")
      assert(
        after.exists { case c: ServerEvent.PromptCancelled => c.ids.contains(question.id); case _ => false },
        after
      )

  test("completions, and images that a classified file needs a confirmation for"):
    val (project, globalDir) = setupEchoProject()
    Files.createDirectories(project.resolve("secrets"))
    Files.write(project.resolve("secrets/key.png"), TestImages.pngBytes(2, 2))
    Files.write(project.resolve("shot.png"), TestImages.pngBytes(3, 2))
    withServer(menus(project), globalDir): h =>
      h.tell(ClientMessage.Complete("c1", List("/mo")))
      val completions = h.until { case c: ServerEvent.Completions => c }
      assertEquals(completions.requestId, "c1")
      assert(completions.candidates.contains("/model"), completions)

      def load(message: ClientMessage.LoadImages): ServerEvent.ImagesLoaded =
        h.tell(message)
        h.until { case i: ServerEvent.ImagesLoaded => i }
      val plain = load(ClientMessage.LoadImages("i1", paths = List("shot.png")))
      assertEquals(plain.images.map(i => (i.label, i.width, i.height)), List(("shot.png", 3, 2)))
      val guarded = load(ClientMessage.LoadImages("i2", paths = List("shot.png", "secrets/key.png")))
      assertEquals((guarded.images, guarded.classified), (Nil, List("secrets/key.png")))
      val allowed = load(ClientMessage.LoadImages("i3", paths = List("secrets/key.png"), allowClassified = true))
      assertEquals(allowed.images.size, 1)
      assertEquals(load(ClientMessage.LoadImages("i4", text = Some("just words"))).matched, false)
      assert(load(ClientMessage.LoadImages("i5", paths = List("none.png"))).error.isDefined)
      val invalidUri = load(ClientMessage.LoadImages("i6", paths = List("file://[bad")))
      assertEquals(invalidUri.requestId, "i6")
      assert(invalidUri.error.isDefined, invalidUri)
      val pasted = load(ClientMessage.LoadImages("i7", text = Some(project.resolve("shot.png").toString)))
      assertEquals((pasted.matched, pasted.images.size), (true, 1))

  test("without menus nothing is kept between runs, and lists are printed"):
    val (project, globalDir) = setupEchoProject()
    val saved = SessionStore.autoSavePath(globalDir.getParent.nn, project)
    SessionStore.checkpoint(
      saved,
      SessionSnapshot(List(Msg.User("before")), Nil, Nil, TaskNotes(), Nil, "echo/echo"),
    )
    val before = Files.readString(saved)
    withServer(menus(project).copy(client = Cli.Client.Plain), globalDir): h =>
      h.command("/model", "m")
      val shown = h.finish("m")
      assert(
        shown.exists { case o: ServerEvent.OutputBlock => o.content.contains("echo/echo"); case _ => false },
        shown
      )
      assert(!shown.exists(e => e.isInstanceOf[ServerEvent.MenuRequest] || e.isInstanceOf[ServerEvent.AskRequest]))
      h.tell(ClientMessage.Prompt("hello", requestId = Some("p")))
      h.finish("p")
    assertEquals(Files.readString(saved), before)

  test("a -p run answers once without prompting and exits with the turn's outcome"):
    val (project, globalDir) = setupEchoProject()
    def run(prompt: String): (List[ServerEvent], Int) =
      val args = menus(project).copy(client = Cli.Client.Plain, prompt = Some(prompt))
      val h = ServerHarness(args, globalDir)
      try
        val events = h.collectUntil(_("type").str == "turn_end", 90).map(decodeStrict)
        h.awaitExit()
        (events, h.exitCode.get)
      finally h.close(expectExitCode = None)
    val (events, code) = run("run: 1 + 1")
    assertEquals(code, 0)
    assert(events.exists { case t: ServerEvent.ToolEnd => t.output.contains("2"); case _ => false }, events)
    val (refused, _) = run("""run: requestExec("curl *", "fetch") { exec("curl x") }""")
    assert(!refused.exists(_.isInstanceOf[ServerEvent.PermissionRequest]))

  test("first run: choosing Configure providers myself writes starter config and exits"):
    val home = TestEnv.tempDir("atc-terminal-first").toRealPath().nn
    val project = TestEnv.tempDir("atc-terminal-first-proj").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    val h = ServerHarness(menus(project), globalDir)
    try
      val menu = h.pick(_ == atc.FirstRun.ConfigureYourselfLabel)
      assertEquals(menu.multiple, false)
      h.awaitExit()
      assertEquals(h.exitCode, Some(0))
      assert(Files.isRegularFile(globalDir.resolve("config.json")))
    finally h.close(expectExitCode = None)

  test("first run: stdin EOF during setup exits cleanly without starting a session"):
    val home = TestEnv.tempDir("atc-terminal-eof").toRealPath().nn
    val project = TestEnv.tempDir("atc-terminal-eof-proj").toRealPath().nn
    val globalDir = home.resolve(".atc").nn
    val h = ServerHarness(menus(project), globalDir)
    try
      h.until { case m: ServerEvent.MenuRequest => m }
      h.closeEofOnly()
    finally ()

  test("resume prints Task Notes before Todos for terminal clients"):
    val (project, globalDir) = setupEchoProject()
    val saved = SessionStore.autoSavePath(globalDir.getParent.nn, project)
    SessionStore.checkpoint(
      saved,
      SessionSnapshot(
        List(Msg.User("work")),
        Nil,
        Nil,
        TaskNotes(goal = "finish review"),
        List(Todo("check order", TodoStatus.InProgress)),
        "echo/echo",
      ),
    )
    withServer(menus(project).copy(client = Cli.Client.Plain), globalDir): h =>
      h.command(s"/resume ${saved.toAbsolutePath}", "res")
      val events = h.finish("res")
      val taskIdx = events.indexWhere { case o: ServerEvent.OutputBlock => o.title == "Task Notes"; case _ => false }
      val todoIdx = events.indexWhere { case t: ServerEvent.Todos => t.items.nonEmpty; case _ => false }
      assert(taskIdx >= 0 && todoIdx > taskIdx, s"expected Task Notes before Todos in $events")

  test("the server recognizes every protocol message a client can send"):
    val (project, globalDir) = setupEchoProject()
    withServer(menus(project), globalDir): h =>
      val messages = List[ClientMessage](
        ClientMessage.Steer("x"),
        ClientMessage.Cancel(),
        ClientMessage.GetState(Some("s")),
        ClientMessage.HoldMonitors(),
        ClientMessage.PermissionResponse("none", "deny"),
        ClientMessage.SkillResponse("none", "deny"),
        ClientMessage.AskResponse("none", None),
        ClientMessage.ContinueResponse("none", false),
        ClientMessage.TrustResponse("none", "skip"),
        ClientMessage.MenuResponse("none", None),
        ClientMessage.ConfirmResponse("none", false),
        ClientMessage.InputResponse("none", None),
        ClientMessage.GetState(Some("last")),
      )
      messages.foreach(h.tell)
      val answers = h.finish("last")
      assert(
        !answers.exists {
          case w: ServerEvent.Warn => w.message.contains("Unknown protocol message")
          case e: ServerEvent.Error => e.message.contains("Unknown protocol message")
          case _ => false
        },
        answers,
      )

  test("/auto-reject supports immediate rejection, timed prompts with timed_out, and /perms grant"):
    val (project, globalDir) = setupEchoProject()
    withServer(menus(project), globalDir): h =>
      // 1. Toggle on (default 0s, immediate rejection).
      h.command("/auto-reject", "ar-on")
      val onEvents = h.finish("ar-on")
      assert(
        onEvents.collect { case s: ServerEvent.State => s.autoRejectSeconds }.contains(Some(0)),
        onEvents,
      )
      h.tell(ClientMessage.Prompt("""run: requestExec(Set("echo hi"), "say hi") { "ok" }""", requestId = Some("p-imm")))
      val immEvents = h.finish("p-imm")
      assert(!immEvents.exists(_.isInstanceOf[ServerEvent.PermissionRequest]), immEvents)
      assert(
        immEvents.exists {
          case i: ServerEvent.Info => i.message.contains("Auto-rejected commands echo hi")
          case _ => false
        },
        immEvents,
      )

      // 2. Grant the auto-rejected request via /perms grant 1.
      h.command("/perms grant 1", "grant-1")
      val grantEvents = h.finish("grant-1")
      assert(
        grantEvents.exists { case s: ServerEvent.Success => s.message.contains("echo hi"); case _ => false },
        grantEvents,
      )

      // 3. Switch to timed auto-reject (5s): server sends timeoutSeconds and handles timed_out.
      h.command("/auto-reject 5", "ar-5")
      val timedState = h.finish("ar-5")
      assert(timedState.collect { case s: ServerEvent.State => s.autoRejectSeconds }.contains(Some(5)), timedState)
      h.tell(ClientMessage.Prompt(
        """run: requestExec(Set("echo bye"), "say bye") { "ok" }""",
        requestId = Some("p-to")
      ))
      val permReq = h.until { case r: ServerEvent.PermissionRequest => r }
      assertEquals(permReq.timeoutSeconds, Some(5))
      h.tell(ClientMessage.PermissionResponse(permReq.id, "timed_out"))
      val toEvents = h.finish("p-to")
      assert(
        toEvents.exists {
          case i: ServerEvent.Info => i.message.contains("Auto-rejected commands echo bye")
          case _ => false
        },
        toEvents,
      )

      // 4. Turn off.
      h.command("/auto-reject off", "ar-off")
      val offEvents = h.finish("ar-off")
      assert(offEvents.collect { case s: ServerEvent.State => s.autoRejectSeconds }.contains(None), offEvents)
