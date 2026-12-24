package atc.server

import atc.{Cli, TestEnv, TestImages}
import atc.agent.{SessionSnapshot, SessionStore}
import atc.commands.MenuUi
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.Msg
import atc.protocol.{ClientMessage, ServerEvent, Wire}

import java.nio.file.{Files, Path}

/** End-to-end tests for terminal-client server behavior: menus for bare commands, `request_done`
  * tracking, image loading and completions, `-p` runs, and first-run setup. */
class TerminalClientSuite extends munit.FunSuite, ServerFixture:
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
    withServer(menus(project), globalDir): h =>
      // The settings menu comes back after each change; Done leaves it and ends the request.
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
      assert(h.finish("classified").exists { case s: ServerEvent.Success => true; case _ => false })
      h.command("/providers", "providers")
      h.pick(_.startsWith("echo "))
      h.pick(_ == "Turn off")
      val refused = h.until { case e: ServerEvent.Error => e }
      assert(refused.message.contains("switch to another model"), refused)
      h.pick(_ == "Back") // refused, so the provider's own menu is back
      h.pick(_ == "Done")
      h.finish("providers")

      // Left without a choice: nothing changes, and the request still ends.
      h.command("/model", "model")
      val models = h.until { case m: ServerEvent.MenuRequest => m }
      h.tell(ClientMessage.MenuResponse(models.id, None))
      assert(h.finish("model").exists { case i: ServerEvent.Info => i.message.startsWith("model:"); case _ => false })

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

  test("MenuUi.menuLoop clamps cursor on shrinking entries and exits when empty"):
    val items = scala.collection.mutable.ListBuffer("a", "b", "c")
    val initials = scala.collection.mutable.ListBuffer.empty[Int]
    val picks = scala.collection.mutable.Queue(Some(2), Some(1), Some(0))
    val ui = new MenuUi:
      def menusAvailable: Boolean = true
      def chooseIndex(title: String, options: List[String], initial: Int): Option[Int] =
        initials += initial
        picks.dequeue()
      def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]] = None
      def confirm(question: String): Boolean = false
      def askText(question: String): Option[String] = None
      def askSecret(question: String): Option[String] = None
      def println(text: String): Unit = ()
      def info(text: String): Unit = ()
      def success(text: String): Unit = ()
      def warn(text: String): Unit = ()
      def error(text: String): Unit = ()
    ui.menuLoop("Items", exitWhenEmpty = true)(() => items.toList.map(x => x -> (() => { val _ = items -= x })))
    assertEquals(initials.toList, List(0, 1, 0))
    assert(items.isEmpty)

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
