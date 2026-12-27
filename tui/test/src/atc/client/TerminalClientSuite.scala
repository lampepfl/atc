package atc.client

import atc.TuiHelpers
import atc.protocol.*
import atc.protocol.ClientMessage as M
import atc.ui.{Ansi, Background, TestTerminal, Tui, Utf8Output}

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8

/** The client against a scripted server: what it draws, what it sends, and who has the
  * terminal when. */
class TerminalClientSuite extends munit.FunSuite:
  import ServerEvent.*

  private final class Session(options: ClientOptions, plain: Boolean):
    val server = FakeServer()
    private val out = ByteArrayOutputStream()
    val answer = ByteArrayOutputStream()
    val terminal = TestTerminal.open(100, 40, out, plain)
    private val tui = Tui(
      terminal,
      historyFile = None,
      answer = Option.when(options.prompt)(Utf8Output(answer)),
      enterDelayNanos = 0L,
      env = _ => None,
    )
    @volatile var code = Option.empty[Int]
    private val main = Background.start("test-client") { code = Some(TerminalClient(tui, server, options).run()) }

    def screen: String = Ansi.Sgr.replaceAllIn(out.toString(UTF_8), "")
    def shows(text: String)(using munit.Location): Unit =
      try TuiHelpers.eventually(s"'$text'")(screen.contains(text))
      catch
        case e: munit.FailException => fail(s"never showed '$text':\n${screen.replace("\u001b", "ESC")}", e)
    /** Forget what was drawn. */
    def clear(): Unit = out.reset()
    def done(id: Option[String]): Unit = server.emit(RequestDone(id.get))
    /** Start a turn the way a server answers a prompt. */
    def turn(text: String)(using munit.Location): Option[String] =
      terminal.send(text + "\r")
      val id = server.next[M.Prompt].requestId
      server.emit(TurnStart(text, "user"))
      id
    def endTurn(id: Option[String], label: String = "finished"): Unit =
      server.emit(TurnEnd(label, label, 0, 1.0, 0, Usage(), ContextInfo(1000)), RequestDone(id.get))
    /** Wait until a turn finishes, `KeyReader` stops, and the next prompt is drawn. */
    def awaitPrompt(label: String = "finished")(using munit.Location): Unit =
      shows(s"$label in")
      try
        TuiHelpers.eventually(s"prompt after '$label in'"):
          val text = screen
          val ended = text.lastIndexOf(s"$label in")
          ended >= 0 && text.indexOf("\u001b[2K> ", ended) >= 0
      catch
        case e: munit.FailException =>
          fail(s"prompt never appeared after '$label in':\n${screen.replace("\u001b", "ESC")}", e)
    def join()(using munit.Location): Unit =
      main.join(10000)
      assert(!main.isAlive, "TerminalClient main thread did not exit within 10s")
      tui.close()

  /** A session past its start; it is ended afterwards unless the test did. */
  private def session(
    options: ClientOptions = ClientOptions(),
    plain: Boolean = false,
    state: State = FakeServer.state,
  )(body: Session => Unit): Unit =
    val s = Session(options, plain)
    try
      s.server.begin(state)
      body(s)
    finally
      s.server.finish()
      s.terminal.end()
      s.join()

  test("a prompt goes to the server, its turn is drawn, and the next prompt waits for the end"):
    session(): s =>
      s.shows("ATC 1.2.3")
      s.shows("/work/project")
      val id = s.turn("fix it")
      s.server.emit(Delta("Done: "), Delta("fixed.\n"), AssistantEnd())
      s.shows("Done: fixed.")
      // Typed during the turn: a correction, not a prompt.
      s.terminal.send("and test it\r")
      assertEquals(s.server.next[M.Steer].text, "and test it")
      s.server.emit(InputAccepted("and test it"))
      s.endTurn(id)
      s.awaitPrompt()
      s.terminal.send("next\r")
      assertEquals(s.server.next[M.Prompt].text, "next")

  test("a slash command typed during a turn is not sent as a correction"):
    session(): s =>
      val id = s.turn("go")
      s.terminal.send("/mode local\r")
      s.shows("/mode was not run")
      assertEquals(s.server.pending, Nil)
      s.endTurn(id)

  test("Ctrl-C cancels the turn, and what the agent did not use returns to the prompt"):
    session(): s =>
      val id = s.turn("go")
      s.terminal.send("\u0003")
      s.server.next[M.Cancel]
      val image = ImageInfo("draft.png", "image/png", 4, 3, 3, "data:image/png;base64,AAAA")
      s.server.emit(InputReturned("use the other file", Some(List(image))))
      s.endTurn(id, "interrupted")
      s.shows("use the other file")
      s.terminal.send(" please\r")
      val prompt = s.server.next[M.Prompt]
      assertEquals(prompt.text, "use the other file please")
      assertEquals(prompt.images, Some(List(image.attachment)))

  test("a permission request takes the terminal, and its answer names the request"):
    session(): s =>
      val id = s.turn("go")
      s.server.emit(PermissionRequest("p1", "exec", "Run commands", "clean", List("command 1: rm -rf build"), None))
      s.shows("rm -rf build")
      s.shows("Allow once")
      s.terminal.send("1")
      assertEquals(s.server.next[M.PermissionResponse], M.PermissionResponse("p1", "allow_once"))
      s.server.emit(PermissionRequest("p2", "exec", "Run commands", "again", List("command 1: ls"), None))
      s.shows("command 1: ls")
      s.terminal.send("\u001b")
      assertEquals(s.server.next[M.PermissionResponse], M.PermissionResponse("p2", "deny"))
      s.endTurn(id)

  test("a withdrawn question closes without an answer, and one withdrawn before its turn is never shown"):
    session(): s =>
      val id = s.turn("go")
      s.server.emit(AskRequest("q1", "First?", List("a", "b"), multiple = false))
      s.server.emit(AskRequest("q2", "Second?", List("a", "b"), multiple = false))
      s.shows("First?")
      s.server.emit(PromptCancelled(List("q1", "q2"), "cancelled"), AskRequest("q3", "Third?", List("a", "b"), false))
      s.shows("Third?")
      s.terminal.send("2")
      assertEquals(s.server.next[M.AskResponse], M.AskResponse("q3", Some("b")))
      assert(!s.screen.contains("Second?"), s.screen)
      s.endTurn(id)

  test("a turn that starts by itself ends the read, and what was typed becomes its draft"):
    session(): s =>
      s.shows("Ctrl-D quit")
      s.terminal.send("half a")
      s.shows("half a")
      s.server.emit(TurnStart("[build finished]", "monitor"), MonitorMessage("[build finished]"))
      s.shows("[build finished]")
      s.terminal.send(" thought\r")
      assertEquals(s.server.next[M.Steer].text, "half a thought")
      s.server.emit(TurnEnd("finished", "finished", 0, 1.0, 0, Usage(), ContextInfo(1000)))

  test("menus, confirmations and secrets of a command are answered by id"):
    session(): s =>
      s.terminal.send("/config\r")
      val command = s.server.next[M.Command]
      assertEquals(command.line, "/config")
      s.server.emit(MenuRequest("m1", "Settings", List("one", "two", "three"), initial = 1))
      s.shows("Settings")
      s.terminal.send("\r")
      assertEquals(s.server.next[M.MenuResponse], M.MenuResponse("m1", Some(List(1))))
      s.server.emit(MenuRequest("m2", "Models", List("one", "two"), multiple = true, checked = List(0)))
      s.shows("Models")
      s.terminal.send("\u001b")
      assertEquals(s.server.next[M.MenuResponse], M.MenuResponse("m2", None))
      s.server.emit(InputRequest("i1", "Paste the key", secret = true))
      s.shows("Paste the key")
      s.terminal.send("s3cret\r")
      assertEquals(s.server.next[M.InputResponse], M.InputResponse("i1", Some("s3cret")))
      assert(!s.screen.contains("s3cret"), "a secret is not echoed")
      s.server.emit(ConfirmRequest("c1", "Delete it?"))
      s.shows("Delete it?")
      s.terminal.send("\u001b")
      assertEquals(s.server.next[M.ConfirmResponse], M.ConfirmResponse("c1", yes = false))
      s.done(command.requestId)

  test("an untrusted project config is shown, and Enter alone does not trust it"):
    val s = Session(ClientOptions(), plain = false)
    try
      s.server.emit(TrustRequest(
        "t1",
        "project config",
        ".atc/config.json",
        changed = true,
        List(List(DiffSpan("plain", "commands: "), DiffSpan("added", "+ rm *\u001b[2J"))),
        Nil,
      ))
      s.shows("has changed since you trusted it")
      s.shows("+ rm *[2J")
      assert(!s.screen.contains("+ + rm"), s.screen)
      s.shows("Run without these grants")
      s.terminal.send("\r")
      assertEquals(s.server.next[M.TrustResponse].choice, "without")
      s.server.begin()
      s.terminal.send("exit\r")
      s.server.next[M.Quit]
      s.server.finish()
      s.join()
      assertEquals(s.code, Some(0))
    finally
      s.server.finish()
      s.terminal.end()
      s.join()

  test("/output, /todos and /help are answered here; other commands go to the server"):
    val todos = List(TodoItem("write tests", TodoItem.InProgress), TodoItem("ship", TodoItem.Pending))
    session(state = FakeServer.state.copy(todos = todos)): s =>
      s.terminal.send("/output\r")
      s.shows("No retained tool output.")
      s.terminal.send("/todos\r")
      s.shows("write tests")
      s.shows("ship")
      val id = s.turn("go")
      s.server.emit(ToolStart(1, "run_scala", "1 + 1", Nil), ToolEnd(1, success = true, 5, "val res0: Int = 2"))
      s.endTurn(id)
      s.shows("/output 1")
      s.awaitPrompt()
      s.clear()
      s.terminal.send("/output last\r")
      s.shows("val res0: Int = 2")
      s.terminal.send("/help\r")
      s.shows("Shortcuts:")
      assertEquals(s.server.pending, Nil)
      s.terminal.send("/status\r")
      s.done(s.server.next[M.Command].requestId)

  test("/cost and /perms draw the server's state, grants numbered as /perms revoke takes them"):
    val grants = List(
      GrantInfo(1, "command ./mill test", "command", "./mill test"),
      GrantInfo(2, "host example.com", "host", "example.com"),
    )
    session(state = FakeServer.state.copy(sessionGrants = grants)): s =>
      s.server.emit(OpenPanel("permissions"))
      s.shows("Session grants (2)")
      val rows = s.screen.linesIterator.toList
      for (number, target) <- List(1 -> "./mill test", 2 -> "example.com") do
        assert(rows.exists(row => row.contains(s"$number.") && row.contains(target)), s.screen)
      s.server.emit(OpenPanel("cost"))
      s.shows("Usage & Context")

  test("staged images go with the next message, up to the server's limit"):
    session(): s =>
      def loaded(name: String) = ImageInfo(name, "image/png", 4, 3, 100, "data:image/png;base64,AAAA")
      s.terminal.send("/image a.png\r")
      val load = s.server.next[M.LoadImages]
      assertEquals(load.paths, List("a.png"))
      s.server.emit(ImagesLoaded(load.requestId, List(loaded("a.png"))))
      s.shows("Attached #1: a.png (image/png, 4x3, 100 B)")
      // A classified file needs the user's word, and is read only then.
      s.terminal.send("/image secret.png\r")
      val asked = s.server.next[M.LoadImages]
      assert(!asked.allowClassified)
      s.server.emit(ImagesLoaded(asked.requestId, classified = List("secret.png")))
      s.shows("marked classified by ATC policy")
      s.terminal.send("\u001b")
      s.shows("Cancelled attaching 'secret.png'")
      assertEquals(s.server.pending, Nil)
      s.terminal.send("/image b.png\r")
      s.server.emit(ImagesLoaded(s.server.next[M.LoadImages].requestId, List(loaded("b.png"), loaded("c.png"))))
      s.shows("At most 2 images")
      s.shows("[2 images]")
      s.terminal.send("/image rm 1\r")
      s.shows("Removed image #1: a.png")
      s.terminal.send("compare\r")
      val prompt = s.server.next[M.Prompt]
      assertEquals(prompt.images.map(_.flatMap(_.label)), Some(List("b.png")))
      s.server.emit(TurnStart("compare", "user"))
      s.endTurn(prompt.requestId)

  test("a resumed conversation is drawn, and a new session forgets the old one's output"):
    session(): s =>
      s.server.emit(HistoryRestored(
        "echo",
        List(
          RestoredMessage("user", Some("earlier question")),
          RestoredMessage("assistant", Some("earlier **answer**"))
        ),
      ))
      s.shows("> earlier question")
      s.shows("earlier answer")
      s.server.emit(SessionCleared())
      s.terminal.send("/output\r")
      s.shows("No retained tool output.")

  test("Ctrl-D leaves: the server is asked to quit and gives the exit code"):
    session(): s =>
      s.shows("Ctrl-D quit")
      s.terminal.send("\u0004")
      s.server.next[M.Quit]
      s.server.emit(Info("Session saved."))
      s.server.finish(0)
      s.join()
      s.shows("Session saved.")
      assertEquals(s.code, Some(0))

  test("a server that stops by itself is reported with its last words, and never as success"):
    session(): s =>
      s.shows("Ctrl-D quit")
      s.server.finish(0)
      s.join()
      s.shows("The agent server stopped unexpectedly (exit code 0).")
      s.shows("OutOfMemoryError")
      assertEquals(s.code, Some(1))

  test("Ctrl-C while the server starts stops it"):
    val s = Session(ClientOptions(), plain = false)
    try
      s.terminal.send("\u0003")
      TuiHelpers.eventually("the end of the server")(s.server.destroyed)
      s.join()
      assertEquals(s.code, Some(130))
    finally
      s.server.finish()
      s.terminal.end()
      s.join()

  test("a scripted run writes the answer to its own stream, and exits with the server's code"):
    val s = Session(ClientOptions(prompt = true), plain = true)
    try
      s.server.emit(Ready(1, "1.2.3", "/work/project", FakeServer.state, Nil, Nil, ImageLimits(2, 1000, 2000)))
      s.server.emit(TurnStart("go", "user"), Delta("The answer.\n"), AssistantEnd(), Error("the model failed"))
      s.server.emit(TurnEnd("failed", "failed", 1, 1.0, 0, Usage(), ContextInfo(1000)))
      s.server.finish(1)
      s.join()
      assertEquals(s.answer.toString(UTF_8), "The answer.\n")
      assert(s.screen.contains("the model failed") && !s.screen.contains("The answer."), s.screen)
      assertEquals(s.code, Some(1))
    finally
      s.server.finish(1)
      s.terminal.end()
      s.join()

  test("a monitor turn starting while Tab completion is pending does not deadlock"):
    session(): s =>
      s.shows("Ctrl-D quit")
      s.terminal.send("/model \t")
      val req = s.server.next[M.Complete]
      // Server emits a monitor turn before answering Completions: client must release prompt cleanly.
      s.server.emit(TurnStart("[monitor]", "monitor"), MonitorMessage("build done"))
      s.shows("build done")
      s.server.emit(
        Completions(req.requestId, List("echo")),
        TurnEnd("finished", "finished", 0, 1.0, 0, Usage(), ContextInfo(1000))
      )
      s.awaitPrompt()
      s.terminal.send("echo\r")
      val cmd = s.server.next[M.Command]
      assertEquals(cmd.line, "/model echo")
      s.done(cmd.requestId)

  test("classified /image confirmation still prompts after a previous popup was withdrawn"):
    session(): s =>
      val id = s.turn("go")
      s.server.emit(AskRequest("q1", "Withdraw me?", List("a", "b"), multiple = false))
      s.shows("Withdraw me?")
      s.server.emit(PromptCancelled(List("q1"), "cancelled"))
      s.endTurn(id)
      s.awaitPrompt()
      // Now request a classified image: confirmation must wait for user input instead of self-cancelling.
      s.terminal.send("/image secret.png\r")
      val first = s.server.next[M.LoadImages]
      s.server.emit(ImagesLoaded(first.requestId, classified = List("secret.png")))
      s.shows("Attach to send to the main model anyway?")
      s.terminal.send("1")
      val second = s.server.next[M.LoadImages]
      assert(second.allowClassified, "expected user confirmation to re-request with allowClassified=true")
      val img = ImageInfo("secret.png", "image/png", 2, 2, 50, "data:image/png;base64,AAAA")
      s.server.emit(ImagesLoaded(second.requestId, List(img)))
      s.shows("Attached #1: secret.png")

  test("without a terminal, lines are prompts, and monitors are held while one is read"):
    session(plain = true): s =>
      s.server.next[M.HoldMonitors]
      val id = s.turn("one")
      s.server.emit(AskRequest("q1", "Which?", List("a", "b"), multiple = false))
      s.shows("Which?")
      s.terminal.send("b\n")
      assertEquals(s.server.next[M.AskResponse].answer, Some("b"))
      s.endTurn(id)
      s.server.next[M.HoldMonitors]

  test("auto-reject state shows in banner and prompt, and timed permission prompts reply with timed_out"):
    session(state = FakeServer.state.copy(autoRejectSeconds = Some(30))): s =>
      s.shows("unanswered requests auto-rejected after 30 s (/auto-reject)")
      s.shows("auto-reject:30s > ")
      val id = s.turn("run")
      s.server.emit(
        PermissionRequest(
          id = "p1",
          kind = "exec",
          title = "Run commands",
          reason = "check",
          details = List("reason:    check", "command 1: echo hi"),
          saveTarget = None,
          timeoutSeconds = Some(1),
        )
      )
      val reply = s.server.next[M.PermissionResponse]
      assertEquals(reply, M.PermissionResponse("p1", "timed_out", None))
      s.shows("auto-rejected: no answer within 1 s")
      s.endTurn(id)
