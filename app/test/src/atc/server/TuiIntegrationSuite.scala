package atc.server

import atc.{Cli, InProcessServer, TestEnv, TestHelpers}
import atc.client.{AgentProcess, ClientOptions, Launch}
import atc.ui.VirtualTerminal

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger

/** Cross-platform (Linux, macOS, Windows) end-to-end integration tests wiring the real
  * [[Launch]] + [[atc.ui.Tui]] + [[atc.client.TerminalClient]] + [[InProcessServer]] +
  * [[AgentServer]] stack onto a 2D [[VirtualTerminal]]. */
class TuiIntegrationSuite extends munit.FunSuite, ServerFixture:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  private def makeGlobalEchoConfig(): Path =
    val home = TestEnv.tempDir("atc-tui-int-home").toRealPath().nn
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
    globalDir

  private def runInProcess(
    args: Cli.Args,
    globalDir: Path,
    streams: Launch.Streams,
  ): Int =
    val options = ClientOptions(prompt = args.prompt.isDefined, images = args.images.map(_.toString))
    Launch.run(options, streams): kind =>
      val client = if kind == AgentProcess.Menus then Cli.Client.Menus else Cli.Client.Plain
      InProcessServer((in, out) => AgentServer(args.copy(server = true, client = client), in, out, globalDir).run())

  private def atPrompt(term: VirtualTerminal): Boolean =
    term.bottomRow.contains("echo") && term.row(term.cursor._1).startsWith(">")

  private def waitFor(term: VirtualTerminal, what: String, timeoutMs: Long = 30000L)(cond: => Boolean)(using
    munit.Location
  ): Unit =
    try TestHelpers.eventually(what, timeoutMs = timeoutMs)(cond)
    catch
      case e: munit.FailException =>
        fail(s"timed out waiting for $what\nScreen:\n${term.renderScreen}\nAll:\n${term.allLines.mkString("\n")}", e)

  test("interactive in-process session: REPL turns, menus, permission prompt + resize, and Ctrl-D exit"):
    val globalDir = makeGlobalEchoConfig()
    val project = TestEnv.tempDir("atc-tui-int-proj").toRealPath().nn
    // An empty project config suppresses the starter-config wizard while leaving writes ungranted.
    Files.createDirectories(project.resolve(".atc"))
    Files.writeString(project.resolve(".atc/config.json"), "{}\n")
    val term = VirtualTerminal.open(width = 86, height = 22, reflows = true)
    val exitCode = AtomicInteger(-1)
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = ByteArrayOutputStream(),
      err = ByteArrayOutputStream(),
      inIsTerminal = true,
      interactive = () => Some(term),
    )
    val clientThread = Thread(() => exitCode.set(runInProcess(Cli.Args(cwd = project), globalDir, streams)))
    clientThread.setDaemon(true)
    clientThread.start()

    try
      // 1. Startup banner, pinned footer, and prompt.
      waitFor(term, "startup prompt"):
        term.allLines.exists(_.contains("ATC ")) && atPrompt(term)
      assertEquals(term.scrollRegion, (1, 21))

      // 2. First Scala REPL turn + persistent REPL state on second turn.
      term.send("run: 1 + 1\r")
      waitFor(term, "first REPL result"):
        term.allLines.exists(_.contains("val res0: Int = 2")) &&
        term.allLines.count(_.contains("finished in")) >= 1 &&
        atPrompt(term)
      assert(term.bottomRow.contains("echo"), term.renderScreen)

      term.send("run: res0 + 40\r")
      waitFor(term, "second REPL result"):
        term.allLines.exists(_.contains("val res1: Int = 42")) &&
        term.allLines.count(_.contains("finished in")) >= 2 &&
        atPrompt(term)

      // 3. Local TUI commands (/output, /cost, /perms) and server menu (/config -> Esc).
      term.send("/output 1\r")
      waitFor(term, "/output 1")(term.allLines.exists(_.contains("/output 1")) && atPrompt(term))
      term.send("/cost\r")
      waitFor(term, "/cost")(term.allLines.exists(_.contains("Usage & Context")) && atPrompt(term))
      term.send("/perms\r")
      waitFor(term, "/perms")(term.allLines.exists(_.contains("Permissions")) && atPrompt(term))

      term.send("/config\r")
      waitFor(term, "/config menu")(term.screenRows.exists(_.contains("Settings")) &&
        term.bottomRow.contains("Arrows move"))
      term.send("\u001b") // close settings menu
      waitFor(term, "prompt after /config")(!term.screenRows.exists(_.contains("Settings")) && atPrompt(term))

      // 4. Real permission prompt (ungranted project write) + live narrowing resize.
      term.send("""run: requestFiles("blocked.txt", Access.Write, "save file") { write("blocked.txt", "nope") }""" +
        "\r")
      waitFor(term, "permission menu"):
        term.screenRows.exists(_.contains("Permission request")) &&
        term.screenRows.exists(_.contains("Allow once"))
      term.resize(40, 16)
      waitFor(term, "narrowed permission menu"):
        term.rows == 16 && term.scrollRegion == (1, 15) &&
        term.screenRows.exists(r => r.contains("3. Always allow") && r.endsWith("…"))
      assertEquals(term.screenRows.count(_.contains("4. Deny")), 1, term.renderScreen)
      assert(term.bottomRow.contains("Arrows move"), term.renderScreen)
      term.send("\u001b") // deny via Esc
      waitFor(term, "permission denied turn finished"):
        term.allLines.count(_.contains("finished in")) >= 3 && atPrompt(term)
      assert(!Files.exists(project.resolve("blocked.txt")), "denied write must not create file")

      // 5. Graceful exit on Ctrl-D.
      term.send("\u0004")
      clientThread.join(15000)
      assert(!clientThread.isAlive, "in-process client thread did not exit on Ctrl-D")
      assertEquals(exitCode.get(), 0)
      assert(term.closed)
    finally
      term.end()
      clientThread.join(5000)

  test("untrusted project config shows trust prompt through real AgentServer and honors default without-grants"):
    val globalDir = makeGlobalEchoConfig()
    val project = TestEnv.tempDir("atc-tui-int-trust").toRealPath().nn
    val dotAtc = project.resolve(".atc").nn
    Files.createDirectories(dotAtc)
    Files.writeString(dotAtc.resolve("config.json"), """{ "commands": ["echo trusted-grant"] }""")

    val term = VirtualTerminal.open(width = 84, height = 22)
    val exitCode = AtomicInteger(-1)
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = ByteArrayOutputStream(),
      err = ByteArrayOutputStream(),
      inIsTerminal = true,
      interactive = () => Some(term),
    )
    val clientThread = Thread(() => exitCode.set(runInProcess(Cli.Args(cwd = project), globalDir, streams)))
    clientThread.setDaemon(true)
    clientThread.start()

    try
      waitFor(term, "trust prompt"):
        term.screenRows.exists(_.contains("Run without these grants")) &&
        term.allLines.exists(_.contains("echo trusted-grant"))
      // Wait briefly past ListMenu's EnterDelayNanos guard before pressing Enter.
      Thread.sleep(350)
      term.send("\r")
      waitFor(term, "session started after trust choice")(
        term.allLines.exists(_.contains("ATC ")) && term.screenRows.exists(_.startsWith(">"))
      )
      term.send("\u0004")
      clientThread.join(15000)
      assert(!clientThread.isAlive)
      assertEquals(exitCode.get(), 0)
    finally
      term.end()
      clientThread.join(5000)

  test("-p scripted run via Launch + InProcessServer splits stdout answer from stderr UI"):
    val (project, globalDir) = setupEchoProject()
    val out = ByteArrayOutputStream()
    val err = ByteArrayOutputStream()
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = out,
      err = err,
      inIsTerminal = false,
      interactive = () => fail("interactive terminal must not be opened for -p"),
    )
    val code = runInProcess(Cli.Args(cwd = project, prompt = Some("run: 6 * 7")), globalDir, streams)
    assertEquals(code, 0)
    val stdout = out.toString(UTF_8)
    val stderr = err.toString(UTF_8)
    assert(stdout.contains("val res0: Int = 42"), stdout)
    assert(!stdout.contains("\u001b["), stdout)
    assert(stderr.contains("run_scala"), stderr)
