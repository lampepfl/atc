package atc.client

import atc.protocol.{ContextInfo, ImageLimits, ServerEvent, Usage}
import atc.ui.{TestTerminal, VirtualTerminal}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8

/** Unit tests for [[Launch.run]]: interactive vs non-TTY fallback, `-p` stream split,
  * sanitized startup errors, and resource cleanup. */
class LaunchSuite extends munit.FunSuite:
  import ServerEvent.*

  private def scriptedServer(exit: Int = 0, events: ServerEvent*): FakeServer =
    val server = FakeServer()
    server.emit(Ready(1, "1.0.0", "/work", FakeServer.state, Nil, Nil, ImageLimits(2, 1000, 2000)))
    server.emit(events*)
    server.finish(exit)
    server

  test("interactive launch passes Menus kind to server and closes terminal on exit"):
    var seenKind = ""
    val term = VirtualTerminal.open()
    val server = FakeServer()
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = ByteArrayOutputStream(),
      err = ByteArrayOutputStream(),
      inIsTerminal = true,
      interactive = () => Some(term),
    )
    val responder = atc.ui.Background.start("launch-interactive"):
      server.begin()
      atc.TuiHelpers.eventually("prompt visible")(term.screenRows.exists(_.startsWith(">")))
      term.send("\u0004")
      server.next[atc.protocol.ClientMessage.Quit]
      server.finish(0)
    val code = Launch.run(ClientOptions(), streams): kind =>
      seenKind = kind
      server
    responder.join(5000)
    assertEquals(seenKind, AgentProcess.Menus)
    assertEquals(code, 0)
    assert(term.closed)

  test("non-TTY fallback uses PlainTerminal and Plain server kind"):
    var seenKind = ""
    val out = ByteArrayOutputStream()
    val err = ByteArrayOutputStream()
    val server = FakeServer()
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = out,
      err = err,
      inIsTerminal = false,
      interactive = () => None,
    )
    val responder = atc.ui.Background.start("launch-plain"):
      server.begin()
      server.next[atc.protocol.ClientMessage.Quit]
      server.finish(0)
    val code = Launch.run(ClientOptions(), streams): kind =>
      seenKind = kind
      server
    responder.join(5000)
    assertEquals(seenKind, AgentProcess.Plain)
    assertEquals(code, 0)
    assert(out.toString(UTF_8).contains("ATC 1.0.0") || out.toString(UTF_8).contains("ATC 1.2.3"))

  test("-p scripted run never opens interactive terminal and splits answer (stdout) from UI (stderr)"):
    var interactiveCalled = false
    val out = ByteArrayOutputStream()
    val err = ByteArrayOutputStream()
    val server = scriptedServer(
      exit = 0,
      TurnStart("hi", "user"),
      Delta("Final answer.\n"),
      AssistantEnd(),
      Info("diagnostic note"),
      TurnEnd("finished", "finished", 0, 0.5, 0, Usage(), ContextInfo(100)),
    )
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = out,
      err = err,
      inIsTerminal = true,
      interactive = () => { interactiveCalled = true; Some(TestTerminal()) },
    )
    var seenKind = ""
    val code = Launch.run(ClientOptions(prompt = true), streams): kind =>
      seenKind = kind
      server
    assertEquals(code, 0)
    assert(!interactiveCalled, "-p must not open an interactive terminal")
    assertEquals(seenKind, AgentProcess.Plain)
    assertEquals(out.toString(UTF_8), "Final answer.\n")
    assert(err.toString(UTF_8).contains("diagnostic note") && !err.toString(UTF_8).contains("Final answer."))

  test("startup exceptions are sanitized to stderr, return exit 1, and close the terminal"):
    val term = VirtualTerminal.open()
    val err = ByteArrayOutputStream()
    val streams = Launch.Streams(
      in = ByteArrayInputStream(Array.emptyByteArray),
      out = ByteArrayOutputStream(),
      err = err,
      inIsTerminal = true,
      interactive = () => Some(term),
    )
    val code = Launch.run(ClientOptions(), streams): _ =>
      throw RuntimeException("boom \u001b[31mevil")
    assertEquals(code, 1)
    assert(term.closed, "terminal must be closed even if connect throws")
    val msg = err.toString(UTF_8)
    assert(msg.contains("atc: boom [31mevil") && !msg.contains("\u001b"), msg)
