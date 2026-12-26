package atc.server

import atc.{Cli, SessionCore, TestEnv, TestPipe}

import java.io.{ByteArrayOutputStream, OutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.util.control.NonFatal

/** Runs an [[AgentServer]] in the test process, driven as a client drives it. */
private[server] trait ServerFixture extends munit.Assertions:
  /** Drives an in-process [[AgentServer]] over thread-safe UTF-8 JSONL streams. */
  protected final class ServerHarness(args: Cli.Args, globalDir: Path):
    private val clientToServer = TestPipe()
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
        if line.nonEmpty then
          events.offer(ujson.read(line).obj)
          ()

    @volatile var exitCode: Option[Int] = None
    @volatile var failure: Option[Throwable] = None

    private val serverThread = Thread(() =>
      try
        val ps = PrintStream(eventOut, true, UTF_8)
        exitCode = Some(AgentServer(args, clientToServer.in, ps, globalDir).run())
      catch
        case SessionCore.Exit(code) => exitCode = Some(code)
        case NonFatal(e) => failure = Some(e)
    )
    serverThread.setDaemon(true)
    serverThread.start()

    def send(obj: ujson.Obj): Unit = clientToServer.writeLine(ujson.write(obj))

    def nextEvent(timeoutSec: Long = 20): ujson.Obj =
      val ev = events.poll(timeoutSec, TimeUnit.SECONDS)
      assert(ev != null, s"Timed out waiting for an event (failure=$failure)")
      ev.nn

    def collectUntil(predicate: ujson.Obj => Boolean, timeoutSec: Long = 120): List[ujson.Obj] =
      val buf = scala.collection.mutable.ListBuffer[ujson.Obj]()
      val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(timeoutSec)
      var matched = false
      while !matched do
        val remainingMs = TimeUnit.NANOSECONDS.toMillis(deadline - System.nanoTime())
        assert(
          remainingMs > 0,
          s"Timed out waiting for matching event. Collected so far: ${buf.map(_("type").str)}",
        )
        val ev = events.poll(remainingMs, TimeUnit.MILLISECONDS)
        assert(ev != null, s"Timed out waiting for matching event. Collected so far: ${buf.map(_("type").str)}")
        val obj = ev.nn
        buf += obj
        if predicate(obj) then matched = true
      buf.toList

    /** Wait for a server that exits on its own. */
    def awaitExit(): Unit =
      serverThread.join(30000)
      assert(!serverThread.isAlive, "the server is still running")
      failure.foreach(throw _)

    def close(expectExitCode: Option[Int] = Some(0)): Unit =
      try send(ujson.Obj("type" -> "quit"))
      catch case NonFatal(_) => ()
      clientToServer.close()
      serverThread.join(10000)
      assert(!serverThread.isAlive, "AgentServer thread did not exit within 10 seconds")
      failure.foreach(throw _)
      expectExitCode.foreach(expected => assertEquals(exitCode, Some(expected), "Unexpected AgentServer exit code"))

    def closeEofOnly(): Unit =
      clientToServer.close()
      serverThread.join(10000)
      assert(!serverThread.isAlive, "AgentServer thread did not exit on stdin EOF")
      failure.foreach(throw _)
      assertEquals(exitCode, Some(0), "Expected clean exit code 0 on stdin EOF")

  protected def setupEchoProject(extraProjectConfig: String = ""): (Path, Path) =
    val home = TestEnv.tempDir("atc-server-home").toRealPath().nn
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
    val project = TestEnv.tempDir("atc-server-proj").toRealPath().nn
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
