package atc.host

import atc.{TextFiles, Threads}
import atc.lib.ProcessResult
import atc.platform.WindowsExecutable

import java.io.{IOException, InputStream}
import java.nio.charset.StandardCharsets
import java.util.concurrent.{ConcurrentHashMap, CountDownLatch, TimeUnit}
import java.util.regex.Pattern
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Running external processes with bounded, deadlock-free output capture. */
object Processes:
  private val MaxStreamChars = 8 * 1024 * 1024
  /** A command still running after this long has its output shown live from then on. */
  val LiveAfterMs = 1000L
  /** How much of a command's early output is kept to show when it goes live (the tail). */
  private val LiveBacklogChars = 64 * 1024
  /** How much of each stream a timeout error quotes. */
  private val TimeoutTailChars = 2000

  /** Where a long-running command's output is shown as it comes: `begin` once,
    * [[LiveAfterMs]] after the start when the command is still running, then
    * `output` for what it produced so far and for every chunk after that, from
    * the draining threads. A quick command is never shown this way. */
  trait LiveOutput:
    def begin(): Unit
    def output(text: String): Unit

  /** The gate between the draining threads and the live view: text is held
    * back until `goLive()` (keeping at most the last [[LiveBacklogChars]]),
    * then passed straight on. */
  private final class LiveGate(view: LiveOutput):
    private var live = false
    private var closed = false
    private val backlog = StringBuilder()
    def feed(text: String): Unit = synchronized:
      if !closed then
        if live then view.output(text)
        else
          backlog.append(text)
          if backlog.length > LiveBacklogChars then backlog.delete(0, backlog.length - LiveBacklogChars)
    def goLive(): Unit = synchronized:
      if !closed && !live then
        live = true
        view.begin()
        if backlog.nonEmpty then view.output(backlog.toString)
        backlog.clear()
    def close(): Unit = synchronized:
      closed = true
      backlog.clear()

  /** A started pipeline: its stages, the stdout of the last and the stderr of
    * every stage draining into bounded buffers, optionally a live view, and a
    * watcher that reports the exit. Both a foreground `exec` (start, wait,
    * result) and a background `spawn` (talk to it, read as it goes) are built on it. */
  final class ManagedProcess private (
    procs: List[java.lang.Process],
    stageLines: List[String],
    val line: String,
    private val stdoutBuf: OutputBuffer,
    private val stderrBufs: List[OutputBuffer],
    gate: Option[LiveGate],
  ):
    private val stdin = procs.head.getOutputStream.nn
    @volatile private var drains: List[Thread] = Nil
    @volatile private var stdinClosed = false
    /** Released once the input given at the start is written, so later input comes after it. */
    private val fed = CountDownLatch(1)

    def isAlive: Boolean = procs.exists(_.isAlive)
    /** Pipefail-style: the rightmost non-zero code, else 0; `None` while running. */
    def exitCode: Option[Int] =
      if isAlive then None else Some(procs.map(_.exitValue()).reverse.find(_ != 0).getOrElse(0))

    def send(text: String): Unit =
      fed.await()
      write(text)

    private def write(text: String): Unit = synchronized:
      if stdinClosed then throw RuntimeException(s"the stdin of '$line' is closed")
      try
        stdin.write(text.getBytes(StandardCharsets.UTF_8))
        stdin.flush()
      catch
        case e: IOException =>
          throw RuntimeException(
            s"could not write to '$line' (exited? ${exitCode.fold("no")(c => s"yes, code $c")}): ${e.getMessage}"
          )
    def closeStdin(): Unit =
      fed.await()
      closeInput()

    private def closeInput(): Unit = synchronized:
      if !stdinClosed then
        stdinClosed = true
        try stdin.close()
        catch case _: IOException => ()

    /** Consume and return unread stdout, or `""` when empty. */
    def read(): String = stdoutBuf.take()
    /** Consume and return unread stderr across all stages, labeled per stage in multi-stage pipelines. */
    def readErr(): String = labeled(stderrBufs.map(_.take()))
    private def labeled(texts: List[String]): String =
      if texts.lengthIs == 1 then texts.head
      else
        stageLines.zip(texts).zipWithIndex.collect {
          case ((stageLine, text), index) if text.nonEmpty =>
            s"[stage ${index + 1}: $stageLine]\n" + (if text.endsWith("\n") then text else text + "\n")
        }.mkString

    /** Wait until `regex` matches unread stdout (consuming and returning everything
      * through the match), the process exits without matching, or `timeoutMs` elapses.
      * Process exit or timeout throws `RuntimeException` including received output,
      * which remains unread for subsequent [[read]] calls. */
    def readUntil(regex: String, timeoutMs: Long): String =
      val pattern = Pattern.compile(regex)
      val started = System.nanoTime()
      def tryMatch(): Option[String] = stdoutBuf.consumeThrough(pattern)
      var found = tryMatch()
      while found.isEmpty do
        if !isAlive then
          drains.headOption.foreach(_.join(500)) // let the last stdout chunks land
          found = tryMatch()
          if found.isEmpty then
            throw RuntimeException(
              s"'$line' exited with code ${exitCode.getOrElse(-1)} before '$regex' matched; unread output:\n${TextFiles.takeRightChars(stdoutBuf.peek, TimeoutTailChars)}"
            )
        else
          val remaining = timeoutMs - (System.nanoTime() - started) / 1_000_000L
          if remaining <= 0 then
            throw RuntimeException(
              s"timed out after ${timeoutMs}ms waiting for '$regex' from '$line'; output so far (still unread):\n${TextFiles.takeRightChars(stdoutBuf.peek, TimeoutTailChars)}"
            )
          found = stdoutBuf.awaitMatch(pattern, remaining) // InterruptedException propagates (Ctrl-C)
      found.get

    /** Wait (at most `timeoutMs`) for every stage to exit; whether they did. */
    def awaitExit(timeoutMs: Long): Boolean =
      val started = System.nanoTime()
      procs.foreach: process =>
        val remaining = math.max(0L, timeoutMs - (System.nanoTime() - started) / 1_000_000L)
        if process.isAlive then process.waitFor(remaining, TimeUnit.MILLISECONDS)
      !isAlive

    /** Let the drains deliver the last chunks; then everything unread, consumed. */
    def result(): ProcessResult =
      drains.foreach(_.join(5000))
      ProcessResult(
        exitCode.getOrElse(-1),
        stdoutBuf.take() + stdoutBuf.marker,
        labeled(stderrBufs.map(buffer => buffer.take() + buffer.marker)),
      )

    /** The last part of each stream, unread text included, for an error message. */
    def tails: (String, String) =
      (
        TextFiles.takeRightChars(stdoutBuf.peek, TimeoutTailChars),
        TextFiles.takeRightChars(stderrBufs.map(_.peek).mkString, TimeoutTailChars),
      )

    def goLive(): Unit = gate.foreach(_.goLive())
    def closeLive(): Unit = gate.foreach(_.close())

    private def descendants(): List[ProcessHandle] =
      procs.flatMap(process => Using.resource(process.descendants().nn)(_.iterator().nn.asScala.toList)).distinct

    /** Terminate every descendant and pipeline stage, give them a moment, then
      * force what is left. Wrapper scripts on Windows commonly start the real
      * server as a child; killing only cmd/npm/gradlew would leak that server. */
    def kill(): Unit =
      val children = descendants()
      children.reverse.foreach(_.destroy())
      procs.foreach(_.destroy())
      // Kept below ReplSession's 2000ms stop grace so a timed-out/interrupted worker
      // finishes killing its child process before the caller gives up joining it.
      val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(1000)
      var interrupted = false
      while !interrupted && (procs.exists(_.isAlive) || children.exists(_.isAlive)) &&
        System.nanoTime() - deadline < 0
      do
        try Thread.sleep(20)
        catch case _: InterruptedException => interrupted = true
      val remaining = (children ++ descendants()).distinct
      remaining.reverse.filter(_.isAlive).foreach(_.destroyForcibly())
      procs.filter(_.isAlive).foreach(_.destroyForcibly())
      if interrupted then Thread.currentThread().interrupt()
      ManagedProcess.live.remove(this)
      ()

  object ManagedProcess:
    /** Every started, not yet exited process tree of this JVM: killed at
      * shutdown so an agent's dev server cannot outlive atc. */
    private val live = ConcurrentHashMap.newKeySet[ManagedProcess]().nn
    java.lang.Runtime.getRuntime.nn.addShutdownHook(Thread(() =>
      live.forEach: process =>
        try process.kill()
        catch case NonFatal(_) => ()
    ))

    /** Start the stages (one `ProcessBuilder` each; the caller may already have
      * redirected the first's input / the last's output to files), feed `stdin`
      * to the first and close it if `closeStdinAfter` (a foreground command gets
      * EOF at once, a spawned one keeps its stdin open for `send`), drain the
      * streams into buffers, and watch for the exit. */
    def start(
      pbs: List[ProcessBuilder],
      stageLines: List[String],
      line: String,
      stdin: String,
      closeStdinAfter: Boolean,
      live: Option[LiveOutput],
      keepHead: Boolean,
      onExit: Int => Unit,
    ): ManagedProcess =
      // Enforce strict Windows quoting at the actual launch boundary too:
      // callers of this low-level API may supply ProcessBuilders directly.
      WindowsExecutable.configureProcessRuntime()
      val procs: List[java.lang.Process] =
        if pbs.lengthIs == 1 then List(pbs.head.start().nn)
        else ProcessBuilder.startPipeline(pbs.asJava).nn.asScala.toList
      val gate = live.map(LiveGate(_))
      val m = ManagedProcess(
        procs,
        stageLines,
        line,
        OutputBuffer(MaxStreamChars, keepHead),
        procs.map(_ => OutputBuffer(MaxStreamChars, keepHead)),
        gate
      )
      // stdin: written on its own thread (a large input would deadlock against the drains).
      if stdin.isEmpty then
        m.fed.countDown()
        if closeStdinAfter then m.closeInput()
      else
        started("atc-process-stdin"): () =>
          try m.write(stdin)
          catch case _: RuntimeException => ()
          finally
            m.fed.countDown()
            if closeStdinAfter then m.closeInput()
      def drainer(stream: InputStream, into: OutputBuffer): Thread =
        started("atc-process-output"): () =>
          val text = TextSink: decoded =>
            into.append(decoded)
            try gate.foreach(_.feed(decoded))
            catch case NonFatal(_) => ()
          val bytes = new Array[Byte](8192)
          try
            var count = stream.read(bytes)
            while count >= 0 do
              text.write(bytes, 0, count)
              count = stream.read(bytes)
          catch case _: IOException => ()
          finally
            text.finish()
            try stream.close()
            catch case _: IOException => ()
      m.drains = drainer(procs.last.getInputStream.nn, m.stdoutBuf) ::
        procs.zip(m.stderrBufs).map((process, buffer) => drainer(process.getErrorStream.nn, buffer))
      ManagedProcess.live.add(m)
      started("atc-process-exit"): () =>
        procs.foreach: process =>
          try process.waitFor()
          catch case _: InterruptedException => ()
        m.drains.foreach(_.join(5000))
        m.stdoutBuf.end() // wakes a `readUntil` that is waiting for output that will never come
        ManagedProcess.live.remove(m)
        onExit(m.exitCode.getOrElse(-1))
      m

    /** A started daemon thread named `name` running `body`. */
    private def started(name: String)(body: Runnable): Thread =
      val thread = Threads.daemon(name)(body)
      thread.start()
      thread

  /** Run a pipeline to completion: start the stages (see [[ManagedProcess.start]]),
    * feed `stdin` to the first and close it, wait at most `timeoutMs` for every
    * stage (switching the live view on after [[LiveAfterMs]]), kill them all on a
    * timeout (the error quotes the output so far), and return the last stage's
    * stdout, every stage's stderr (labeled when there are several), and the
    * pipefail-style exit code. */
  def run(
    pbs: List[ProcessBuilder],
    stageLines: List[String],
    name: String,
    timeoutMs: Long,
    live: Option[LiveOutput],
    stdin: String,
  ): ProcessResult =
    val m = ManagedProcess.start(pbs, stageLines, name, stdin, closeStdinAfter = true, live, keepHead = true, _ => ())
    var completed = false
    try
      val firstWait = math.min(LiveAfterMs, timeoutMs)
      if !m.awaitExit(firstWait) then
        val remaining = timeoutMs - firstWait
        if remaining > 0 then m.goLive()
        if remaining <= 0 || !m.awaitExit(remaining) then
          val (out, err) = m.tails
          val stderr = if err.isEmpty then "" else s"\n[stderr]\n$err"
          throw RuntimeException(
            s"Process '$name' timed out after ${timeoutMs}ms (raise it with ExecOptions(timeoutMs = ...)); output so far:\n$out$stderr"
          )
      val res = m.result()
      completed = true
      res
    finally
      m.closeLive()
      if !completed then m.kill()
