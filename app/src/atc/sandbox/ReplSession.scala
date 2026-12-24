package atc.sandbox

import atc.Threads
import atc.concurrent.Locks.withLock
import atc.host.{ClassifiedImpl, Host, MonitorRepl}
import atc.llm.ImageInput
import atc.perms.Mode
import atc.platform.Platform

import dotty.tools.repl.*
import dotty.tools.dotc.core.Contexts.{Context, ContextBase}
import dotty.tools.dotc.plugins.Plugin
import dotty.tools.dotc.reporting.Diagnostic

import java.io.{ByteArrayOutputStream, OutputStream, PrintStream}
import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.locks.ReentrantLock
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.util.control.NonFatal

object ReplSession:
  /** Drop the trace the REPL prints when the stop flag aborts the snippet (`ThreadDeath`
    * from the stop check, or the `ExceptionInInitializerError` it surfaces as in a
    * top-level definition): it is the last thing printed and says nothing to the model.
    * Only a trace that ends the output goes: the snippet may print such a line itself. */
  private[atc] def withoutStopTrace(output: String): String =
    if !output.contains("ThreadDeath") && !output.contains("ExceptionInInitializerError") then output
    else
      val lines = output.linesIterator.toVector
      val start = lines.lastIndexWhere: line =>
        line.startsWith("java.lang.ThreadDeath") || line.startsWith("java.lang.ExceptionInInitializerError")
      def traceLine(line: String) =
        val text = line.trim
        text.isEmpty || text.startsWith("at ") || text.startsWith("Caused by:") ||
        ExecutionResult.ElidedFrame.matches(text)
      if start < 0 || !lines.drop(start + 1).forall(traceLine) then output
      else lines.take(start).mkString("\n").stripTrailing()

  val MaxOutputBytes: Int = 4 * 1024 * 1024
  val TruncationMarker: String = "\n... [output truncated: exceeded 4 MiB capture limit]"

  /** Bounded capture buffer: retains at most `limit` bytes. It drops what a thread writes
    * while it runs code on classified data ([[ClassifiedImpl.running]]): the capture is
    * model-visible, and `System.out` and `System.err` point here during an evaluation. It
    * drops what a monitor's run writes too, which is no part of the evaluation. */
  final class BoundedOutputStream(limit: Int) extends OutputStream:
    private val lock = ReentrantLock()
    private val buffer = ByteArrayOutputStream(math.min(limit, 8192))
    private var isTruncated: Boolean = false

    def truncated: Boolean = lock.withLock(isTruncated)

    override def write(b: Int): Unit =
      if ClassifiedImpl.running || Host.inMonitor then ()
      else
        lock.withLock:
          if buffer.size() < limit then buffer.write(b)
          else isTruncated = true

    override def write(b: Array[Byte], off: Int, len: Int): Unit =
      if len <= 0 || ClassifiedImpl.running || Host.inMonitor then ()
      else
        lock.withLock:
          val room = limit - buffer.size()
          if room <= 0 then isTruncated = true
          else
            if len > room then isTruncated = true
            buffer.write(b, off, math.min(len, room))

    def resetCapture(): Unit = lock.withLock:
      buffer.reset()
      isTruncated = false

    def capturedString: String = lock.withLock(buffer.toString(StandardCharsets.UTF_8))

    def snapshot(): (String, Boolean) = lock.withLock((buffer.toString(StandardCharsets.UTF_8), isTruncated))

  private object OpenReplDriver:
    private val pendingPlugin = ThreadLocal[SandboxPlugin | Null]()

    private final class PluginContextBase(plugin: SandboxPlugin | Null) extends ContextBase(ReplSettings):
      override protected def loadRoughPluginsList(using Context): List[Plugin] =
        val base = super.loadRoughPluginsList
        if plugin != null then plugin :: base else base

    def createInitCtx(): Context =
      PluginContextBase(pendingPlugin.get()).initialCtx

    def apply(
      settings: Array[String],
      out: PrintStream,
      cl: Option[ClassLoader],
      maxEchoChars: Int,
      plugin: SandboxPlugin,
    ): OpenReplDriver =
      pendingPlugin.set(plugin)
      try new OpenReplDriver(settings, out, cl, maxEchoChars)
      finally pendingPlugin.remove()

  private final class OpenReplDriver(
    settings: Array[String],
    out: PrintStream,
    cl: Option[ClassLoader],
    maxEchoChars: Int,
  ) extends ReplDriver(settings, out, cl):
    override protected def initCtx: Context = OpenReplDriver.createInitCtx()

    // Replace the stock renderer before the first evaluation (it creates the REPL class loader lazily).
    private val capped = CappedRendering(cl, maxEchoChars)
    rendering = capped
    def runParseResult(res: ParseResult)(using State): State = runBody(interpret(res))
    /** Whether an evaluation threw an uncaught exception since the last reset. */
    def evaluationThrew: Boolean = capped.threw
    def resetEvaluationThrew(): Unit = capped.resetThrew()
    /** The loader of the REPL-defined classes (null before the first evaluation). */
    def replClassLoader: ClassLoader | Null = rendering.myClassLoader
    /** Raise or clear the stop flag checked by the instrumented REPL classes (loop back edges and
      * method entries throw `ThreadDeath` while it is set). */
    def setStopFlag(stop: Boolean): Unit =
      val loader = replClassLoader
      if loader != null then ReplBytecodeInstrumentation.setStopFlag(loader, stop)

  private def compilerArgs(classpath: String): Array[String] = Array(
    "-classpath",
    classpath,
    "-color:never",
    "-deprecation",
    "-feature",
    "-unchecked",
    "-Yexplicit-nulls",
    "-Wsafe-init",
    "-language:experimental.captureChecking",
    "-language:experimental.modularity",
    // Interrupt instrumentation makes loops in REPL-defined classes stoppable
    // (`local` would instrument nothing at all). Library classes are protected
    // from being re-defined by `Sandbox.SandboxLoader`, which hides their
    // bytecode resources from the REPL loader.
    "-Xrepl-interrupt-instrumentation:true",
    // Every top-level `val` bound to a Java-returning call (`s.replace(...)`)
    // would warn that it "exposes a flexible type": noise for agent code.
    "-Wconf:msg=exposes a flexible type:s",
    // A `return` inside a lambda is a deprecated non-local return: it throws a control
    // throwable through the code that called the lambda, which is easy to misuse.
    "-Wconf:msg=Non local returns are no longer supported:e",
  )

  /** Definitions in scope before any agent code runs, for `mode`.
    *
    * `object api` holds the host privately; the preamble publishes as implicit
    * values only the root view and the derived capabilities of the mode:
    *
    *  - full: `io: IOCap^` (the root itself) and `fs`/`ex`/`net` derived from it;
    *  - local: `io: IOCap^` (the root itself) and `fs`/`ex` derived from it,
    *    with no network capability;
    *  - isolate: writable `fs`, `ex`, and read-only `mem` inside a project copy;
    *  - read-only: `io: IOCap`, read-only `fs` and `mem`, and `ex: Exec^` for `execReadOnly`.
    *
    * The root records the capture hierarchy; it is not itself a factory. The
    * `Runtime` derivations create the capabilities, and agent code cannot call them, so
    * local mode cannot produce the omitted `net` from its full `io`.
    *
    * `atc.lib.Runtime.current`/`.rootIO` are `@rejectSafe`: the preamble is
    * compiled before the safe-mode import, agent code after it, so agent code
    * cannot name them (nor `api.host`, which is private).
    *
    * They are strict `implicit val`s, not givens. A given is a lazy val, and the
    * checker charges a closure that uses one with the whole line wrapper holding
    * it, which no capture set names: a callback typed `->{io}` could then use
    * none of them. A strict val is the path `wrapper.fs`, charged as `fs`, whose
    * type says what it captures. That relies on `Cap`'s update member: without
    * one the checker charged every use of `user` or `fs` as read-only, which a
    * pure `Classified.map` admits.
    *
    * The chunks are loaded as separate REPL rounds (`init`): the base
    * (`object api` and imports) first, then each capability in its own round, a
    * field of its own line wrapper. */
  def preambleChunks(mode: Mode): List[String] =
    val base =
      """|import language.experimental.captureChecking
         |import atc.lib.*
         |import caps.*
         |@assumeSafe object api:
         |  private val host: Interface = atc.lib.Runtime.current
         |  export host.*
         |import api.*""".stripMargin
    val capabilities = mode match
      case Mode.Full =>
        List(
          "@assumeSafe implicit val io: IOCap^ = atc.lib.Runtime.rootIO",
          "@assumeSafe implicit val user: UserIO^ = atc.lib.Runtime.rootUser",
          "@assumeSafe implicit val fs: FileSystem^{io} = atc.lib.Runtime.fileSystem",
          "@assumeSafe implicit val mem: Memory^{io} = atc.lib.Runtime.memory",
          "@assumeSafe implicit val ex: Exec^{io} = atc.lib.Runtime.processes",
          "@assumeSafe implicit val net: Network^{io} = atc.lib.Runtime.network",
        )
      case Mode.Local | Mode.Isolate =>
        List(
          "@assumeSafe implicit val io: IOCap^ = atc.lib.Runtime.rootIO",
          "@assumeSafe implicit val user: UserIO^ = atc.lib.Runtime.rootUser",
          "@assumeSafe implicit val fs: FileSystem^{io} = atc.lib.Runtime.fileSystem",
          if mode == Mode.Isolate then "@assumeSafe implicit val mem: Memory^{io.rd} = atc.lib.Runtime.readOnlyMemory"
          else "@assumeSafe implicit val mem: Memory^{io} = atc.lib.Runtime.memory",
          "@assumeSafe implicit val ex: Exec^{io} = atc.lib.Runtime.processes",
        )
      case Mode.ReadOnly =>
        List(
          "@assumeSafe implicit val io: IOCap = atc.lib.Runtime.rootIO",
          "@assumeSafe implicit val user: UserIO^ = atc.lib.Runtime.rootUser",
          "@assumeSafe implicit val fs: FileSystem^{io.rd} = atc.lib.Runtime.readOnlyFileSystem",
          "@assumeSafe implicit val ex: Exec^ = atc.lib.Runtime.readOnlyProcesses",
          "@assumeSafe implicit val mem: Memory^{io.rd} = atc.lib.Runtime.readOnlyMemory",
        )
    base :: capabilities

  private val SafeModeImport = "import language.experimental.safe"

  /** System.out/err are swapped around each evaluation to capture compiler
    * diagnostics that bypass the driver's stream; that is process-global, so
    * evaluations are serialized. A `ReentrantLock` (rather than `synchronized`)
    * lets a run give up when a previous evaluation was interrupted but its
    * thread never died: that thread holds the stream forever, and waiting on
    * it with `synchronized` would block every subsequent evaluation. */
  private val outputLock = ReentrantLock()
  private val OutputLockWaitMs = 10000L

  /** The process's `System.err` without what a monitor's run writes. A monitor runs agent
    * code outside evaluations too, when `System.err` is the terminal, and `printStackTrace`
    * writes there without a capability (agent code cannot name `System.out`). It encodes as
    * the JDK encodes `System.err`. */
  private[atc] final class MonitorSilenced(stream: PrintStream)
      extends PrintStream(
        new java.io.FilterOutputStream(stream):
          override def write(b: Int): Unit = if !Host.inMonitor then stream.write(b)
          override def write(b: Array[Byte], off: Int, len: Int): Unit =
            if !Host.inMonitor then stream.write(b, off, len)
        ,
        true,
        List("stderr.encoding", "sun.stderr.encoding")
          .flatMap(property => Option(System.getProperty(property)))
          .flatMap(name => scala.util.Try(java.nio.charset.Charset.forName(name).nn).toOption)
          .headOption
          .getOrElse(java.nio.charset.Charset.defaultCharset()),
      )

  /** Wrap `System.err` in [[MonitorSilenced]], once. Under the evaluation lock it is the
    * process's own, not an evaluation's capture. */
  private def silenceMonitors(): Unit =
    if !System.err.isInstanceOf[MonitorSilenced] then
      try
        if outputLock.tryLock(OutputLockWaitMs, TimeUnit.MILLISECONDS) then
          try
            System.err match
              case _: MonitorSilenced => ()
              case err => System.setErr(MonitorSilenced(err.nn))
          finally outputLock.unlock()
      catch
        case _: InterruptedException =>
          Thread.currentThread().interrupt()

  /** The lock is JVM-wide (so is `System.out`): a new session cannot recover
    * from a stuck evaluation either, only a restart of the process can. */
  private val StuckEvaluationMessage =
    "A previous evaluation is still running (it could not be stopped) and holds the output stream, " +
      "so nothing can be evaluated until atc is restarted; tell the user."

  /** What one evaluation produced, before it is adopted into the session:
    * the new state, the captured output, the message of what escaped the driver (`thrown`),
    * whether agent code threw an exception the REPL rendered (`failed`), and any images
    * attached via `viewImage`. */
  private final case class Captured(output: String, replOutput: String)

  private final case class Evaluated(
    state: State,
    output: String,
    replOutput: String,
    thrown: Option[String],
    failed: Boolean,
    images: List[ImageInput] = Nil,
  )

  private val InterruptedMessage = "Execution interrupted by the user (completed effects are not rolled back)"
  private val NoResultMessage = "Execution failed (no result; possible fatal error)"
  private val TooDeeplyNestedMessage =
    "The code nests too deeply for the compiler to parse (stack overflow); split the expression into smaller definitions."

/** One persistent REPL with its own sandbox class loader and host. */
final class ReplSession(
  config: SandboxConfig,
  host: atc.lib.Interface & atc.lib.Derivations,
  preambleOverride: Option[String] = None,
  wrapWorker: (() => Unit) => (() => Unit) = identity,
) extends MonitorRepl, SandboxSession,
      AutoCloseable:
  import ReplSession.*

  private val outputCapture = BoundedOutputStream(MaxOutputBytes)
  private val replCapture = BoundedOutputStream(MaxOutputBytes)
  private val replTee = new OutputStream:
    override def write(b: Int): Unit =
      outputCapture.write(b)
      replCapture.write(b)
    override def write(b: Array[Byte], off: Int, len: Int): Unit =
      outputCapture.write(b, off, len)
      replCapture.write(b, off, len)
  /** Where REPL results, diagnostics, and redirected stdout/stderr go. */
  val printStream: PrintStream = PrintStream(replTee, true, StandardCharsets.UTF_8)
  val clock: ExecutionClock = ExecutionClock()

  /** Append output from the agent's own `print`/`println` calls to the model-visible
    * capture without mixing it into [[ExecutionResult.replOutput]]. */
  def recordAgentPrint(text: String): Unit =
    printStream.flush()
    val bytes = text.getBytes(StandardCharsets.UTF_8)
    outputCapture.write(bytes, 0, bytes.length)

  @volatile private var validating: Boolean = false
  private val sandboxPlugin = SandboxPlugin(config.safeMode, () => validating)
  private val classpath = Sandbox.libraryClasspath.map(_.toString).mkString(Platform.pathListSeparator)
  private val driver =
    OpenReplDriver(compilerArgs(classpath), printStream, Some(Sandbox.newLoader()), config.maxEchoChars, sandboxPlugin)
  private var state: State = driver.initialState
  @volatile private var evalThread: Thread | Null = null
  /** Previous worker of this session that could not be stopped and may still touch `state.context`. */
  @volatile private var stuckWorker: Thread | Null = null
  /** Set while a stop (interrupt or timeout) is in flight for the current run. */
  @volatile private var stopRequested: Boolean = false
  @volatile private var closed: Boolean = false

  /** Load the preamble; errors here are programmer bugs and are thrown. Each
    * chunk is a separate REPL round so that every capability lands in its own
    * line-wrapper (see `preambleChunks`); a `preambleOverride` runs as one round.
    * Each round installs this session's host under the evaluation lock; installing it
    * before would replace the host of a session that holds the lock. */
  def init(): this.type = init(() => false)

  /** Load the preamble with cooperative cancellation checked between setup rounds.
    * If `cancelled()` becomes true before initialization completes, closes this session
    * and throws `InterruptedException`. */
  def init(cancelled: () => Boolean): this.type =
    silenceMonitors()
    val chunks = preambleOverride.map(List(_)).getOrElse(preambleChunks(config.mode))
    val rounds: List[(String, String)] =
      chunks.map("Sandbox preamble" -> _) ++
        (if config.safeMode then List("Safe mode import" -> SafeModeImport) else Nil)
    for (what, code) <- rounds do
      if cancelled() || closed || Thread.currentThread().isInterrupted then
        close()
        throw InterruptedException("Sandbox initialization cancelled")
      setUp(what, code)
    if cancelled() || closed || Thread.currentThread().isInterrupted then
      close()
      throw InterruptedException("Sandbox initialization cancelled")
    validating = true
    this

  /** Evaluate one set-up round, failing loudly: nothing the agent writes has run yet. */
  private def setUp(what: String, code: String): Unit =
    var compileFailed = false
    var evalThrew = false
    val (captured, thrown) = withOutputCapture():
      // Runtime's bootstrap slot is process-global. The same JVM may host more
      // than one session, so select this session's host while holding the same
      // process-wide lock that serializes evaluation and lazy wrapper loading.
      Sandbox.installHost(host)
      driver.resetEvaluationThrew()
      ParseResult(code.stripTrailing() + "\n")(using state) match
        case p: Parsed =>
          state = driver.runParseResult(p)(using state)
          compileFailed = p.reporter.hasErrors || state.context.reporter.hasErrors
          evalThrew = driver.evaluationThrew
        case Newline => ()
        case SyntaxErrors(_, errors, _) =>
          throw IllegalStateException(s"$what failed to compile:\n${formatDiagnostics(errors)}")
        case other =>
          throw IllegalStateException(s"$what failed to parse: $other")
    thrown.foreach(throw _)
    if compileFailed || evalThrew then
      throw IllegalStateException(s"$what failed to compile:\n${captured.output}")

  /** End the session: stop a running evaluation (best effort) and refuse
    * further runs. The compiler and its class loader are not released here:
    * they are collected once nothing refers to the session any more. */
  def close(): Unit =
    closed = true
    interrupt()

  /** Interrupt a running evaluation (best effort): raise the REPL stop flag
    * for loops in agent code and interrupt the thread for blocking calls. The
    * request is recorded even when no evaluation thread is visible yet (an
    * interrupt landing just before `evalThread` is set must not be lost). */
  def interrupt(): Unit =
    stopRequested = true
    driver.setStopFlag(true)
    val t = evalThread
    if t != null then t.interrupt()

  /** A monitor runs this REPL's code outside evaluations, under the same stop flag. Holding
    * the evaluation lock shows that no evaluation runs, so a raised flag is one an interrupt
    * left behind (Ctrl-C raises it even between runs) and is lowered. While an evaluation
    * runs, the flag is that evaluation's: a run it stops ends with it. */
  def readyForMonitor(): Boolean =
    if !closed && outputLock.tryLock() then
      try if !closed then driver.setStopFlag(false)
      finally outputLock.unlock()
    !closed

  def run(code: String): ExecutionResult = run(code, () => false)

  /** [[run]] with the `texts` the agent's call sent, which its code reads through `texts`. */
  def run(code: String, texts: Map[String, String], cancelled: () => Boolean): ExecutionResult =
    host match
      case local: Host => local.withTexts(texts)(run(code, cancelled))
      case _ => run(code, cancelled) // The evaluator session keeps texts and images in the host JVM.

  private[atc] def hasStuckWorker: Boolean = stuckWorker match
    case w: Thread if w.isAlive => true
    case _ =>
      stuckWorker = null
      false

  /** [[run]] for a caller with a stop flag of its own, `cancelled`: raised before this call,
    * when an `interrupt()` it caused may already have been cleared, it keeps the code from
    * running. */
  def run(code: String, cancelled: () => Boolean): ExecutionResult =
    if closed then ExecutionResult.failed("The sandbox session is closed; start a new one.")
    else if hasStuckWorker then ExecutionResult.failed(StuckEvaluationMessage)
    else
      clock.reset() // per run, whichever way it ends (callers read `clock.paused` afterwards)
      // Cleared before parsing, so that a stop arriving while the code is parsed
      // still prevents it from running; one that arrived earlier shows in `cancelled`.
      stopRequested = false
      if cancelled() || closed then ExecutionResult.failed(InterruptedMessage)
      else
        // The parser runs here, on the caller's thread, and recurses with the nesting of the code.
        // Code nested thousands deep must fail like any other code the compiler cannot take, not
        // end the program with a stack overflow.
        val parsed =
          try Right(ParseResult(code.stripTrailing() + "\n")(using state))
          catch case _: StackOverflowError => Left(ExecutionResult.failed(TooDeeplyNestedMessage))
        parsed.fold(identity, runParsed)

  private def runParsed(result: ParseResult): ExecutionResult =
    result match
      case p: Parsed =>
        SandboxPreCheck.check(p)(using state.context) match
          case Some(denial) => ExecutionResult.failed(denial.formatted)
          case None => dispatch(p)
      case cmd @ (_: TypeOf | _: DocOf | Imports) => dispatch(cmd)
      case _: Command => ExecutionResult.failed("Only :type, :doc, and :imports REPL commands are allowed.")
      case MixedCommandsAndDirectives => ExecutionResult.failed("[directive-using] //> using directives are forbidden")
      case Newline => ExecutionResult(true, "")
      case SyntaxErrors(_, errors, _) =>
        ExecutionResult.failed("Syntax error:\n" + formatDiagnostics(errors))
      case other => ExecutionResult.failed(s"Unexpected parse result: $other")

  /** Evaluate on a worker thread, also without a time limit, so that interrupts, fatal
    * errors and stop signals take one path. */
  private def dispatch(res: ParseResult): ExecutionResult =
    dispatchWithTimeout(res, config.executionTimeoutMs.getOrElse(Long.MaxValue))

  /** `started` is released once the output stream is ours (or we gave up waiting for it). */
  private def evaluate(res: ParseResult, started: CountDownLatch): Evaluated =
    var newState = state
    var threw = false
    var images: List[ImageInput] = Nil
    val (captured, thrown) = withOutputCapture(onEnter = started.countDown()):
      // An interrupt may have landed while we waited for the output lock. `run`
      // cleared `stopRequested` at the top, so it is true only if `interrupt()`
      // fired during this run. Then the cancelled code must not execute, and the
      // stop flag it raised must stay raised; `adopt` reports the abort. The flag
      // a previous evaluation may have left is cleared before the check, so that
      // an interrupt between the two still finds its flag raised.
      driver.setStopFlag(false)
      if stopRequested || closed then driver.setStopFlag(true)
      else
        // The preamble's `object api` can be initialized lazily on the first agent
        // line, long after `init`. Re-select the owning host inside the global
        // evaluation lock so another session cannot supply its capabilities.
        Sandbox.installHost(host)
        driver.resetEvaluationThrew()
        val local = host match
          case h: Host => Some(h)
          case _ => None
        local.foreach: h =>
          h.repl = this
          h.beginImageCollection()
        try
          newState = driver.runParseResult(res)(using state)
          threw = driver.evaluationThrew
        finally images = local.toList.flatMap(_.finishImageCollection())
    // What escapes the driver may be the agent's own exception, thrown by a `toString` the
    // REPL called to show a value. Its message is agent code and is read here, on the
    // evaluation thread and within its limits, not by the caller.
    val problem = thrown.map: e =>
      try Option(e.getMessage).filter(_.nonEmpty).getOrElse(e.toString)
      catch case NonFatal(_) => e.getClass.getName.nn
    Evaluated(newState, captured.output, captured.replOutput, problem, threw, images)

  /** Take over the new state and turn the evaluation into the agent-visible result. */
  private def adopt(res: ParseResult, evaluated: Evaluated): ExecutionResult =
    val Evaluated(newState, output, replOutput, thrown, failed, images) = evaluated
    val previousIndex = state.objectIndex
    state = newState
    if stopRequested then
      // The evaluation was interrupted: its wrapper class may be half-initialized
      // (`ThreadDeath` from the stop check surfaces as an `ExceptionInInitializerError`
      // the REPL renders as normal output). Skip that wrapper index so the next
      // line does not collide with the invalid class, and report the abort.
      skipInvalidWrapper(previousIndex)
      ExecutionResult.failed(InterruptedMessage)
    else
      thrown match
        case Some(problem) =>
          // The driver did not return a state, but it had compiled and loaded this line's
          // wrapper: the next line must not take the same index and find that class.
          skipInvalidWrapper(previousIndex)
          ExecutionResult(false, output, Some(problem), images, Some(replOutput))
        case None =>
          val compileFailed = res match
            case p: Parsed => p.reporter.hasErrors
            case TypeOf(expr) if expr.nonEmpty => newState.context.reporter.hasErrors
            case _ => false
          ExecutionResult(!compileFailed && !failed, output, None, images, Some(replOutput))

  /** Exclude the stopped wrapper while preserving every earlier definition. The driver may
    * already have advanced its index; advancing again would leave an unregistered valid index. */
  private def skipInvalidWrapper(previousIndex: Int): Unit =
    val stoppedIndex = state.objectIndex.max(previousIndex + 1)
    state = state.copy(
      objectIndex = stoppedIndex,
      invalidObjectIndexes = state.invalidObjectIndexes + stoppedIndex,
    )

  private def dispatchWithTimeout(res: ParseResult, limitMs: Long): ExecutionResult =
    if stopRequested || closed then ExecutionResult.failed(InterruptedMessage)
    else
      val previousIndex = state.objectIndex
      val resultRef = AtomicReference[Evaluated]()
      val started = CountDownLatch(1)
      val run = wrapWorker(() => resultRef.set(evaluate(res, started)))
      val worker = Threads.daemon("atc-repl-eval")(() => run())
      // Keep fatal errors (including `ThreadDeath`) off the terminal's stderr, which JLine owns.
      worker.setUncaughtExceptionHandler((_, error) =>
        if !Threads.isThreadDeath(error) then atc.Debug.trace(error)
      )
      evalThread = worker
      worker.start()
      if stopRequested || closed then worker.interrupt()
      var callerInterrupted = false
      def uninterruptibly[T](default: T)(op: => T): T =
        try op
        catch
          case _: InterruptedException =>
            callerInterrupted = true
            interrupt()
            default
      def joinUninterruptibly(timeoutMs: Long): Unit =
        val deadline = System.nanoTime() + timeoutMs * 1_000_000L
        var leftMs = timeoutMs
        while worker.isAlive && leftMs > 0 do
          uninterruptibly(())(worker.join(leftMs))
          leftMs = (deadline - System.nanoTime() + 999_999L) / 1_000_000L
      try
        // The timeout is execution time: it starts once the worker owns the output
        // stream (a stuck previous evaluation may hold it for up to OutputLockWaitMs,
        // after which the worker gives up and reports that instead), and does not
        // count time the host spends waiting for the user.
        while worker.isAlive && !stopRequested && !uninterruptibly(false)(started.await(50, TimeUnit.MILLISECONDS)) do
          (
        )
        val start = System.nanoTime()
        var remaining = limitMs
        while worker.isAlive && remaining > 0 && !stopRequested do
          uninterruptibly(())(worker.join(math.min(remaining, 200L)))
          // Paused time can exceed the elapsed time (a stuck earlier evaluation pauses the same
          // clock), and without a limit, Long.MaxValue minus a negative span would overflow.
          remaining = limitMs - (System.nanoTime() - start - clock.paused).max(0L) / 1_000_000L
        // A stop from the user has interrupted the worker already. It gets the grace a timeout
        // gives, then the call returns even when the worker is in host code that ignores it.
        if stopRequested then joinUninterruptibly(2000)
        if worker.isAlive then
          val timedOut = !stopRequested
          if timedOut then
            interrupt()
            joinUninterruptibly(2000)
          val evaluated = resultRef.get()
          if evaluated != null then state = evaluated.state
          skipInvalidWrapper(previousIndex)
          // What the snippet printed before the limit is still useful to the model: the
          // worker's own output when it stopped, else a snapshot of the capture it is
          // still writing to.
          val (output, replOutput) =
            if !timedOut then ("", "") // the turn ends anyway, as after an interrupt that stopped
            else
              val rawOut = if evaluated != null then evaluated.output else capturedFrom(outputCapture)
              val rawRepl = if evaluated != null then evaluated.replOutput else capturedFrom(replCapture)
              (ReplSession.withoutStopTrace(rawOut), ReplSession.withoutStopTrace(rawRepl))
          val stillAlive = worker.isAlive
          if stillAlive then stuckWorker = worker
          val note = if stillAlive then "; the evaluation could not be stopped and is still running" else ""
          val problem =
            if timedOut then s"Execution timed out after ${limitMs}ms (completed effects are not rolled back)"
            else InterruptedMessage
          ExecutionResult(false, output, Some(problem + note), replOutput = Some(replOutput))
        else
          resultRef.get() match
            case null =>
              // The worker died without a result; its wrapper may be half-initialized.
              skipInvalidWrapper(previousIndex)
              ExecutionResult.failed(if stopRequested then InterruptedMessage else NoResultMessage)
            case evaluated => adopt(res, evaluated)
      finally
        evalThread = null
        if callerInterrupted then Thread.currentThread().interrupt()

  /** Run `run` with System.out/err captured; `onEnter` fires as soon as the
    * wait for the (process-wide) output stream is over, either way. */
  private def withOutputCapture(onEnter: => Unit = ())(run: => Unit): (Captured, Option[Throwable]) =
    val acquired =
      try outputLock.tryLock(OutputLockWaitMs, TimeUnit.MILLISECONDS)
      catch
        // Interrupted while waiting (a user interrupt can land here). The lock may
        // be free, so retry once, uninterruptibly, before reporting a blocked evaluation.
        case _: InterruptedException => outputLock.tryLock()
    onEnter
    if !acquired then (Captured("", ""), Some(RuntimeException(StuckEvaluationMessage)))
    else
      try
        outputCapture.resetCapture()
        replCapture.resetCapture()
        val oldOut = System.out
        val oldErr = System.err
        System.setOut(printStream)
        System.setErr(printStream)
        val thrown =
          try
            run
            None
          catch case NonFatal(e) => Some(e)
          finally
            System.setOut(oldOut)
            System.setErr(oldErr)
            printStream.flush()
        (Captured(capturedFrom(outputCapture), capturedFrom(replCapture)), thrown)
      finally outputLock.unlock()

  private def capturedFrom(stream: BoundedOutputStream): String =
    val (raw, wasTruncated) = stream.snapshot()
    val captured = raw.stripTrailing()
    if wasTruncated then captured + TruncationMarker else captured

  private def formatDiagnostics(diags: List[Diagnostic]): String =
    diags.map: d =>
      val pos = d.pos
      if pos != null && pos.exists then s"Line ${pos.line + 1}: ${d.message}" else d.message
    .mkString("\n")
