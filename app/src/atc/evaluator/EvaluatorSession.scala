package atc.evaluator

import atc.{LauncherEnvironment, Threads}
import atc.concurrent.Locks.withLock
import atc.confine.CommandSandbox
import atc.host.{Host, HostDispatch}
import atc.llm.CancelledException
import atc.platform.{Platform, PlatformPath}
import atc.sandbox.{ExecutionClock, ExecutionResult, Sandbox, SandboxConfig, SandboxSession}

import java.io.{IOException, InputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import java.util.Locale
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.locks.ReentrantLock
import java.util.jar.{Attributes, JarFile, JarOutputStream, Manifest}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** The agent's REPL in a separate evaluator process, started confined by the OS sandbox.
  * The compiler, the REPL and the agent's code run there and hold no keys; every effect
  * comes back here as a call that [[HostDispatch]] checks against the policy. The time
  * limit is kept here, on the host's clock, which leaves out prompts, commands and model
  * calls as for an in-process session. Stopping, at the limit or on an interrupt, raises
  * the REPL's stop flag; an evaluation that does not stop within a grace period is ended
  * with the process, and the next tool call starts a new one. */
final class EvaluatorSession private (
  host: Host,
  process: java.lang.Process,
  channel: Channel,
  stderr: EvaluatorSession.Tail,
  config: SandboxConfig,
  work: Path,
  evalActive: AtomicBoolean,
  closing: AtomicBoolean,
) extends SandboxSession:
  /** Host-side pauses (prompts, commands, model calls), subtracted from the reported time. */
  val clock: ExecutionClock = ExecutionClock()
  /** The run in progress: its conversation, and whether it passed its time limit. */
  private final class Run(val conversation: Long):
    @volatile var timedOut = false
  @volatile private var running: Option[Run] = None
  @volatile private var stopReason: Option[String] = None

  override def alive: Boolean = stopReason.isEmpty && process.isAlive && !channel.isClosed

  def run(code: String): ExecutionResult = run(code, Map.empty, () => false)

  def run(code: String, texts: Map[String, String], cancelled: () => Boolean): ExecutionResult =
    host.repl = () => alive
    host.withTexts(texts):
      val (result, images) = host.collectImages(evaluate(code, cancelled))
      result.copy(images = images)

  private def evaluate(code: String, cancelled: () => Boolean): ExecutionResult =
    clock.reset()
    if !alive then ExecutionResult.failed(stopped("the evaluator process is not running"))
    else
      val conv = channel.newConversation()
      val run = Run(conv)
      running = Some(run)
      evalActive.set(true)
      val watchdog = config.executionTimeoutMs.map(limit =>
        Threads.startVirtual("atc-evaluator-watchdog")(() => watch(run, limit))
      )
      try
        if cancelled() then return ExecutionResult.failed("Interrupted")
        val d = channel.withConversation(conv)(channel.call(Rpc.Eval)(_.string(code)))
        // The REPL waits for its worker independently of the host watchdog. A reply
        // can arrive after its own grace period while the worker is still running.
        if d.bool() then
          kill("the snippet did not stop when interrupted")
          return ExecutionResult.failed(stopped(""))
        val result = ExecutionResult(d.bool(), d.string(), d.optionalString(), replOutput = d.optionalString())
        if run.timedOut then
          result.copy(
            success = false,
            error = config.executionTimeoutMs.map(limit =>
              s"Execution timed out after ${limit}ms (completed effects are not rolled back)"
            ),
          )
        else result
      catch
        case _: InterruptedException =>
          Thread.interrupted()
          ExecutionResult.failed("Interrupted")
        case e: IOException =>
          ExecutionResult.failed(stopped(Option(e.getMessage).getOrElse(e.toString)))
        case e: (IllegalArgumentException | IllegalStateException | RemoteFailure) =>
          ExecutionResult.failed(Option(e.getMessage).getOrElse(e.toString))
      finally
        evalActive.set(false)
        running = None
        watchdog.foreach(_.interrupt())

  /** Stop `run` once it exceeds its time limit, less host-side pauses. */
  private def watch(run: Run, limitMs: Long): Unit =
    val start = System.nanoTime()
    try
      while running.exists(_ eq run) && !run.timedOut do
        Thread.sleep(200)
        val elapsedMs = (System.nanoTime() - start - clock.paused) / 1_000_000L
        if elapsedMs > limitMs && running.exists(_ eq run) then
          run.timedOut = true
          stop(run, s"the snippet ran past its ${limitMs} ms limit and did not stop")
    catch case _: InterruptedException => ()

  def recordAgentPrint(text: String): Unit =
    if alive then
      try channel.call(Rpc.Print)(_.string(text))
      catch case NonFatal(_) => ()

  def interrupt(): Unit = running.foreach(stop(_, "the snippet did not stop when interrupted"))

  /** Schedule the grace-period kill first, then ask the evaluator to stop asynchronously so a
    * full pipe can never block cancellation or prevent the kill timer from firing. */
  private def stop(run: Run, reason: String): Unit =
    Threads.startVirtual("atc-evaluator-stop"): () =>
      try
        Thread.sleep(EvaluatorSession.GraceMs)
        if running.exists(_ eq run) then kill(reason)
      catch case _: InterruptedException => ()
    Threads.startVirtual("atc-evaluator-cancel"): () =>
      try channel.cancel(run.conversation)
      catch case NonFatal(_) => ()

  def close(): Unit =
    closing.set(true)
    stopReason = stopReason.orElse(Some("the session was closed"))
    process.destroy()
    channel.close()
    Threads.startVirtual("atc-evaluator-close"): () =>
      try
        if !process.waitFor(2, TimeUnit.SECONDS) then EvaluatorSession.killTree(process)
      catch case _: InterruptedException => EvaluatorSession.killTree(process)
      finally EvaluatorSession.deleteTree(work)

  private def kill(reason: String): Unit =
    stopReason = stopReason.orElse(Some(reason))
    channel.close()
    EvaluatorSession.killTree(process)

  private def stopped(detail: String): String =
    val why = stopReason.getOrElse(detail)
    val tail = stderr.text.trim
    s"The evaluator process stopped ($why). Its REPL definitions are gone; the next tool call starts a new REPL." +
      (if tail.isEmpty then "" else s"\n$tail")

object EvaluatorSession:
  /** How long a stopped or overdue evaluation gets before its process is ended. */
  val GraceMs: Long = 5_000L

  private val StartupTimeoutMs: Long = 60_000L

  /** Start an evaluator process for `host`, confined by `sandbox` when that confines commands
    * (unconfined otherwise, as in tests), and load the preamble. */
  def start(
    config: SandboxConfig,
    host: Host,
    sandbox: CommandSandbox,
    cancelled: () => Boolean = () => false,
  ): EvaluatorSession =
    if cancelled() then throw CancelledException()
    val java = PlatformPath.canonical(
      Paths.get(System.getProperty("java.home"), "bin", if Platform.isWindows then "java.exe" else "java").nn
    )
    val classpath = classpathEntries(System.getProperty("java.class.path"))
    val library = classpathEntries(Sandbox.libraryClasspath.mkString(Platform.pathListSeparator))
    val work = PlatformPath.canonical(Files.createTempDirectory(tempRoot, "atc-evaluator-").nn)
    try launchEvaluator(config, host, sandbox, java, classpath, library, work, cancelled)
    catch
      case e: Throwable =>
        deleteTree(work)
        throw e

  private def launchEvaluator(
    config: SandboxConfig,
    host: Host,
    sandbox: CommandSandbox,
    java: Path,
    classpath: List[Path],
    library: List[Path],
    work: Path,
    cancelled: () => Boolean,
  ): EvaluatorSession =
    val javaHome = PlatformPath.canonical(Paths.get(System.getProperty("java.home")).nn)
    val readable = (javaHome :: work :: classpath ++ library).distinct
    val launch = sandbox.evaluator(java, readable).getOrElse:
      if sandbox.confined then throw IllegalStateException(s"${sandbox.describe} cannot confine the evaluator")
      CommandSandbox.EvaluatorLaunch(Nil, _.start().nn)
    val arguments = List(
      "-Xss4m",
      "-Xms32m",
      "-Xmx1g",
      "-XX:+UseSerialGC",
      "-XX:-UsePerfData",
      "-Dfile.encoding=UTF-8",
      // The JVM's own warnings go to stdout by default, where they would break the channel.
      "-Xlog:disable",
      "-Xlog:all=warning:stderr",
    )
    // Keep Windows argv short and ASCII: java.exe's legacy argument encoding also
    // applies to argument files. Manifest URLs and the existing environment protocol
    // carry Unicode paths without broadening the evaluator's readable roots.
    val classpathArguments =
      if Platform.isWindows then List("-cp", javaClasspathJar(work, classpath).getFileName.toString)
      else
        List(
          s"-Datc.lib.classpath=${library.mkString(Platform.pathListSeparator)}",
          "-cp",
          classpath.mkString(Platform.pathListSeparator),
        )
    val command = launch.prefix ++ List(java.toString) ++ arguments ++ classpathArguments ++
      List("atc.evaluator.EvaluatorMain")
    val builder = ProcessBuilder(command.asJava).directory(work.toFile).nn
    builder.environment().nn.clear() // no keys reach the evaluator
    if Platform.isWindows then
      builder.environment().nn.put(LauncherEnvironment.LibraryClasspath, library.mkString(Platform.pathListSeparator))
    val process = launch.start(builder)
    val stderr = Tail(process.getErrorStream.nn).start()
    val startupTimer = Threads.startVirtual("atc-evaluator-start"): () =>
      val deadline = System.nanoTime() + StartupTimeoutMs * 1_000_000L
      try
        while System.nanoTime() < deadline && !cancelled() do Thread.sleep(100)
        killTree(process)
      catch case _: InterruptedException => ()
    try
      greet(process.getInputStream.nn)
      if cancelled() then throw CancelledException()
      val evalActive = AtomicBoolean(false)
      val closing = AtomicBoolean(false)
      val channel = Channel(
        "host",
        process.getInputStream.nn,
        process.getOutputStream.nn,
        conversationTag = 0,
        closeOnProtocolError = true,
      )
      val dispatch = HostDispatch(host, channel, () => evalActive.get())
      channel.handler = dispatch.handle
      channel.onClose = () => if !closing.get() && process.isAlive then killTree(process)
      channel.start()
      val session = EvaluatorSession(host, process, channel, stderr, config, work, evalActive, closing)
      channel.call(Rpc.Init): e =>
        e.bool(config.safeMode).string(config.mode.toString).int(config.maxEchoChars)
      if cancelled() then
        session.close()
        throw CancelledException()
      session
    catch
      case e: CancelledException =>
        killTree(process)
        throw e
      case e: Throwable =>
        killTree(process)
        if !NonFatal(e) then throw e
        if cancelled() then throw CancelledException()
        val tail = stderr.text.trim
        val detail = Option(e.getMessage).getOrElse(e.toString)
        throw IllegalStateException(
          s"the evaluator process did not start: $detail${if tail.isEmpty then "" else s"\n$tail"}"
        )
    finally startupTimer.interrupt()

  /** Read the evaluator's greeting, which marks where the channel begins. */
  private def greet(in: InputStream): Unit =
    val greeting = in.readNBytes(Channel.Greeting.length).nn
    if !java.util.Arrays.equals(greeting, Channel.Greeting) then
      throw IOException(s"unexpected output instead of the greeting: ${String(greeting, UTF_8).take(80)}")

  /** Windows launchers shorten their command line with a JAR whose manifest names
    * the real classpath. Grant those entries too, resolving relative manifest URLs
    * against their JAR, or the confined JVM cannot load even EvaluatorMain. */
  private[atc] def classpathEntries(classpath: String | Null): List[Path] =
    val seen = mutable.LinkedHashSet.empty[Path]
    def add(path: Path): Unit =
      if Files.exists(path) then
        val real = PlatformPath.canonical(path)
        if seen.add(real) && Files.isRegularFile(real) && real.toString.toLowerCase(Locale.ROOT).endsWith(".jar") then
          val manifestPath = Using.resource(JarFile(real.toFile)): jar =>
            Option(jar.getManifest).flatMap(m => Option(m.getMainAttributes.nn.getValue(Attributes.Name.CLASS_PATH)))
          for entry <- manifestPath.toList.flatMap(_.split("\\s+")).filter(_.nonEmpty) do
            val uri =
              try real.toUri.nn.resolve(entry).nn
              catch case _: IllegalArgumentException => null
            if uri != null then
              if uri.getScheme != "file" then
                throw IllegalArgumentException("The evaluator classpath must contain local files only")
              add(Paths.get(uri).nn)
    Option(classpath).toList.flatMap(_.split(Platform.pathListSeparator).toList).filter(_.nonEmpty)
      .foreach(value => add(Paths.get(value).nn))
    seen.toList

  /** A manifest classpath can name Unicode files while the launcher's argv stays ASCII. */
  private[atc] def javaClasspathJar(work: Path, classpath: List[Path]): Path =
    val path = work.resolve("evaluator-classpath.jar").nn
    val manifest = Manifest()
    manifest.getMainAttributes.nn.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.nn.put(
      Attributes.Name.CLASS_PATH,
      classpath.map(_.toUri.nn.toASCIIString.nn).mkString(" "),
    )
    Using.resource(JarOutputStream(Files.newOutputStream(path, java.nio.file.StandardOpenOption.CREATE_NEW), manifest)):
      _ => ()
    path

  /** A short temporary directory the evaluator starts in. */
  private def tempRoot: Path =
    if Platform.isMac then Paths.get("/private/tmp").nn else Paths.get(System.getProperty("java.io.tmpdir")).nn

  private def killTree(process: java.lang.Process): Unit =
    try process.descendants().nn.forEach(_.destroyForcibly())
    catch case NonFatal(_) => ()
    process.destroyForcibly()
    ()

  private def deleteTree(root: Path): Unit =
    try PlatformPath.deleteTree(root)
    catch case NonFatal(_) => ()

  /** The last few kilobytes the evaluator wrote to stderr, for the message when it stops. */
  private final class Tail(stream: InputStream):
    private val lock = ReentrantLock()
    private val buffer = StringBuilder()

    def start(): this.type =
      Threads.startVirtual("atc-evaluator-stderr"): () =>
        val chunk = new Array[Byte](4096)
        try
          var count = stream.read(chunk)
          while count >= 0 do
            lock.withLock:
              buffer.append(String(chunk, 0, count, UTF_8))
              if buffer.length > 8192 then buffer.delete(0, buffer.length - 8192)
            count = stream.read(chunk)
        catch case NonFatal(_) => ()
      this

    def text: String = lock.withLock(buffer.toString)
