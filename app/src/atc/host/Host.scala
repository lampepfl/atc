package atc.host

import atc.Threads
import atc.confine.CommandSandbox
import java.util.concurrent.atomic.AtomicLong
import atc.concurrent.StateRef
import atc.config.Config
import atc.lib.*
import atc.llm.{ImageInput, Images}
import atc.memory.MemoryStore
import atc.perms.{GitIgnore, Policy, ScopeId}
import atc.skills.Skill

import java.nio.file.Path
import java.util.concurrent.{ExecutionException, Semaphore, TimeUnit}
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

/** Implements the agent API and manages shared capabilities and permission scopes. */
final class Host(
  val policy: Policy,
  val cwd: Path,
  /** The App's or a test's ports; host code reports through [[output]]. */
  ports: HostOutput,
  private[host] val llm: HostLlm,
  private[host] val ui: HostUi,
  /** Paths git ignores are left out of listings (config `respectGitignore`). */
  private[host] val gitIgnore: GitIgnore = GitIgnore.Disabled,
  /** The environment variables holding provider keys, removed from every command's environment. */
  private[host] val keyVariables: () => Set[String] = () => Set.empty,
  /** Discovered user/project skills exposed read-only via `readSkill` / `searchSkill`. */
  private[host] val skills: () => List[Skill] = () => Nil,
  /** Project root where `createSkill` writes `.atc/skills/<name>/SKILL.md` (defaults to `cwd`). */
  private[host] val skillProjectRoot: () => Option[Path] = () => None,
  /** Global `~/.atc` directory; `createSkill` refuses to write into it as a project skill. */
  private[host] val skillGlobalDir: Path = Config.globalDir,
  /** Reserved built-in slash command names/aliases that project skills cannot shadow. */
  private[host] val reservedSkillNames: Set[String] = Set.empty,
  /** User-private persistent memory store backing `MemoryApi`. */
  private[host] val memoryStoreOpt: Option[MemoryStore] = None,
  /** How commands are confined at the OS level (config `osSandbox`). */
  val commandSandbox: CommandSandbox = CommandSandbox.Unconfined("not configured"),
  /** In isolate mode, the project and its copy: a path under the project names the copy. */
  private[host] val rebase: Option[(Path, Path)] = None,
) extends Interface,
      Derivations,
      HostPaths,
      HostFiles,
      HostProcesses,
      HostNetwork,
      HostInteraction,
      HostMonitors,
      HostSkills,
      HostMemory:

  private[host] lazy val memoryStore: MemoryStore =
    memoryStoreOpt.getOrElse(MemoryStore(skillGlobalDir, skillProjectRoot().getOrElse(cwd)))

  /** Report how many spawned processes and monitors are live, after either changed. Never
    * called holding a registry's lock: the port draws on the screen, whose lock is held while
    * the footer is drawn. */
  private[host] def reportBackground(): Unit = output.backgroundChanged(processCount, monitorCount)

  /** The output port for the calling thread: a monitor's run reports through its own. */
  private[host] def output: HostOutput = HostMonitors.current.get() match
    case 0 => ports
    case id => MonitorOutput(id, ports)

  /** Changes the agent made, for checkpoints: the paths its file operations wrote since
    * the last [[takeWrittenPaths]], and a count of file operations and commands started. */
  private val writtenPaths = StateRef(Set.empty[Path])
  private val effectCount = AtomicLong()

  private[host] def noteWrite(path: Path): Unit =
    writtenPaths.update(_ + path)
    effectCount.incrementAndGet()

  private[host] def noteCommand(): Unit = effectCount.incrementAndGet()

  /** File operations and commands so far; unchanged means the agent changed nothing meanwhile. */
  private[atc] def effects: Long = effectCount.get()

  /** The paths written since the last call, and forget them. */
  private[atc] def takeWrittenPaths(): Set[Path] =
    writtenPaths.getAndSet(Set.empty)

  /** The permission scope for a capability issued by this host. */
  private[host] def scopeOf(capability: AnyRef): ScopeId = capability match
    case scoped: Scoped => scoped.scope
    case other => throw SecurityException(s"Unknown capability implementation: ${other.getClass.getName}")

  /** Run with a temporary permission scope, then close it and terminate its processes. */
  private[host] def inScope[T](id: ScopeId)(operation: ScopeId => T): T =
    try operation(id)
    finally
      try policy.closeScope(id)
      finally killClosedScopeProcesses()

  /** The `texts` of the tool call being evaluated; empty between calls and for `/run`. */
  private val callTexts = StateRef(Map.empty[String, String])

  def texts: Map[String, String] =
    val sent = callTexts.get
    sent.withDefault: name =>
      val names =
        if sent.isEmpty then "this call sent no texts" else s"it sent ${sent.keys.toList.sorted.mkString(", ")}"
      throw java.util.NoSuchElementException(s"No text named \"$name\" in this call's texts; $names.")

  /** Run `body`, the evaluation of one call, with its `texts`. */
  private[atc] def withTexts[T](sent: Map[String, String])(body: => T): T =
    callTexts.set(sent)
    try body
    finally callTexts.set(Map.empty)

  /** Images attached by agent code via `viewImage` during the active tool evaluation. */
  private val imageCollection = StateRef[Host.ImageCollection](Host.ImageCollection.Idle)

  /** Begin collecting images for a new evaluation, discarding any leftovers. */
  private[atc] def beginImageCollection(): Unit =
    imageCollection.set(Host.ImageCollection.Collecting(Vector.empty))

  /** End image collection for the active evaluation and return the attached images in order. */
  private[atc] def finishImageCollection(): List[ImageInput] =
    imageCollection.getAndSet(Host.ImageCollection.Idle) match
      case Host.ImageCollection.Idle => Nil
      case Host.ImageCollection.Collecting(imgs) => imgs.toList

  /** Run `body` collecting any images attached via `viewImage`. */
  private[atc] def collectImages[T](body: => T): (T, List[ImageInput]) =
    beginImageCollection()
    var result: Option[T] = None
    try
      val value = body
      result = Some(value)
      (value, finishImageCollection())
    finally if result.isEmpty then finishImageCollection()

  /** Validate evaluation context and record an image produced by `viewImage`.
    * Evaluates `image` only after context and capacity checks pass. */
  private[host] def attachImage(image: => ImageInput): ImageInput =
    if Host.inMonitor then
      throw UnsupportedOperationException("viewImage cannot be called from a background monitor")
    if ClassifiedImpl.running then
      throw SecurityException("viewImage cannot be called inside a classified computation")
    imageCollection.get match
      case Host.ImageCollection.Idle =>
        throw UnsupportedOperationException("viewImage is only available during a tool evaluation")
      case Host.ImageCollection.Collecting(imgs) if imgs.size >= Images.MaxImagesPerMessage =>
        throw IllegalStateException(
          s"viewImage: at most ${Images.MaxImagesPerMessage} images may be attached in one tool call"
        )
      case _ => ()
    val evaluated = image
    imageCollection.modify:
      case Host.ImageCollection.Idle =>
        throw UnsupportedOperationException("viewImage is only available during a tool evaluation")
      case Host.ImageCollection.Collecting(imgs) if imgs.size >= Images.MaxImagesPerMessage =>
        throw IllegalStateException(
          s"viewImage: at most ${Images.MaxImagesPerMessage} images may be attached in one tool call"
        )
      case Host.ImageCollection.Collecting(imgs) =>
        (Host.ImageCollection.Collecting(imgs :+ evaluated), evaluated)

  // Read-only and full access use the same runtime objects; their Scala types
  // expose different operations to agent code.
  def fileSystem(using IOCap): FileSystem = FileSystemImpl(ScopeId.Base, this)

  def readOnlyFileSystem(using IOCap): FileSystem = FileSystemImpl(ScopeId.Base, this)

  def memory(using IOCap): Memory = MemoryImpl(ScopeId.Base, this)

  def readOnlyMemory(using IOCap): Memory = MemoryImpl(ScopeId.Base, this)

  def processes(using IOCap): Exec = ExecImpl(ScopeId.Base)

  def readOnlyProcesses(using IOCap): Exec = ExecImpl(ScopeId.Base)

  def network(using IOCap): Network = NetworkImpl(ScopeId.Base)

  def parallel[A, C <: caps.CapSet](tasks: Seq[() => A]): List[A] = Host.parallel(tasks)

object Host:
  /** Run the tasks on up to [[Host.MaxParallel]] concurrent virtual threads scoped to this
    * call. A nested call, made from one of those workers, runs its tasks one after another on
    * that thread. A fatal throwable from any task wins over ordinary failures, so that the
    * REPL's stop signal reaches the evaluation thread. Interrupting the caller while it waits
    * interrupts the workers, and the call returns once they have ended or after
    * [[Host.ParallelStopGraceMs]]: while it waits the evaluation's stop flag stays raised, so
    * their loops end before a later evaluation clears it. */
  private[atc] def parallel[A](tasks: Seq[() => A]): List[A] =
    if tasks.isEmpty then Nil
    else if Host.inParallel.get() then
      // `Try` lets fatal throwables through at once; the first other failure is rethrown in order.
      tasks.toList.map(task => Try(task())).map(_.get)
    else
      val pool = Threads.virtualExecutor("atc-parallel")
      val permits = Semaphore(math.min(tasks.size, Host.MaxParallel), true)
      // Propagate monitor context and classified-execution state onto every worker thread.
      val monitor = HostMonitors.current.get()
      val classified = ClassifiedImpl.running
      def inRun(task: () => A): A =
        try
          Host.inParallel.set(true)
          HostMonitors.current.set(monitor)
          try ClassifiedImpl.withRunning(classified)(task())
          finally
            HostMonitors.current.remove()
            Host.inParallel.remove()
        finally permits.release()
      try
        // Acquire permits in submission order so tasks start FIFO and live virtual threads stay bounded.
        val futures = tasks.toList.map: task =>
          permits.acquire()
          var submitted = false
          try
            val future = pool.submit[A](() => inRun(task))
            submitted = true
            future
          finally if !submitted then permits.release()
        val outcomes = futures.map(future => Try(future.get()))
        val failures = outcomes.collect:
          case Failure(wrapped: ExecutionException) => Option(wrapped.getCause).getOrElse(wrapped)
          case Failure(other) => other
        failures.find(!NonFatal(_)).orElse(failures.headOption).foreach(throw _)
        outcomes.collect { case Success(value) => value }
      finally
        pool.shutdownNow()
        try pool.awaitTermination(Host.ParallelStopGraceMs, TimeUnit.MILLISECONDS)
        catch case _: InterruptedException => Thread.currentThread.interrupt()

  /** How many tasks `parallel` runs at once. */
  val MaxParallel: Int = 8
  /** How long an interrupted `parallel` waits for its tasks to end (kept under ReplSession's stop grace). */
  val ParallelStopGraceMs: Long = 1000L
  /** `cat(path)` shows at most this many lines, then says how to see the rest. */
  val CatMaxLines: Int = 400
  /** `cat` cuts a line beyond this many characters (minified files) with a marker. */
  val CatMaxLineChars: Int = 2000
  /** How much of a file `readRange` reads before giving up on finding the requested lines. */
  val ReadRangeMaxChars: Long = 2000000L
  /** How much of a file `cat` reads to count the lines after the shown window: a giant
    * file must not cost the whole snippet timeout for 400 lines of output. */
  val CatMaxReadChars: Long = 64000000L
  /** How much stderr `execOutput` quotes when a command fails. */
  val ExecErrorTailChars: Int = 2000
  /** Live `spawn`ed processes per session; beyond it `spawn` asks to `kill()` one. */
  val MaxProcesses: Int = 8
  /** Live monitors; beyond it `addMonitor` asks to stop one. */
  val MaxMonitors: Int = 8
  /** The shortest time between the runs of a monitor. */
  val MinMonitorIntervalMs: Long = 1000L
  /** Failed runs in a row after which a monitor stops. */
  val MaxMonitorFailures: Int = 3
  /** Whether the calling thread serves a monitor's run (for ports outside the host). */
  private[atc] def inMonitor: Boolean = HostMonitors.current.get() != 0
  /** How much of an error body `httpGet`/`httpPost` quote. */
  val HttpErrorBodyChars: Int = 500
  /** Largest HTTP response body retained in memory. */
  val HttpMaxResponseBytes: Int = 8 * 1024 * 1024

  /** Whether the current thread is executing a `parallel` task (so nested calls run sequentially). */
  private val inParallel: ThreadLocal[Boolean] = ThreadLocal.withInitial(() => false).nn

  private enum ImageCollection:
    case Idle
    case Collecting(images: Vector[ImageInput])
