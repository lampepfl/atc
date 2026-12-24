package atc

import atc.concurrent.StateRef
import atc.config.Config
import atc.confine.CommandSandbox
import atc.evaluator.EvaluatorSession
import atc.host.Host
import atc.llm.CancelledException
import atc.perms.Policy
import atc.sandbox.{ReplSession, SandboxSession, SandboxConfig}

import java.util.concurrent.{
  CancellationException,
  CompletableFuture,
  ExecutionException,
  LinkedBlockingQueue,
  ThreadPoolExecutor,
  TimeUnit,
}
import scala.util.control.NonFatal

/** Manages the lifecycle of the sandboxed [[SandboxSession]]. Pre-warms a session on a
  * background daemon thread so preamble compilation (~2 s) overlaps user input and
  * model generation rather than stalling the first tool call, and replaces the session
  * on mode changes or resets. `policy` and `host` are by-name to break circular
  * initialization with host ports. */
final class SandboxRepl(
  config: Config,
  policy: => Policy,
  host: => Host,
  onStatus: String => Unit,
  interrupted: () => Boolean,
  onError: String => Unit,
):
  // Platform daemon thread (not virtual) because Dotty compilation relies on `-Xss4m` stack depth.
  private val warmupPool =
    val exec = ThreadPoolExecutor(
      1,
      1,
      30L,
      TimeUnit.SECONDS,
      LinkedBlockingQueue[Runnable](),
      runnable => Threads.daemon("atc-sandbox-warmup")(() => runnable.run()),
    )
    exec.allowCoreThreadTimeOut(true)
    exec

  private val state = StateRef(SandboxRepl.State(0L, SandboxRepl.Phase.Idle))

  /** Active REPL session, if initialized. */
  def session: Option[SandboxSession] = state.get.phase match
    case SandboxRepl.Phase.Live(s) => Some(s)
    case _ => None

  /** Pause the evaluation timeout clock around blocking user prompts and nested operations
    * that manage their own timeouts. Monitor ticks run independently and do not pause it. */
  def withClockPaused[T](body: => T): T =
    if Host.inMonitor then body
    else
      val current = session
      current.foreach(_.clock.pause())
      try body
      finally current.foreach(_.clock.resume())

  def interrupt(): Unit =
    import SandboxRepl.{Phase, State}
    val action: Option[Either[CompletableFuture[SandboxSession], SandboxSession]] = state.modify:
      case State(gen, Phase.Starting(future)) => (State(gen + 1L, Phase.Idle), Some(Left(future)))
      case s @ State(_, Phase.Live(current)) => (s, Some(Right(current)))
      case other => (other, None)
    action.foreach:
      case Left(future) => discardFuture(future)
      case Right(current) => current.interrupt()

  private def start(cancelled: () => Boolean): SandboxSession =
    val settings = SandboxConfig(config.safeMode, policy.mode, config.executionTimeoutMs)
    host.commandSandbox match
      case refused: CommandSandbox.Refusing => throw IllegalStateException(refused.describe)
      case sandbox if sandbox.confined => EvaluatorSession.start(settings, host, sandbox, cancelled)
      case _ => ReplSession(settings, host).init(cancelled)

  private def closeQuietly(session: SandboxSession): Unit =
    try session.close()
    catch case NonFatal(_) => ()

  private def discardFuture(future: CompletableFuture[SandboxSession]): Unit =
    future.completeExceptionally(CancelledException())
    future.whenComplete: (session, _) =>
      if session != null then closeQuietly(session)

  private def launchWarmup(gen: Long, future: CompletableFuture[SandboxSession]): Unit =
    warmupPool.execute: () =>
      def stale: Boolean = state.get.generation != gen || future.isDone
      if stale then future.completeExceptionally(CancelledException())
      else
        try
          val created = start(() => stale)
          if stale || !future.complete(created) then closeQuietly(created)
        catch
          case _: InterruptedException => future.completeExceptionally(CancelledException())
          case NonFatal(e) => future.completeExceptionally(e)
          case e: Error =>
            future.completeExceptionally(e)
            throw e

  /** Start a session in the background; nothing happens when one exists or is already starting. */
  def warm(): Unit =
    import SandboxRepl.{Phase, State}
    val toLaunch = state.modify:
      case State(gen, Phase.Idle) =>
        val future = CompletableFuture[SandboxSession]()
        (State(gen, Phase.Warming(future)), Some((gen, future)))
      case other => (other, None)
    toLaunch.foreach((gen, future) => launchWarmup(gen, future))

  private def await(future: CompletableFuture[SandboxSession]): SandboxSession =
    try future.get().nn
    catch
      case _: InterruptedException | _: CancellationException => throw CancelledException()
      case e: ExecutionException =>
        e.getCause match
          case _: InterruptedException | _: CancelledException => throw CancelledException()
          case cause if cause != null => throw cause
          case _ => throw e

  /** The live session: the one warming in the background once it is ready (the status
    * line says so only if the wait is real), else one started now. */
  def ensure(): SandboxSession = session.filter(_.alive).getOrElse:
    import SandboxRepl.{Phase, State}
    if interrupted() then throw CancelledException()
    val (dead, adopted) = state.modify:
      case s @ State(_, Phase.Live(existing)) if existing.alive => (s, (None, Right(existing)))
      case State(gen, Phase.Live(dead)) =>
        val future = CompletableFuture[SandboxSession]()
        (State(gen + 1L, Phase.Starting(future)), (Some(dead), Left((gen + 1L, future, true))))
      case State(gen, Phase.Warming(future)) => (State(gen, Phase.Starting(future)), (None, Left((gen, future, false))))
      case s @ State(gen, Phase.Starting(future)) => (s, (None, Left((gen, future, false))))
      case State(gen, Phase.Idle) =>
        val future = CompletableFuture[SandboxSession]()
        (State(gen, Phase.Starting(future)), (None, Left((gen, future, true))))
    dead.foreach: old =>
      closeQuietly(old)
      host.stopMonitors()
      host.killProcesses()
    adopted match
      case Right(existing) => existing
      case Left((gen, future, shouldLaunch)) =>
        if shouldLaunch then launchWarmup(gen, future)
        if !future.isDone then onStatus(s"starting sandbox (${policy.mode.label} mode)")
        val created =
          try await(future)
          catch
            case e @ (_: Exception | _: Error) =>
              state.update:
                case State(g, Phase.Starting(f)) if (f eq future) && g == gen => State(g + 1L, Phase.Idle)
                case State(g, Phase.Starting(f)) if f eq future => State(g, Phase.Idle)
                case other => other
              discardFuture(future)
              throw e
        val installed: Either[SandboxSession, Option[SandboxSession]] = state.modify:
          case s @ State(_, Phase.Live(existing)) => (s, Right(Some(existing)))
          case State(g, Phase.Starting(f)) if (f eq future) && g == gen && !interrupted() =>
            (State(g, Phase.Live(created)), Left(created))
          case State(g, Phase.Starting(f)) if f eq future =>
            (State(g, Phase.Idle), Right(None))
          case other => (other, Right(None))
        installed match
          case Left(stored) => stored
          case Right(Some(existing)) =>
            if existing ne created then closeQuietly(created)
            existing
          case Right(None) =>
            closeQuietly(created)
            throw CancelledException()

  /** Discard the REPL (live or still warming) with its processes and monitors, and start
    * warming the next one, so a mode switch or `/new` costs the first tool call nothing
    * either. Returns `false`, with `failure` reported, when that fails. */
  def replace(failure: String): Boolean =
    try
      close()
      host.killProcesses()
      host.stopMonitors()
      warm()
      true
    catch
      case NonFatal(e) =>
        onError(s"$failure: ${Debug.message(e)}")
        Debug.trace(e)
        false

  def close(): Unit =
    import SandboxRepl.{Phase, State}
    val toDispose: Option[Either[CompletableFuture[SandboxSession], SandboxSession]] = state.modify:
      case State(gen, Phase.Warming(future)) => (State(gen + 1L, Phase.Idle), Some(Left(future)))
      case State(gen, Phase.Starting(future)) => (State(gen + 1L, Phase.Idle), Some(Left(future)))
      case State(gen, Phase.Live(current)) => (State(gen + 1L, Phase.Idle), Some(Right(current)))
      case State(gen, Phase.Idle) => (State(gen + 1L, Phase.Idle), None)
    toDispose.foreach:
      case Left(future) => discardFuture(future)
      case Right(current) => closeQuietly(current)

private[atc] object SandboxRepl:
  private[atc] enum Phase:
    case Idle
    case Warming(future: CompletableFuture[SandboxSession])
    case Starting(future: CompletableFuture[SandboxSession])
    case Live(session: SandboxSession)

  private[atc] final case class State(generation: Long, phase: Phase)
