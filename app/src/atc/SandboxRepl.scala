package atc

import atc.config.Config
import atc.host.Host
import atc.llm.CancelledException
import atc.perms.Policy
import atc.sandbox.{ReplSession, SandboxConfig}

import java.util.concurrent.{
  CancellationException,
  CompletableFuture,
  ExecutionException,
  LinkedBlockingQueue,
  ThreadPoolExecutor,
  TimeUnit,
}
import scala.util.control.NonFatal

/** Manages the lifecycle of the sandboxed [[ReplSession]]. Pre-warms a session on a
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
  private val lock = Object()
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

  @volatile private var live: Option[ReplSession] = None
  @volatile private var generation: Long = 0L
  private var warming: Option[(Long, CompletableFuture[ReplSession])] = None
  private var activeFuture: Option[CompletableFuture[ReplSession]] = None

  /** Active REPL session, if initialized. */
  def session: Option[ReplSession] = live

  /** Pause the evaluation timeout clock around blocking user prompts and nested operations
    * that manage their own timeouts. Monitor ticks run independently and do not pause it. */
  def withClockPaused[T](body: => T): T =
    if Host.inMonitor then body
    else
      val current = live
      current.foreach(_.clock.pause())
      try body
      finally current.foreach(_.clock.resume())

  def interrupt(): Unit =
    val (active, currentLive) = lock.synchronized:
      val currentActive = activeFuture
      activeFuture = None
      if currentActive.isDefined then generation += 1
      (currentActive, live)
    active.foreach(discardFuture)
    currentLive.foreach(_.interrupt())

  private def start(cancelled: () => Boolean): ReplSession =
    ReplSession(SandboxConfig(config.safeMode, policy.mode, config.executionTimeoutMs), host).init(cancelled)

  private def closeQuietly(session: ReplSession): Unit =
    try session.close()
    catch case NonFatal(_) => ()

  private def discardFuture(future: CompletableFuture[ReplSession]): Unit =
    future.completeExceptionally(CancelledException())
    future.whenComplete: (session, _) =>
      if session != null then closeQuietly(session)

  private def submitWarmup(gen: Long): CompletableFuture[ReplSession] =
    val future = CompletableFuture[ReplSession]()
    warmupPool.execute: () =>
      if generation != gen || future.isDone then future.completeExceptionally(CancelledException())
      else
        try
          val created = start(() => generation != gen || future.isDone)
          if generation != gen || !future.complete(created) then closeQuietly(created)
        catch
          case _: InterruptedException => future.completeExceptionally(CancelledException())
          case NonFatal(e) => future.completeExceptionally(e)
          case e: Error =>
            future.completeExceptionally(e)
            throw e
    future

  /** Start a session in the background; nothing happens when one exists or is already starting. */
  def warm(): Unit = lock.synchronized:
    if live.isEmpty && warming.isEmpty then
      val gen = generation
      warming = Some((gen, submitWarmup(gen)))

  private def await(future: CompletableFuture[ReplSession]): ReplSession =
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
  def ensure(): ReplSession = live.getOrElse:
    if interrupted() then throw CancelledException()
    val adopted = lock.synchronized:
      live match
        case Some(existing) => Right(existing)
        case None =>
          val (gen, future) = warming match
            case Some((g, f)) if g == generation =>
              warming = None
              (g, f)
            case _ =>
              val g = generation
              (g, submitWarmup(g))
          activeFuture = Some(future)
          Left((gen, future))
    adopted match
      case Right(existing) => existing
      case Left((gen, future)) =>
        if !future.isDone then onStatus(s"starting sandbox (${policy.mode.label} mode)")
        val created =
          try await(future)
          catch
            case e @ (_: Exception | _: Error) =>
              lock.synchronized:
                if activeFuture.contains(future) then
                  activeFuture = None
                  if generation == gen then generation += 1
              discardFuture(future)
              throw e
        val result = lock.synchronized:
          if activeFuture.contains(future) then activeFuture = None
          live match
            case Some(existing) => Right(Some(existing))
            case None if generation == gen && !interrupted() =>
              live = Some(created)
              Left(created)
            case None => Right(None)
        result match
          case Left(stored) => stored
          case Right(Some(existing)) =>
            closeQuietly(created)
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
    val (oldWarming, oldActive, oldLive) = lock.synchronized:
      generation += 1
      val w = warming
      warming = None
      val a = activeFuture
      activeFuture = None
      val l = live
      live = None
      (w, a, l)
    oldWarming.foreach((_, f) => discardFuture(f))
    oldActive.foreach(discardFuture)
    oldLive.foreach(closeQuietly)
