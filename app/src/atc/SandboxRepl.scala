package atc

import atc.config.Config
import atc.host.Host
import atc.llm.CancelledException
import atc.perms.Policy
import atc.sandbox.{ReplSession, SandboxConfig}
import atc.ui.Tui

import java.util.concurrent.{ExecutionException, FutureTask}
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
  def this(config: Config, policy: => Policy, host: => Host, tui: Tui) =
    this(config, policy, host, tui.status, () => tui.isInterrupted, tui.error)
  @volatile private var live: Option[ReplSession] = None

  /** Background pre-warming task adopted by [[ensure]] or discarded by [[discardWarming]];
    * accessed on the main thread only. */
  private var warming: Option[FutureTask[ReplSession]] = None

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

  def interrupt(): Unit = live.foreach(_.interrupt())

  private def start(): ReplSession =
    ReplSession(SandboxConfig(config.safeMode, policy.mode, config.executionTimeoutMs), host).init()

  /** Start a session in the background; nothing happens when one exists or is already starting. */
  def warm(): Unit = if live.isEmpty && warming.isEmpty then
    val task = FutureTask[ReplSession](() => start())
    Threads.daemon("atc-sandbox-warmup")(task).start()
    warming = Some(task)

  /** Drop a session still starting in the background: a daemon thread closes it once it
    * is ready, so a mode switch does not wait for a compiler it no longer needs. */
  private def discardTask(task: FutureTask[ReplSession]): Unit =
    val discard = Threads.daemon("atc-sandbox-discard"): () =>
      try task.get().close()
      catch case _: InterruptedException | NonFatal(_) => ()
    discard.start()

  private def discardWarming(): Unit =
    warming.foreach: task =>
      warming = None
      discardTask(task)

  /** The live session: the one warming in the background once it is ready (the status
    * line says so only if the wait is real), else one started here and now. */
  def ensure(): ReplSession = live.getOrElse:
    val created = warming match
      case Some(task) =>
        warming = None
        if !task.isDone then onStatus(s"starting sandbox (${policy.mode.label} mode)")
        try task.get()
        catch
          case e: ExecutionException => throw Option(e.getCause).getOrElse(e)
          case _: InterruptedException =>
            discardTask(task)
            throw CancelledException()
      case None =>
        onStatus(s"starting sandbox (${policy.mode.label} mode)")
        try start()
        catch case _: InterruptedException => throw CancelledException()
    if interrupted() then
      created.close()
      throw CancelledException()
    live = Some(created)
    created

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
    discardWarming()
    live.foreach(_.close())
    live = None
