package atc.host

import atc.{TextFiles, Threads}
import atc.concurrent.StateRef
import atc.lib.*

import java.util.Locale
import scala.collection.immutable.VectorMap
import scala.util.control.NonFatal

/** Monitors: agent code that runs in the background on a schedule and reports to the agent.
  * The type of `create` allows only `io` and what derives from it, so the monitor it makes
  * holds no `user` and no capability of a `request*` scope, only what it made itself; it acts
  * with the base scope, the configured permissions and the session grants. Each monitor has a
  * thread of its own, so one that never returns holds up no other. */
private[host] trait HostMonitors:
  self: Host =>

  /** The live monitors by id; ids are never reused within a host. */
  private val registry = StateRef(HostMonitors.Registry())

  /** The REPL evaluating agent code now, which a monitor added by that code keeps. */
  @volatile private[atc] var repl: MonitorRepl = MonitorRepl.Unattached

  private[host] def validateMonitor(schedule: Schedule): Unit =
    if schedule.everyMs < Host.MinMonitorIntervalMs then
      throw IllegalArgumentException(
        s"addMonitor: everyMs must be at least ${Host.MinMonitorIntervalMs} (got ${schedule.everyMs})"
      )
    if schedule.delayMs < 0 then throw IllegalArgumentException(s"addMonitor: delayMs must not be negative")
    if schedule.maxRuns < 0 then throw IllegalArgumentException(s"addMonitor: maxRuns must not be negative")
    checkMonitorRoom(registry.get)

  private def checkMonitorRoom(reg: HostMonitors.Registry): Unit =
    if reg.monitors.size >= Host.MaxMonitors then
      throw IllegalStateException(
        s"addMonitor: ${Host.MaxMonitors} monitors are already running (${reg.monitors.keys.map(id => s"m$id").mkString(", ")}); stopMonitor one first"
      )

  def addMonitor(name: String, schedule: Schedule)(using UserIO, IOCap)(create: () => Monitor): Int =
    validateMonitor(schedule)
    // Agent code, run in the snippet that adds the monitor: what it throws reaches that snippet.
    val made = create()
    val added = registry.modify: reg =>
      checkMonitorRoom(reg) // a `parallel` task may have added one meanwhile
      val currentRepl = repl
      if !currentRepl.readyForMonitor() then
        throw IllegalStateException("addMonitor: the sandbox session is closed")
      val id = reg.nextId + 1
      val monitor = HostMonitors.Scheduled(id, name, schedule.maxRuns, made, currentRepl)
      (HostMonitors.Registry(reg.monitors.updated(id, monitor), id), monitor)
    val thread = Threads.startVirtual(s"atc-monitor-m${added.id}")(() =>
      monitorLoop(added, schedule.delayMs, schedule.everyMs)
    )
    added.attachThread(thread)
    reportBackground()
    added.id

  def monitors(using UserIO): List[MonitorInfo] = runningMonitors

  private[host] def monitorCount: Int = registry.get.monitors.size

  /** Live monitor IDs (`m1`, `m2`, ...), for `/monitors stop` Tab completion. */
  private[atc] def runningMonitorIds: List[String] =
    registry.get.monitors.keys.map(id => s"m$id").toList

  /** Live monitor snapshots for structured UI inspection. */
  private[atc] def runningMonitors: List[MonitorInfo] =
    registry.get.monitors.values.toList.map(_.info)

  def stopMonitor(id: Int)(using UserIO): Unit =
    val reg = registry.get
    reg.monitors.get(id) match
      case Some(m) => end(m)
      case None =>
        if !(id >= 1 && id <= reg.nextId) then throw IllegalArgumentException(s"stopMonitor: there is no monitor m$id")

  private def takeAllMonitors(): List[HostMonitors.Scheduled] =
    registry.modify(reg => (reg.copy(monitors = VectorMap.empty), reg.monitors.values.toList))

  /** Stop every monitor: the REPL that compiled them is going away, or ATC is. */
  private[atc] def stopMonitors(): Unit =
    val all = takeAllMonitors()
    all.foreach(shutdownMonitor)
    if all.nonEmpty then reportBackground()

  /** `/monitors`: one line per monitor. */
  private[atc] def monitorSummary: String =
    val live = registry.get.monitors
    if live.isEmpty then "no monitor is running"
    else
      live.values
        .map: m =>
          val info = m.info
          val failed = info.lastError.fold("")(error => s"  last run failed: $error")
          s"m${info.id}  ${info.name}  (${info.runs} run${if info.runs == 1 then "" else "s"})$failed"
        .mkString("\n")

  /** `/monitors stop`: `m2`, `2`, or `all`. `Right` when monitors were stopped, `Left` when none was. */
  private[atc] def stopMonitorsByUser(ref: String): Either[String, String] =
    ref.trim.toLowerCase(Locale.ROOT) match
      case "" => Left("/monitors stop m<number> stops one monitor; /monitors stop all stops every one")
      case "all" =>
        val all = takeAllMonitors()
        all.foreach(shutdownMonitor)
        if all.isEmpty then Left("no monitor is running")
        else
          reportBackground()
          Right(s"stopped ${all.map(m => s"m${m.id}").mkString(", ")}")
      case value =>
        value.stripPrefix("m").toIntOption.flatMap(registry.get.monitors.get) match
          case Some(m) =>
            end(m)
            Right(s"stopped m${m.id} (${m.name})")
          case None => Left(s"no running monitor '$ref' (see /monitors)")

  private def shutdownMonitor(m: HostMonitors.Scheduled): Unit =
    // Interrupts a run or sleep in progress; a loop in agent code ends only with the REPL's stop flag.
    m.stop()
    m.monitor match
      case closeable: AutoCloseable =>
        Threads.startVirtual("atc-monitor-release")(() =>
          try closeable.close()
          catch case NonFatal(_) => ()
        )
      case _ => ()

  private def end(m: HostMonitors.Scheduled): Unit =
    val removed = registry.modify: reg =>
      if reg.monitors.contains(m.id) then (reg.copy(monitors = reg.monitors - m.id), true)
      else (reg, false)
    shutdownMonitor(m)
    if removed then reportBackground()

  private def monitorLoop(m: HostMonitors.Scheduled, delayMs: Long, everyMs: Long): Unit =
    try
      if delayMs > 0L then Thread.sleep(delayMs)
      while !m.isStopped do
        run(m)
        if !m.isStopped then Thread.sleep(everyMs)
    catch case _: InterruptedException => ()

  /** One run. Nothing may escape: an unhandled error would exit the monitor loop silently. */
  private def run(m: HostMonitors.Scheduled): Unit =
    if !m.isStopped then
      if !m.repl.readyForMonitor() then end(m)
      else
        HostMonitors.current.set(m.id)
        val outcome =
          try
            m.monitor.run(text => if !m.isStopped then output.monitorMessage(m.id, m.name, HostMonitors.capped(text)))
            HostMonitors.RunOutcome.Succeeded
          catch
            case stop if Threads.isStopSignal(stop) => HostMonitors.RunOutcome.Stopped
            case other: Throwable =>
              // Describe the error while `HostMonitors.current` is still set so a custom
              // `getMessage` writing to `System.err` stays silenced.
              HostMonitors.RunOutcome.Failed(HostMonitors.describe(other))
          finally
            HostMonitors.current.remove()
            Thread.interrupted()
        outcome match
          case HostMonitors.RunOutcome.Stopped => ()
          case result if !m.isStopped =>
            try settle(m, result)
            catch case NonFatal(e) => atc.Debug.trace(e)
          case _ => ()

  private def settle(m: HostMonitors.Scheduled, outcome: HostMonitors.RunOutcome): Unit =
    val runs = outcome match
      case HostMonitors.RunOutcome.Succeeded =>
        m.failures = 0
        m.recordSuccess()
      case HostMonitors.RunOutcome.Failed(error) =>
        m.failures += 1
        val count = m.recordFailure(error)
        if m.failures >= Host.MaxMonitorFailures then
          output.monitorMessage(m.id, m.name, s"[stopped after ${m.failures} failed runs in a row] $error")
          end(m)
        else if m.failures == 1 then output.monitorMessage(m.id, m.name, s"[run $count failed] $error")
        count
      case HostMonitors.RunOutcome.Stopped => m.info.runs
    if !m.isStopped && m.maxRuns > 0 && runs >= m.maxRuns then
      output.monitorEvent(m.id, s"finished after $runs run${if runs == 1 then "" else "s"}")
      end(m)

private[atc] object HostMonitors:
  private[host] final case class Registry(
    monitors: VectorMap[Int, Scheduled] = VectorMap.empty,
    nextId: Int = 0,
  )

  private[host] enum RunOutcome:
    case Stopped, Succeeded
    case Failed(error: String)

  /** The monitor whose run the current thread serves, 0 for none. `parallel` hands it to its workers. */
  private[atc] val current: ThreadLocal[Int] = ThreadLocal.withInitial(() => 0).nn

  private final case class MonitorState(
    stopped: Boolean = false,
    runs: Int = 0,
    lastError: Option[String] = None,
    thread: Option[Thread] = None,
  )

  /** An added monitor: the agent's `Monitor`, its virtual thread and what its runs came to. */
  private[host] final class Scheduled(
    val id: Int,
    val name: String,
    val maxRuns: Int,
    val monitor: Monitor,
    val repl: MonitorRepl,
  ):
    private val state = StateRef(MonitorState())
    /** Failed runs in a row; touched by the monitor's own virtual thread only. */
    var failures = 0

    def isStopped: Boolean = state.get.stopped

    def attachThread(thread: Thread): Unit =
      val alreadyStopped = state.modify(s => (s.copy(thread = Some(thread)), s.stopped))
      if alreadyStopped then thread.interrupt()

    def stop(): Unit =
      val thread = state.modify(s => (s.copy(stopped = true), s.thread))
      thread.foreach(_.interrupt())

    def recordSuccess(): Int =
      state.updateAndGet(s => s.copy(runs = s.runs + 1, lastError = None)).runs

    def recordFailure(error: String): Int =
      state.updateAndGet(s => s.copy(runs = s.runs + 1, lastError = Some(error))).runs

    def info: MonitorInfo =
      val s = state.get
      MonitorInfo(id, name, s.runs, s.lastError)

  /** A message longer than this is cut, with a marker. */
  val MaxMessageChars: Int = 4000

  private def capped(text: String): String =
    if text.length <= MaxMessageChars then text
    else
      val kept = TextFiles.takeChars(text, MaxMessageChars)
      kept + s" ... [${text.length - kept.length} more characters]"

  /** What a failed run threw. Its message is agent code, which may itself fail. */
  private def describe(e: Throwable): String =
    val message =
      try Option(e.getMessage).filter(_.nonEmpty)
      catch
        case stop if Threads.isStopSignal(stop) => None
        case _: Throwable => None
    capped(e.getClass.getName.nn + message.fold("")(": " + _))

/** The output port of a monitor's run. What it changes is shown as its own event, not in
  * the agent's open tool block; its commands are not shown live and do not pause the clock
  * of an evaluation that runs meanwhile. Process events are shown as for the agent. */
private[host] final class MonitorOutput(monitorId: Int, ports: HostOutput) extends HostOutput:
  def print(agentText: String, userText: String): Unit = () // needs `UserIO`, which a monitor lacks
  override def fileChanged(change: FileChange): Unit =
    ports.monitorEvent(monitorId, s"${change.path}: ${change.summary}")
  override def processStarted(id: Int, commandLine: String): Unit = ports.processStarted(id, commandLine)
  override def processInput(id: Int, text: String): Unit = ports.processInput(id, text)
  override def processExited(id: Int, exitCode: Int): Unit = ports.processExited(id, exitCode)
  override def monitorMessage(id: Int, name: String, text: String): Unit = ports.monitorMessage(id, name, text)
  override def monitorEvent(id: Int, text: String): Unit = ports.monitorEvent(id, text)
  override def backgroundChanged(processes: Int, monitors: Int): Unit = ports.backgroundChanged(processes, monitors)
