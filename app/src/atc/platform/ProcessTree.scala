package atc.platform

import java.util.concurrent.{ConcurrentHashMap, CopyOnWriteArrayList, TimeUnit}
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Process-tree teardown (descendants + roots, graceful then forced) and a shared
  * JVM shutdown-hook registry so spawned commands and CLI subprocesses cannot outlive ATC. */
private[atc] object ProcessTree:
  private val live = ConcurrentHashMap.newKeySet[java.lang.Process]().nn
  private val shutdownHooks = CopyOnWriteArrayList[() => Unit]()

  private lazy val hookInstalled: Boolean =
    try
      java.lang.Runtime.getRuntime.nn.addShutdownHook(
        Thread(() =>
          try terminateAll(live.asScala.toList, graceMs = 1000L)
          catch case NonFatal(_) => ()
          shutdownHooks.asScala.foreach: hook =>
            try hook()
            catch case NonFatal(_) => ()
        )
      )
    catch case _: IllegalStateException => ()
    true

  /** Register `process` to be terminated on JVM exit if still alive. */
  def track(process: java.lang.Process): Unit =
    val _ = hookInstalled
    live.add(process)
    ()

  /** Register every stage in `processes` for JVM-exit cleanup. */
  def trackAll(processes: Iterable[java.lang.Process]): Unit =
    val _ = hookInstalled
    processes.foreach(live.add)

  /** Stop tracking `process` once it has exited or been terminated. */
  def untrack(process: java.lang.Process): Unit =
    live.remove(process)
    ()

  /** Stop tracking every stage in `processes`. */
  def untrackAll(processes: Iterable[java.lang.Process]): Unit =
    processes.foreach(live.remove)

  /** Register a best-effort cleanup callback executed on JVM shutdown after tracked processes stop. */
  def onShutdown(cleanup: () => Unit): Unit =
    val _ = hookInstalled
    shutdownHooks.add(cleanup)
    ()

  /** Snapshot all current descendants of `process` without throwing if the process has already exited. */
  def descendants(process: java.lang.Process): List[ProcessHandle] =
    try Using.resource(process.descendants().nn)(_.iterator().nn.asScala.toList)
    catch case NonFatal(_) => Nil

  /** Terminate `process` and its descendants, waiting up to `graceMs` before force-killing survivors. */
  def terminate(process: java.lang.Process, graceMs: Long = 1000L): Unit =
    terminateAll(List(process), graceMs)

  /** Terminate every descendant and root across `processes`, wait once up to `graceMs` for
    * graceful exit across the whole batch, then force-kill anything still alive. */
  def terminateAll(processes: Iterable[java.lang.Process], graceMs: Long = 1000L): Unit =
    val targets = processes.toList
    if targets.nonEmpty then
      val snapshots = targets.map(p => (p, descendants(p)))
      snapshots.foreach: (process, children) =>
        children.reverse.foreach(destroyQuietly)
        try process.destroy()
        catch case NonFatal(_) => ()
      val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(math.max(0L, graceMs))
      var interrupted = false
      def anyAlive: Boolean =
        snapshots.exists((process, children) => process.isAlive || children.exists(_.isAlive))
      while !interrupted && anyAlive && System.nanoTime() - deadline < 0 do
        try Thread.sleep(20)
        catch case _: InterruptedException => interrupted = true
      snapshots.foreach: (process, children) =>
        val remaining = (children ++ descendants(process)).distinct
        remaining.reverse.filter(_.isAlive).foreach(destroyForciblyQuietly)
        if process.isAlive then
          try process.destroyForcibly()
          catch case NonFatal(_) => ()
        live.remove(process)
      if interrupted then Thread.currentThread().interrupt()

  private def destroyQuietly(handle: ProcessHandle): Unit =
    try
      handle.destroy()
      ()
    catch case NonFatal(_) => ()

  private def destroyForciblyQuietly(handle: ProcessHandle): Unit =
    try
      handle.destroyForcibly()
      ()
    catch case NonFatal(_) => ()
