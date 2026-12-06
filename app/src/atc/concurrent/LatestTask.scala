package atc.concurrent

import atc.{Debug, Threads}
import atc.concurrent.Locks.withLock

import java.util.concurrent.locks.ReentrantLock
import scala.annotation.tailrec
import scala.util.control.NonFatal

/** Single-worker, generation-guarded background runner that coalesces rapid
  * submissions to the newest job and discards stale results.
  *
  * At most one worker thread runs `compute` at a time and at most one pending
  * job waits, bounding concurrency even when `compute` ignores `Thread.interrupt()`.
  * `onClear` and `onResult` are serialized with generation changes so a stale
  * result can never overtake a subsequent `cancel()` or `submit()`. */
private[atc] final class LatestTask[In, Out](
  threadName: String,
  compute: (In, () => Boolean) => Out,
  onResult: Out => Unit,
  onClear: () => Unit = () => (),
  onError: Throwable => Unit = Debug.trace,
):
  private final case class Job(generation: Long, input: In)

  private val lock = ReentrantLock()
  @volatile private var generation: Long = 0L
  private var pending: Option[Job] = None
  private var worker: Option[Thread] = None

  /** Cancel any in-flight or pending job, bump the generation, and run `onClear()`. */
  def cancel(): Unit = lock.withLock:
    generation += 1L
    pending = None
    worker.filter(_.isAlive).foreach(_.interrupt())
    onClear()

  /** Advance the generation, run `onClear()`, evaluate `prepare` outside the lock,
    * and enqueue the job only if no newer `submit` or `cancel` arrived meanwhile. */
  def submit(prepare: => In): Unit =
    val gen = lock.withLock:
      generation += 1L
      pending = None
      onClear()
      generation
    val input = prepare
    lock.withLock:
      if generation == gen then
        pending = Some(Job(gen, input))
        worker.filter(_.isAlive) match
          case Some(current) => current.interrupt()
          case None =>
            // Platform daemon thread (at most one per runner): interrupting a virtual thread in
            // JDK 21+ `NioSocketImpl` I/O closes the underlying socket, which can disrupt a shared
            // HTTP/2 OkHttp connection (e.g. `InputPredictor` sharing a model client with `Agent`).
            val next = Threads.daemon(threadName)(() => work())
            worker = Some(next)
            next.start()

  @tailrec private def work(): Unit =
    val job = lock.withLock:
      val next = pending
      pending = None
      if next.isEmpty then worker = None
      next
    job match
      case Some(next) =>
        run(next)
        work()
      case None => ()

  private def run(job: Job): Unit =
    // Clear an interrupt meant for a previous job before running the next one.
    Thread.interrupted()
    val isStale = () => generation != job.generation
    if !isStale() then
      val outcome: Option[Out] =
        try Some(compute(job.input, isStale))
        catch
          case _: InterruptedException => None
          case NonFatal(e) =>
            onError(e)
            None
      outcome.foreach: result =>
        lock.withLock:
          if generation == job.generation then
            try onResult(result)
            catch case NonFatal(e) => onError(e)
