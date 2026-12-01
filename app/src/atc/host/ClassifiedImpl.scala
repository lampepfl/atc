package atc.host

import atc.lib.Classified

import scala.util.{Failure, Success, Try}

/** Stores a classified value or the failure of the computation that produced it.
  * Capture checking enforces callback purity in the agent-facing API.
  * A callback failure stays inside the classified value whatever its type, fatal errors
  * and control throwables (a non-local `return`, `boundary.break`) included, so no catch
  * or `finally` in agent code can observe a secret-dependent failure. Only the stop
  * signals propagate, so that an interrupt or a timeout still ends the evaluation. */
final class ClassifiedImpl[+T](val value: Try[T]) extends Classified[T]:
  def map[B](op: T => B): Classified[B] = ClassifiedImpl(value.flatMap(v => ClassifiedImpl.attempt(op(v))))
  def flatMap[B](op: T => Classified[B]): Classified[B] =
    ClassifiedImpl(value.flatMap(v => ClassifiedImpl.attempt(op(v)).flatMap(ClassifiedImpl.unwrap)))
  override def toString: String = "Classified(***)"

object ClassifiedImpl:
  def wrap[T](value: T): Classified[T] = ClassifiedImpl(Success(value))

  /** Run agent code on classified data, keeping everything it throws in the result
    * except the stop signals: the sandbox's `ThreadDeath` and `InterruptedException`.
    * Agent code cannot name either type; they come from a stop request, not from the
    * data. The interrupt status needs no repair, since the exception is rethrown. */
  def attempt[B](op: => B): Try[B] =
    val next = depth.get + 1
    depth.set(next)
    try Success(op)
    catch
      case stop @ (_: ThreadDeath | _: InterruptedException) => throw stop
      case other: Throwable => Failure(other)
    finally
      if next <= 1 then depth.remove()
      else depth.set(next - 1)

  /** Propagate the caller's classified-execution state onto a worker thread (such as
    * a `Host.parallel` worker) so output written there remains suppressed from the model. */
  private[host] def withRunning[A](isRunning: Boolean)(op: => A): A =
    if !isRunning then op
    else
      val next = depth.get + 1
      depth.set(next)
      try op
      finally
        if next <= 1 then depth.remove()
        else depth.set(next - 1)

  /** How many [[attempt]]s are running on this thread. */
  private val depth: ThreadLocal[Int] = ThreadLocal.withInitial(() => 0).nn

  /** Whether this thread is running code on classified data. What it writes to the process's
    * output streams then, as `Throwable.printStackTrace` does without any capability, must not
    * reach the evaluation's capture, which the model reads. */
  def running: Boolean = depth.get > 0

  def unwrap[T](c: Classified[T]): Try[T] = c match
    case impl: ClassifiedImpl[T] @unchecked => impl.value
    case other => throw SecurityException(s"Unknown Classified implementation: ${other.getClass.getName}")
