package atc.concurrent

import java.util.concurrent.atomic.AtomicReference
import scala.annotation.tailrec

/** Lock-free atomic cell holding an immutable state snapshot `S`.
  *
  * Transitions (`update`, `modify`, ...) must be pure because CAS loops may
  * retry on contention. Side effects (closing handles, invoking callbacks,
  * emitting UI events) should be returned from `modify` and executed after the
  * transition commits, never inside `f`. */
private[atc] final class StateRef[S](initial: S):
  private val ref = AtomicReference[S](initial)

  /** Current immutable snapshot. */
  def get: S = ref.get().nn

  /** Replace the snapshot unconditionally. */
  def set(next: S): Unit = ref.set(next)

  /** Replace the snapshot unconditionally and return the previous one. */
  def getAndSet(next: S): S = ref.getAndSet(next).nn

  /** Atomically apply `f` and return the previous snapshot. */
  def getAndUpdate(f: S => S): S =
    @tailrec def loop(): S =
      val current = ref.get().nn
      val next = f(current)
      if sameRef(next, current) || ref.compareAndSet(current, next) then current
      else loop()
    loop()

  /** Atomically apply `f` and return the updated snapshot. */
  def updateAndGet(f: S => S): S =
    @tailrec def loop(): S =
      val current = ref.get().nn
      val next = f(current)
      if sameRef(next, current) || ref.compareAndSet(current, next) then next
      else loop()
    loop()

  /** Atomically apply `f`, discarding the resulting snapshot. */
  def update(f: S => S): Unit =
    val _ = updateAndGet(f)

  /** Atomically compute `(nextState, result)` from the current snapshot and return `result`. */
  def modify[A](f: S => (S, A)): A =
    @tailrec def loop(): A =
      val current = ref.get().nn
      val (next, result) = f(current)
      if sameRef(next, current) || ref.compareAndSet(current, next) then result
      else loop()
    loop()

  private inline def sameRef(a: S, b: S): Boolean =
    a.asInstanceOf[AnyRef] eq b.asInstanceOf[AnyRef]
