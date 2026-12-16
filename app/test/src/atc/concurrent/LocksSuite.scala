package atc.concurrent

import atc.concurrent.Locks.{withInterruptibleLock, withLock}

import java.util.concurrent.locks.ReentrantLock

class LocksSuite extends munit.FunSuite:
  test("nested lock helpers release only their own hold on failure"):
    val lock = ReentrantLock()
    val result = lock.withLock:
      intercept[IllegalStateException]:
        lock.withInterruptibleLock:
          assertEquals(lock.getHoldCount, 2)
          throw IllegalStateException("failed")
      lock.getHoldCount
    assertEquals(result, 1)
    assert(!lock.isLocked)

  test("an interrupted caller never enters the critical section"):
    val lock = ReentrantLock()
    var entered = false
    Thread.currentThread().interrupt()
    try
      lock.withInterruptibleLock:
        entered = true
      fail("expected interruption")
    catch case _: InterruptedException => ()
    finally Thread.interrupted()
    assert(!entered)
    assert(!lock.isLocked)
