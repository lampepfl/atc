package atc.concurrent

import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean

class StateRefSuite extends munit.FunSuite:
  private final case class Pair(left: Int, right: Int)

  test("get, set, getAndSet, update, and modify perform atomic immutable transitions"):
    val cell = StateRef(Pair(0, 0))
    assertEquals(cell.get, Pair(0, 0))
    assertEquals(cell.getAndSet(Pair(1, 1)), Pair(0, 0))
    assertEquals(cell.get, Pair(1, 1))
    assertEquals(cell.getAndUpdate(p => Pair(p.left + 1, p.right + 1)), Pair(1, 1))
    assertEquals(cell.updateAndGet(p => Pair(p.left + 2, p.right + 2)), Pair(4, 4))
    val claimed = cell.modify(p => (Pair(p.left + 1, p.right + 1), p.left))
    assertEquals(claimed, 4)
    assertEquals(cell.get, Pair(5, 5))

  test("no-op transitions preserve reference identity"):
    val initial = List("a", "b")
    val cell = StateRef(initial)
    val same = cell.updateAndGet(identity)
    assert(same eq initial)
    val result = cell.modify(cur => (cur, cur.size))
    assertEquals(result, 2)
    assert(cell.get eq initial)

  test("concurrent updates and reads never lose updates or observe torn snapshots"):
    val cell = StateRef(Pair(0, 0))
    def increment(p: Pair) = Pair(p.left + 1, p.right + 1)
    val threads = 8
    val perThread = 2000
    val pool = Executors.newFixedThreadPool(threads + 1)
    val start = CountDownLatch(1)
    val writersDone = CountDownLatch(threads)
    val torn = AtomicBoolean(false)
    val tickets = java.util.concurrent.ConcurrentHashMap.newKeySet[Int]().nn
    try
      // Continuous reader checking multi-field invariant `left == right`.
      pool.execute: () =>
        start.await()
        while writersDone.getCount > 0 do
          val snap = cell.get
          if snap.left != snap.right then torn.set(true)

      for _ <- 0 until threads do
        pool.execute: () =>
          start.await()
          var i = 0
          while i < perThread do
            val ticket = i % 3 match
              case 0 => cell.getAndUpdate(increment).left
              case 1 => cell.updateAndGet(increment).left - 1
              case _ => cell.modify(p => (increment(p), p.left))
            tickets.add(ticket)
            i += 1
          writersDone.countDown()

      start.countDown()
      assert(writersDone.await(15, TimeUnit.SECONDS))
      assert(!torn.get(), "reader observed a torn snapshot")
      assertEquals(cell.get, Pair(threads * perThread, threads * perThread))
      assertEquals(tickets.size(), threads * perThread)
    finally pool.shutdownNow()
