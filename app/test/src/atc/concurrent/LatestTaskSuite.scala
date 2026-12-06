package atc.concurrent

import atc.TestHelpers

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable.ListBuffer

class LatestTaskSuite extends munit.FunSuite:
  test("delivers result after onClear and discards stale results after cancel"):
    val events = ListBuffer[String]()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val runner = LatestTask[String, String](
      threadName = "atc-test-latest",
      compute = (in, _) =>
        if in == "slow" then
          entered.countDown()
          release.await(5, TimeUnit.SECONDS)
        s"done:$in"
      ,
      onResult = out => events.synchronized(events += out),
      onClear = () => events.synchronized(events += "clear"),
    )

    runner.submit("fast")
    TestHelpers.eventually("fast result")(events.synchronized(events.contains("done:fast")))
    assertEquals(events.synchronized(events.toList), List("clear", "done:fast"))

    events.synchronized(events.clear())
    runner.submit("slow")
    assert(entered.await(5, TimeUnit.SECONDS))
    runner.cancel()
    release.countDown()
    // Submit one more quick job to prove the worker finished the cancelled job cleanly.
    runner.submit("after")
    TestHelpers.eventually("post-cancel result")(events.synchronized(events.contains("done:after")))
    assertEquals(events.synchronized(events.toList), List("clear", "clear", "clear", "done:after"))

  test("coalesces rapid submits behind a single hung worker and runs only the newest"):
    val active = AtomicInteger(0)
    val maxActive = AtomicInteger(0)
    val calls = AtomicInteger(0)
    val firstEntered = CountDownLatch(1)
    val releaseFirst = CountDownLatch(1)
    val seen = ListBuffer[String]()
    val results = ListBuffer[String]()

    val runner = LatestTask[String, String](
      threadName = "atc-test-coalesce",
      compute = (in, _) =>
        val call = calls.incrementAndGet()
        val now = active.incrementAndGet()
        maxActive.updateAndGet(_.max(now))
        seen.synchronized(seen += in)
        try
          if call == 1 then
            firstEntered.countDown()
            while releaseFirst.getCount > 0 do
              try releaseFirst.await()
              catch case _: InterruptedException => ()
          s"res:$in"
        finally active.decrementAndGet()
      ,
      onResult = r => results.synchronized(results += r),
    )

    runner.submit("one")
    assert(firstEntered.await(5, TimeUnit.SECONDS))
    runner.submit("two")
    runner.submit("three")
    assertEquals(calls.get(), 1)
    assertEquals(maxActive.get(), 1)

    releaseFirst.countDown()
    TestHelpers.eventually("latest coalesced result")(results.synchronized(results.contains("res:three")))
    assertEquals(calls.get(), 2)
    assertEquals(maxActive.get(), 1)
    assertEquals(seen.synchronized(seen.toList), List("one", "three"))
    assertEquals(results.synchronized(results.toList), List("res:three"))

  test("cancel racing with prepare prevents stale submission"):
    val ran = AtomicInteger(0)
    val prepareEntered = CountDownLatch(1)
    val releasePrepare = CountDownLatch(1)
    val runner = LatestTask[String, String](
      threadName = "atc-test-prepare",
      compute = (in, _) => { ran.incrementAndGet(); in },
      onResult = _ => (),
    )

    val submitter = Thread(() =>
      runner.submit:
        prepareEntered.countDown()
        releasePrepare.await(5, TimeUnit.SECONDS)
        "stale"
    )
    submitter.setDaemon(true)
    submitter.start()
    assert(prepareEntered.await(5, TimeUnit.SECONDS))
    runner.cancel()
    releasePrepare.countDown()
    submitter.join(5000)
    assertEquals(ran.get(), 0)

  test("worker errors invoke onError and leave the runner usable"):
    val errors = ListBuffer[String]()
    val results = ListBuffer[String]()
    val runner = LatestTask[String, String](
      threadName = "atc-test-errors",
      compute = (in, _) => if in == "boom" then throw IllegalStateException("kaboom") else s"ok:$in",
      onResult = r => results.synchronized(results += r),
      onError = e => errors.synchronized(errors += Option(e.getMessage).getOrElse("")),
    )

    runner.submit("boom")
    TestHelpers.eventually("error reported")(errors.synchronized(errors.contains("kaboom")))
    runner.submit("recover")
    TestHelpers.eventually("recovered result")(results.synchronized(results.contains("ok:recover")))
    assertEquals(results.synchronized(results.toList), List("ok:recover"))
