package atc.sandbox

import atc.{ReplAssertions, TestEnv}
import atc.perms.Decision

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.util.Using

/** Run separately as well as in the full suite: other compiler sessions can populate
  * Scala's shared wrapper-name table and hide a missing index after interruption. */
class ReplInterruptionSuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  test("a pattern that takes too long to match ends with the timeout, and the session goes on"):
    // Matching is host code, which the stop flag does not reach; the interrupt does.
    val env = TestEnv(prefix = "atc-slow-pattern")
    env.file("a" * 200, "")
    env.file("slow.txt", "a" * 200 + "\n")
    Using.resource(env.newSession(timeoutMs = Some(1500L))): session =>
      for code <- List("find(\".\", \"" + "*a" * 14 + "*b\")", "grep(\"slow.txt\", \"" + ".*a" * 14 + ".*b\")") do
        val slow = assertFails(session.run(code), "timed out")
        assert(!slow.render.contains("could not be stopped"), slow.render)
      assert(assertOk(session.run("1 + 1")).output.contains("2"))

  test("an interrupt returns although the evaluation is in host code that ignores it"):
    val env = TestEnv(prefix = "atc-interrupt-stuck")
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    env.decisions = List(Decision.AllowOnce)
    env.onRequest = _ =>
      entered.countDown()
      var released = false
      while !released do
        try released = release.await(10, TimeUnit.SECONDS)
        catch case _: InterruptedException => ()
    val result = AtomicReference[ExecutionResult]()
    try
      Using.resource(env.newSession()): session =>
        val caller = Thread(() => result.set(session.run("requestExec(List(\"test-stuck\"), \"stuck test\") { 1 }")))
        caller.setDaemon(true)
        caller.start()
        assert(entered.await(10, TimeUnit.SECONDS), "evaluation did not reach the permission boundary")
        session.interrupt()
        caller.join(5000)
        assert(!caller.isAlive, "the interrupt did not return within the stop grace")
        val stuck = assertFails(result.get().nn, "interrupted by the user")
        assert(stuck.render.contains("could not be stopped"), stuck.render)
    finally release.countDown()

  test("interruption preserves earlier definitions and permits new bindings"):
    val env = TestEnv(prefix = "atc-interrupt-state")
    val entered = CountDownLatch(1)
    env.decisions = List(Decision.AllowOnce)
    env.onRequest = _ => entered.countDown()
    val result = AtomicReference[ExecutionResult]()
    Using.resource(env.newSession()): session =>
      val caller = Thread(() =>
        result.set(session.run("requestExec(List(\"test-loop\"), \"interrupt test\") { while true do () }"))
      )
      caller.setDaemon(true)
      assertOk(session.run("val before = 40"))
      caller.start()
      assert(entered.await(10, TimeUnit.SECONDS), "evaluation did not reach the permission boundary")
      session.interrupt()
      caller.join(5000)
      assert(!caller.isAlive, "evaluation did not stop")
      assertFails(result.get().nn)
      assertOk(session.run("val after = before + 2"))
      assert(assertOk(session.run("after")).output.contains("42"))
