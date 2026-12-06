package atc

import atc.config.Config
import atc.llm.CancelledException
import atc.perms.Mode

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import java.util.concurrent.CopyOnWriteArrayList
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Lifecycle tests for [[SandboxRepl]]: background warmup, adoption without redundant status,
  * clean replacement across resets, and immediate interruption during startup. */
class SandboxReplSuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(3, "min")

  private def makeSandbox(
    env: TestEnv,
    interrupted: AtomicBoolean = AtomicBoolean(false),
    statuses: CopyOnWriteArrayList[String] = CopyOnWriteArrayList[String](),
    errors: CopyOnWriteArrayList[String] = CopyOnWriteArrayList[String](),
  ): SandboxRepl =
    SandboxRepl(
      config = Config(),
      policy = env.policy,
      host = env.host,
      onStatus = statuses.add(_),
      interrupted = () => interrupted.get(),
      onError = errors.add(_),
    )

  test("warm() prepares a session in the background and ensure() adopts it cleanly"):
    val env = TestEnv(prefix = "atc-sandbox-repl-warm")
    val statuses = CopyOnWriteArrayList[String]()
    val repl = makeSandbox(env, statuses = statuses)
    try
      repl.warm()
      val session = repl.ensure()
      assertEquals(repl.session, Some(session))
      assert(assertOk(session.run("20 + 22")).output.contains("42"))
      // Subsequent ensure() returns the exact same live session without extra status notices.
      val beforeStatuses = statuses.size()
      assert(repl.ensure() eq session)
      assertEquals(statuses.size(), beforeStatuses)
    finally repl.close()

  test("replace() closes the old session and warms a fresh isolated session"):
    val env = TestEnv(prefix = "atc-sandbox-repl-replace")
    val repl = makeSandbox(env)
    try
      val first = repl.ensure()
      assertOk(first.run("val onlyInFirst = 7"))
      assert(repl.replace("reset failed"))
      assertEquals(repl.session, None)
      assertFails(first.run("1 + 1"), "closed")
      env.policy.mode = Mode.ReadOnly
      val second = repl.ensure()
      assert(second ne first)
      assertFails(second.run("onlyInFirst"), "not found")
    finally repl.close()

  test("close() during warmup discards the pending session and allows clean restart"):
    val env = TestEnv(prefix = "atc-sandbox-repl-close-warm")
    val repl = makeSandbox(env)
    try
      repl.warm()
      repl.close()
      assertEquals(repl.session, None)
      val fresh = repl.ensure()
      assert(assertOk(fresh.run("3 * 7")).output.contains("21"))
    finally repl.close()

  test("interrupt() aborts an active ensure() promptly with CancelledException"):
    val env = TestEnv(prefix = "atc-sandbox-repl-interrupt")
    val interrupted = AtomicBoolean(false)
    val statuses = CopyOnWriteArrayList[String]()
    val repl = makeSandbox(env, interrupted = interrupted, statuses = statuses)
    try
      // Pre-cancelled ensure() fails immediately without starting a session.
      interrupted.set(true)
      intercept[CancelledException](repl.ensure())
      assertEquals(repl.session, None)

      // Mid-startup interrupt wakes ensure() up cleanly.
      interrupted.set(false)
      val error = AtomicReference[Throwable]()
      val caller = Thread(() =>
        try
          val _ = repl.ensure()
        catch case NonFatal(e) => error.set(e)
      )
      caller.setDaemon(true)
      caller.start()
      TestHelpers.eventually("ensure() to start waiting for sandbox", timeoutMs = 15_000L)(
        statuses.asScala.exists(_.contains("starting sandbox"))
      )
      interrupted.set(true)
      repl.interrupt()
      caller.join(10_000)
      assert(!caller.isAlive, "ensure() did not abort after interrupt()")
      assert(error.get().isInstanceOf[CancelledException], String.valueOf(error.get()))
      assertEquals(repl.session, None)
    finally repl.close()
