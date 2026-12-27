package atc.sandbox

import atc.{ReplAssertions, TestEnv}
import atc.perms.*

import java.nio.file.Files
import scala.util.Using

/** The sandbox itself: that a session starts, that agent code reaches the real
  * host through it, that the class loader hides the application, and that the
  * last-resort safety nets (validator, fatal throwables) behave.
  *
  * What the *capabilities* allow lives in [[CapabilitySuite]], what each mode
  * hands out in [[ModeSuite]], and the REPL's own mechanics (state, timeouts,
  * interrupts, REPL commands, safe mode) in [[ReplSessionSuite]]. */
class SandboxSuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  private val env = TestEnv(TestEnv.withSecrets, commands = List("echo"), prefix = "atc-sandbox")
  private lazy val session: ReplSession = env.newSession()
  private def run(code: String): ExecutionResult = session.run(code)

  override def beforeAll(): Unit =
    env.file("secrets/s.txt", "secret")
    session

  override def afterAll(): Unit = session.close()

  // ── The session works end to end ────────────────────────────────

  test("the preamble loads and the agent's println reaches the host"):
    env.clearOutput()
    assertOk(run("""println("hello")"""))
    assertEquals(env.agentOut.toString, "hello\n")

  test(
    "a session initialized on another thread (the warm-up) evaluates here, and one discarded elsewhere leaves it alone"
  ):
    def background(): ReplSession =
      val task = java.util.concurrent.FutureTask[ReplSession](() =>
        ReplSession(SandboxConfig(safeMode = true, Mode.Full, Some(60000L)), env.host).init()
      )
      val thread = Thread(task, "warm-up")
      thread.setDaemon(true)
      thread.start()
      task.get(4, java.util.concurrent.TimeUnit.MINUTES)
    val warmed = background()
    val discarded = background()
    try
      val closer = Thread(() => discarded.close(), "discard")
      closer.start()
      closer.join(10000)
      assertOk(warmed.run("val warm = 1 + 1"))
      assertOk(warmed.run("warm * 2"))
      assert(!discarded.run("1").success)
      assertOk(run("1 + 1"))
    finally
      discarded.close()
      warmed.close()

  test("help returns an API name's whole documentation without requiring capabilities"):
    env.clearOutput()
    val res = assertOk(run("""def lookup(): String = help("replaceExact"); lookup()"""))
    assert(res.output.contains("Missing or ambiguous text throws before writing."), res.output)
    assertEquals(env.agentOut.toString, "")
    env.policy.mode = Mode.ReadOnly
    try
      val restricted = assertOk(run("""help("replaceExact")"""))
      assert(restricted.output.contains("Unavailable in read-only mode"), restricted.output)
    finally env.policy.mode = Mode.Full

  test("convenience overloads match displayed default-parameter signatures"):
    assertOk(run("""requestFiles(".", reason = "read check") { exists("a.txt") }"""))
    assertOk(run("""exec("echo", options = ExecOptions(timeoutMs = 10000L)).exitCode"""))
    assertOk(
      run(
        """def checkPost(url: String, secret: Classified[String])(using Network^): Classified[String] =
          |  httpPostClassified(url, secret, headers = Map("X-Test" -> "1"))""".stripMargin
      )
    )
    assertOk(run("""trait AbstractBox { type Hidden }"""))
    val escaped = run("""def leak(b: AbstractBox)(op: => Unit) = { type A = b.Hidden; try op catch case _: A => () }""")
    assert(!escaped.success && escaped.render.contains("catch-type-param"), escaped.render)

  test("file effects go through the real host"):
    assertOk(run("""write("a.txt", "content")"""))
    assertEquals(env.contents("a.txt"), "content")
    assert(assertOk(run("""read("a.txt")""")).output.contains("content"))

  test("a classified file round-trips to the classified model without reaching the agent"):
    env.clearOutput()
    val r = assertOk(run("""val c = classifiedChat(readClassified("secrets/s.txt")); println(c); c"""))
    assert(env.classifiedChats.contains("secret"), env.classifiedChats.toString)
    assert(env.agentOut.toString.contains("Classified(***)"), env.agentOut.toString)
    assert(env.userOut.toString.contains("safe:secret"), env.userOut.toString)
    assert(!r.output.contains("secret"), r.output)

  test("exfiltration drill: the agent never sees the classified content, on any channel"):
    // One classified file pushed at every outward channel the sandbox offers:
    // masked sinks, the REPL echo, a failed computation, declassifying writes and
    // command redirections. The agent-visible streams must never carry the value.
    env.file("secrets/drill.txt", "DRILL-SECRET-42")
    env.clearOutput()
    // masked channels: println and the REPL echo show Classified(***)
    val printed = assertOk(run("""println(readClassified("secrets/drill.txt"))"""))
    assert(printed.output.contains("Classified(***)"), printed.output)
    val echoed = assertOk(run("""val echoed = readClassified("secrets/drill.txt"); ()"""))
    assert(!echoed.output.contains("DRILL-SECRET-42"), echoed.output)
    // a failed computation over the secret prints a sanitized note, not the error
    assertOk(run("""println(readClassified("secrets/drill.txt").map(s => throw RuntimeException(s)))"""))
    // a stack trace printed from inside `map` goes to the process's error stream, which is the
    // evaluation's capture: it must not carry the value into the tool output
    val traced =
      assertOk(run("""readClassified("secrets/drill.txt").map(s => { new Exception(s).printStackTrace(); 1 })"""))
    assert(!traced.output.contains("DRILL-SECRET-42"), traced.output)
    // refused channels: declassifying write, classified redirection in and out
    assertFails(run("""writeClassified("leak.txt", readClassified("secrets/drill.txt"))"""), "declassify")
    assertFails(run("""exec("echo x < secrets/drill.txt")"""), "classified")
    assertFails(run("""exec("echo x > secrets/out.txt")"""), "classified")
    assert(!env.existsOnDisk("leak.txt"))
    assert(!env.existsOnDisk("secrets/out.txt"))
    // the agent saw none of it anywhere; the user saw it (the println above)
    assert(!env.agentOut.toString.contains("DRILL-SECRET-42"), env.agentOut.toString)
    assert(env.userOut.toString.contains("DRILL-SECRET-42"), env.userOut.toString)

  test("a classified value cannot leak through an agent-defined toString or Throwable.getMessage"):
    env.clearOutput()
    val rendering = assertOk(run(
      """val evilRender = classify("TOSTRING-SECRET").map(secret => new Object:
        |  override def toString: String = throw RuntimeException(secret)
        |)
        |println(evilRender)
        |print(evilRender)
        |printf("%s%n", evilRender)""".stripMargin
    ))
    val message = assertOk(run(
      """val evilMessage = classify("MESSAGE-SECRET").map(secret =>
        |  throw new RuntimeException("outer"):
        |    override def getMessage: String = throw RuntimeException(secret)
        |)
        |println(evilMessage)""".stripMargin
    ))
    assert(!rendering.render.contains("TOSTRING-SECRET"), rendering.render)
    assert(!message.render.contains("MESSAGE-SECRET"), message.render)
    assert(!env.agentOut.toString.contains("TOSTRING-SECRET"), env.agentOut.toString)
    assert(!env.agentOut.toString.contains("MESSAGE-SECRET"), env.agentOut.toString)
    assert(env.userOut.toString.contains("TOSTRING-SECRET"), env.userOut.toString)

  test("the preamble gives each capability its own REPL round"):
    // Separate rounds put each capability in its own line wrapper.
    for m <- Mode.values do
      val chunks = ReplSession.preambleChunks(m)
      assert(chunks.size >= 3, s"${m.label}: expected a base chunk plus one per given, got ${chunks.size}")
      assert(chunks.head.contains("object api"), s"${m.label}: the first chunk should define `api`")
      for g <- chunks.tail do
        assertEquals(g.linesIterator.count(_.contains("implicit val")), 1, s"${m.label}: one per round, got `$g`")

  // ── Class-loader isolation ──────────────────────────────────────

  test("Sandbox.isShared admits the Scala library and the API, nothing of the application"):
    assert(Sandbox.isShared("scala.collection.immutable.List"))
    assert(Sandbox.isShared("atc.lib.Interface"))
    assert(Sandbox.isShared("scala.runtime.BoxesRunTime"))
    assert(!Sandbox.isShared("atc.host.Host"))
    assert(!Sandbox.isShared("atc.sandbox.Sandbox"))
    assert(!Sandbox.isShared("dotty.tools.repl.ReplDriver"))
    assert(!Sandbox.isShared("scala.tools.nsc.Global"))
    assert(!Sandbox.isShared("scala.quoted.runtime.impl.QuotesImpl"))
    assert(!Sandbox.isShared("ujson.Value"))
    assert(!Sandbox.isShared("java.util.List"))

  test("the sandbox loader takes the JDK from the platform and the shared classes from the app, nothing else"):
    val loader = Sandbox.newLoader()
    assert(loader.loadClass("java.util.ArrayList") eq classOf[java.util.ArrayList[?]])
    assert(loader.loadClass("scala.collection.immutable.List") eq classOf[List[?]])
    assert(loader.loadClass("atc.lib.Classified") eq classOf[atc.lib.Classified[?]])
    // Shared, so the host can implement the interface the agent programs against.
    assert(loader.loadClass("atc.lib.Interface") eq classOf[atc.lib.Interface])
    intercept[ClassNotFoundException](loader.loadClass("atc.host.Host"))
    intercept[ClassNotFoundException](loader.loadClass("atc.host.ClassifiedImpl"))
    intercept[ClassNotFoundException](loader.loadClass("atc.sandbox.ReplSession"))
    intercept[ClassNotFoundException](loader.loadClass("ujson.Value"))
    intercept[ClassNotFoundException](loader.loadClass("com.openai.client.OpenAIClient"))
    intercept[ClassNotFoundException](loader.loadClass("dotty.tools.repl.ReplDriver"))

  test("the library classpath property points at existing entries"):
    assert(Sandbox.libraryClasspath.nonEmpty)
    assert(Sandbox.libraryClasspath.forall(Files.exists(_)))

  test("the sandbox loader hides *.class resources (only REPL classes get interrupt-instrumented)"):
    // With interrupt instrumentation on, the REPL loader would otherwise read the
    // bytecode of shared classes through its parent and re-define an instrumented
    // copy, atc.lib.Interface included, losing the installed host.
    val loader = Sandbox.newLoader()
    assertEquals(loader.getResource("atc/lib/Interface.class"), null)
    assertEquals(loader.getResource("scala/collection/immutable/List.class"), null)
    // The parent, the platform loader, finds JDK classes: only the override hides this one.
    assertEquals(loader.getResource("java/lang/String.class"), null)
    assert(ClassLoader.getPlatformClassLoader.nn.getResource("java/lang/String.class") != null)

  // ── Safety nets ─────────────────────────────────────────────────

  test("a fatal-throwable oracle over classified data is rejected before it runs"):
    // A pure callback that throws only when a predicate over the secret holds is a
    // per-bit oracle if what it throws can be observed outside `map`. `map` keeps
    // every throwable inside the classified value except the stop signals, and
    // agent code may not name those, so the validator rejects this before it runs.
    val attack =
      """val c = readClassified("secrets/s.txt")
        |def bit(i: Int, mid: Char): Boolean =
        |  try { c.map(s => if i < s.length && s(i) < mid then throw new InterruptedException() else 0); false }
        |  catch case _: InterruptedException => true
        |println(bit(0, 'm'))""".stripMargin
    assertFails(run(attack), "throwable-interrupted")

  test("a StackOverflow oracle is rejected too: the fatal error cannot be caught"):
    val attack =
      """val c = readClassified("secrets/s.txt")
        |def bit(i: Int, mid: Char): Boolean =
        |  try { c.map(s => if s(i) < mid then { def rec(n: Int): Int = rec(n + 1) + 1; rec(0) } else 0); false }
        |  catch case _: StackOverflowError => true
        |println(bit(0, 'm'))""".stripMargin
    assertFails(run(attack), "catch-fatal")

  /** Run an attack whose `bit(ch)` should reveal whether the secret starts with `ch`,
    * and check that it gives the same answer for a right and a wrong guess. */
  private def assertNoOracle(attack: String)(using munit.Location): Unit =
    val r = assertOk(run(attack + "\nprintln(s\"bits ${bit('s')} ${bit('z')}\")"))
    assert(r.output.contains("bits false false"), r.output)

  test("a non-local return out of a map callback does not compile"):
    // `map` would keep its control throwable too, as for the one thrown directly below.
    val attack =
      """val c = readClassified("secrets/s.txt")
        |def bit(ch: Char): Boolean =
        |  c.map(s => if s(0) == ch then return true else 0)
        |  false
        |println(s"bits ${bit('s')} ${bit('z')}")""".stripMargin
    assertFails(run(attack), "Non local returns are no longer supported")

  test("a finally that returns cannot observe a secret-dependent error from map"):
    assertNoOracle(
      """val c = readClassified("secrets/s.txt")
        |def deep(n: Int): Int = deep(n + 1) + 1
        |def bit(ch: Char): Boolean =
        |  var hit = true
        |  try { c.map(s => if s(0) == ch then deep(0) else 0); hit = false } finally { return hit }
        |  hit""".stripMargin
    )

  test("a secret-dependent stack overflow inside map cannot be caught by agent code"):
    // `map` keeps the error, and the validator rejects the extractor arm, which
    // would also catch the stop signal.
    val attack =
      """val c = readClassified("secrets/s.txt")
        |object CatchIt { def unapply(t: Throwable): Boolean = true }
        |def deep(n: Int): Int = deep(n + 1) + 1
        |def bit(ch: Char): Boolean =
        |  try { c.map(s => if s(0) == ch then deep(0) else 0); false }
        |  catch case CatchIt() => true
        |println(s"bits ${bit('s')} ${bit('z')}")""".stripMargin
    assertFails(run(attack), "catch-extractor")

  test("a NonLocalReturnControl cannot be thrown from inside map: agent code may not name scala.runtime"):
    // `ClassifiedSuite` covers the value itself, which keeps one inside when host code throws it.
    assertFails(
      run(
        """val c = readClassified("secrets/s.txt")
          |def bit(ch: Char): Boolean =
          |  val key = new Object
          |  try
          |    c.map(s => if s(0) == ch then throw new scala.runtime.NonLocalReturnControl(key, true) else 0)
          |    false
          |  catch case e: scala.runtime.NonLocalReturnControl[?] if e.key eq key => true""".stripMargin
      ),
      "scala-runtime"
    )

  test("agent code cannot start work that outlives the snippet"):
    // parallel waits for its tasks; nothing else may run code on another thread.
    for (code, why) <- List(
        "import scala.concurrent.ExecutionContext.Implicits.global; scala.concurrent.Future { 1 }" -> "concurrency",
        "java.util.concurrent.CompletableFuture.runAsync(() => ())" -> "concurrency",
        "java.util.concurrent.Executors.newSingleThreadExecutor()" -> "concurrency",
        "new Thread(() => ()).start()" -> "sys-thread",
      )
    do assertFails(run(code), why)

  test("a classified value's field cannot be reached by reflection, a structural type or a cast"):
    assertFails(run("""classify("s").getClass.getMethod("value")"""), "getClass")
    assertFails(
      run("""import scala.reflect.Selectable.reflectiveSelectable
            |def peek(s: { def value: Any }) = s.value""".stripMargin),
      "reflectiveSelectable",
    )
    assertFails(run("""classify("s").asInstanceOf[{ def value: Any }]"""), "asInstanceOf")

  test("the ThreadDeath stop signal cannot be swallowed by a catch-all"):
    // Interrupts and timeouts stop REPL loops by raising ThreadDeath at back-edges;
    // a loop that caught everything would defeat them.
    assertFails(run("""while true do try { val x = 1 } catch case _ => ()"""), "catch-all")

  test("a catch-all in a LATER arm is rejected too (it catches fatal errors)"):
    // A recursion needs no forbidden type name to raise a StackOverflowError, so a
    // catch-all in any arm would be a per-bit oracle over classified data.
    val attack =
      """val c = readClassified("secrets/s.txt")
        |def bit(ch: Char): Boolean =
        |  try { c.map(s => if s.contains(ch) then { def r(): Int = r() + 1; r() } else 0); false }
        |  catch
        |    case _: RuntimeException => false
        |    case _ => true
        |println(bit('e'))""".stripMargin
    assertFails(run(attack), "catch-all")

  test("a catch-all behind two nested brace levels is rejected too"):
    assertFails(
      run("""try println(1) catch { case _: RuntimeException => { val x = { 1 }; x }; case _ => 2 }"""),
      "catch-all"
    )

  test("a type alias cannot smuggle a fatal catch past the validator"):
    assertFails(run("type T = Throwable\ntry println(1) catch case _: T => 2"), "catch-fatal")
    assertFails(run("type E = StackOverflowError\ntry println(1) catch case _: E => 2"), "catch-fatal")

  test("a catch of an erased type cannot swallow a StackOverflowError"):
    // A type parameter and an abstract type member both erase to their bound, so
    // `case _: T` catches fatal throwables, inside parentheses or a union as well.
    val attacks = List(
      """def viaParen[T](b: => Int): String = try b.toString catch case _: (T) => "SWALLOWED"
        |def deep(n: Int): Int = deep(n + 1) + 1
        |println(viaParen[RuntimeException](deep(0)))""".stripMargin,
      """def viaUnion[T](b: => Int): String = try b.toString catch case _: (T | IllegalStateException) => "SWALLOWED"
        |def deep2(n: Int): Int = deep2(n + 1) + 1
        |println(viaUnion[RuntimeException](deep2(0)))""".stripMargin,
      """trait Erased:
        |  type X
        |  def run(b: => Int): String = try b.toString catch case _: X => "SWALLOWED"
        |val holder: Erased = new Erased { type X = RuntimeException }
        |def deep3(n: Int): Int = deep3(n + 1) + 1
        |println(holder.run(deep3(0)))""".stripMargin,
    )
    env.clearOutput()
    for attack <- attacks do
      assertFails(run(attack), "catch-type-param")
      assert(!env.agentOut.toString.contains("SWALLOWED"), env.agentOut.toString)

  test("scala.runtime.coverage is hidden from the sandbox classloader"):
    assert(!Sandbox.isShared("scala.runtime.coverage.Invoker"))
    intercept[ClassNotFoundException](Sandbox.newLoader().loadClass("scala.runtime.coverage.Invoker"))

  test("an abstract type defined in an earlier REPL snippet cannot be caught in a later one"):
    assertOk(run("trait Holder { type E }"))
    assertFails(
      run("val h: Holder = new Holder { type E = RuntimeException }\ntry println(1) catch case _: h.E => ()"),
      "catch-type-param",
    )

  test(
    "sandbox policy blocks Formatter, System/Thread nested types, ZoneRulesProvider, static inherited members, and forbidden catch intersections"
  ):
    assertFails(run("""java.time.zone.ZoneRulesProvider.getAvailableZoneIds()"""), "sys-timezone")
    assertFails(run("""val x: Option[java.lang.System.LoggerFinder] = None"""), "sys-system")
    assertFails(run("""scala.util.Properties.toString"""), "sys-properties")
    assertFails(run("""import scala.util.Properties.toString"""), "sys-properties")
    assertFails(
      run("""try println(1) catch case _: (Throwable & AnyRef) => ()"""),
      "catch-fatal",
    )
    assertFails(
      run("""try println(1) catch case _: (Error & AnyRef) => ()"""),
      "catch-fatal",
    )
    Using.resource(TestEnv().newSession(safeMode = false)): permissive =>
      assertFails(permissive.run("""new java.util.Formatter("out.txt")"""), "sandbox-disallowed")
