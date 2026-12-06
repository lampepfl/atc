package atc.sandbox

import atc.{ReplAssertions, TestEnv}

/** Compiler-integrated sandbox policy verification: default-deny stdlib allowlist
  * in both safe and non-safe modes, curated pure JDK helpers, untracked-mutable
  * leak closure, type-aware `try/catch` safety, directive/language-import gating,
  * and zero-false-positive semantic resolution. */
class SandboxPolicySuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  private val envSafe = TestEnv(prefix = "atc-policy-safe")
  private val envNoSafe = TestEnv(prefix = "atc-policy-nosafe")
  private lazy val safe: ReplSession = envSafe.newSession(safeMode = true)
  private lazy val nosafe: ReplSession = envNoSafe.newSession(safeMode = false)

  override def beforeAll(): Unit =
    safe
    nosafe

  override def afterAll(): Unit =
    safe.close()
    nosafe.close()

  private def assertRejected(code: String, ruleId: String, session: ReplSession = safe)(using munit.Location): Unit =
    assertFails(session.run(code), s"[$ruleId]")

  private def assertRejectedBoth(code: String, ruleId: String)(using munit.Location): Unit =
    assertRejected(code, ruleId, safe)
    assertRejected(code, ruleId, nosafe)

  // ── Curated pure JDK helpers admitted in safe mode ───────────────

  test("curated pure JDK helpers work in safe mode: System time/separator, Base64, StandardCharsets, Charset"):
    assertOk(safe.run("val t = System.currentTimeMillis(); val n = System.nanoTime(); System.lineSeparator().nonEmpty"))
    assertOk(safe.run("import java.lang.System.currentTimeMillis; currentTimeMillis() > 0"))
    assertOk(safe.run("import java.lang.System.{nanoTime as nowNanos}; nowNanos() > 0"))
    val b64 = assertOk(
      safe.run(
        """import java.util.Base64
          |import java.nio.charset.{Charset, StandardCharsets}
          |val enc = Base64.getEncoder.encodeToString("hello".getBytes(StandardCharsets.UTF_8))
          |val dec = new String(Base64.getDecoder.decode(enc), Charset.forName("UTF-8"))
          |(enc, dec, Charset.defaultCharset().name)""".stripMargin
      )
    )
    assert(b64.output.contains("aGVsbG8=") && b64.output.contains("hello"), b64.output)

  test("unsafe members on curated JDK classes stay rejected"):
    assertRejectedBoth("""System.exit(0)""", "sys-exit")
    assertRejectedBoth("""System.getenv("PATH")""", "sys-getenv")
    assertRejectedBoth("""System.getProperty("user.home")""", "sys-getprop")
    assertRejectedBoth("""System.setProperty("k", "v")""", "sys-setprop")
    assertRejectedBoth("""System.load("/tmp/x.so")""", "sys-load")
    assertRejectedBoth("""System.loadLibrary("x")""", "sys-load")
    assertRejectedBoth("""System.out.println("hi")""", "io-system-out")
    assertRejectedBoth("""System.err.println("hi")""", "io-system-err")
    assertRejectedBoth("""System.in.read()""", "io-system-in")
    assertRejectedBoth("""import java.lang.System.*""", "sys-system-import")
    assertRejectedBoth("""import java.lang.System.{getenv as g}; g("HOME")""", "sys-getenv")
    assertRejectedBoth("""java.nio.charset.Charset.forName("UTF-8").newEncoder()""", "file-io-nio")
    assertRejectedBoth("""java.nio.charset.Charset.forName("UTF-8").newDecoder()""", "file-io-nio")
    assertRejectedBoth("""java.nio.charset.Charset.forName("UTF-8").encode("hi")""", "file-io-nio")
    assertRejectedBoth("""java.util.Base64.getEncoder.wrap(null)""", "file-io-java")
    assertRejectedBoth("""java.util.Base64.getDecoder.wrap(null)""", "file-io-java")
    assertRejected("""java.nio.charset.Charset.availableCharsets()""", "mutable-state", safe)

  // ── Untracked mutable leaks closed in safeMode, open in non-safeMode ──

  test("safe mode closes untracked mutable stdlib types that could leak out of Classified.map"):
    // StringBuilder & collection builders
    assertRejected("val sb = new StringBuilder", "mutable-builder")
    assertRejected("val sb = StringBuilder()", "mutable-builder")
    assertRejected("val sb: scala.StringBuilder | Null = null", "mutable-builder")
    assertRejected("import scala.{StringBuilder as SB}; new SB", "mutable-builder")
    assertRejected("val sb = new java.lang.StringBuilder()", "mutable-builder")
    assertRejected("val b = List.newBuilder[Int]", "mutable-builder")
    assertRejected("val b = Vector.newBuilder[String]", "mutable-builder")
    assertRejected("val b = Map.newBuilder[String, Int]", "mutable-builder")
    assertRejected("val b = new scala.collection.immutable.VectorBuilder[Int]", "mutable-builder")
    // Mutable collections
    assertRejected("scala.collection.mutable.ArrayBuffer[Int]()", "mutable-collection")
    assertRejected("import scala.collection.mutable.ListBuffer; ListBuffer[Int]()", "mutable-collection")
    assertRejected("new java.util.ArrayList[Int]()", "sandbox-disallowed")
    // Throwable mutators
    assertRejected("""val e = new Exception("a"); e.addSuppressed(new Exception("b"))""", "mutable-state")
    assertRejected("""val e = new Exception("a"); e.initCause(new Exception("b"))""", "mutable-state")
    assertRejected("""val e = new Exception("a"); e.setStackTrace(Array.empty)""", "mutable-state")
    assertRejected("""val e = new Exception("a"); e.fillInStackTrace()""", "mutable-state")
    // RNGs
    assertRejected("new scala.util.Random(0)", "mutable-state")
    assertRejected("scala.util.Random.nextInt()", "mutable-state")
    assertRejected("new java.util.Random()", "mutable-state")
    assertRejected("Math.random()", "mutable-state")
    assertRejected("StrictMath.random()", "mutable-state")
    assertRejected("java.util.UUID.randomUUID()", "mutable-state")
    // Java streams
    assertRejected("java.util.stream.Stream.of(1)", "mutable-state")
    assertRejected(""""abc".chars()""", "mutable-state")
    assertRejected(""""abc".lines()""", "mutable-state")
    // Regex Matcher
    assertRejected("""java.util.regex.Pattern.compile("a").matcher("a")""", "mutable-state")
    assertRejected(""""a".r.pattern.matcher("a")""", "mutable-state")
    // LazyList / Stream
    assertRejected("LazyList(1, 2)", "mutable-state")
    assertRejected("List(1, 2).to(LazyList)", "mutable-state")
    assertRejected("scala.collection.immutable.LazyList.from(0)", "mutable-state")

  test("Iterator, Scala Regex, Pattern.quote, UUID.fromString, and pure Scala idioms stay usable in safe mode"):
    assertOk(safe.run("List(1, 2, 3).iterator.map(_ * 2).toList"))
    assertOk(safe.run(""""a\nb\nc".linesIterator.toList"""))
    assertOk(safe.run(""""\\d+".r.findAllIn("a1b22c").toList"""))
    assertOk(safe.run(""""(\\w+)=(\\d+)".r.findFirstMatchIn("x=42").map(m => (m.group(1), m.group(2)))"""))
    assertOk(safe.run("""java.util.regex.Pattern.quote("a.b*c")"""))
    assertOk(safe.run("""scala.util.matching.Regex.quote("a.b*c")"""))
    assertOk(safe.run("""java.util.UUID.fromString("00000000-0000-0000-0000-000000000000").version"""))
    assertOk(safe.run("""(-5).abs + (if '9'.isDigit then 1 else 0)"""))
    assertOk(safe.run("""List(1, 2).zip(List(3, 4)).map(_ + _)"""))
    assertOk(safe.run("""import scala.util.chaining.*; 21.pipe(_ * 2)"""))

  test(
    "safeMode=false widens allowlist with mutable collections, StringBuilder, Random, LazyList, and allows import aliases"
  ):
    assertOk(nosafe.run("""val sb = new StringBuilder; sb.append("hi"); sb.toString"""))
    assertOk(nosafe.run("""val b = List.newBuilder[Int]; b += 1; b.result()"""))
    assertOk(nosafe.run("""val m = scala.collection.mutable.HashMap("a" -> 1); m("b") = 2; m.size"""))
    assertOk(nosafe.run("""val al = new java.util.ArrayList[String](); al.add("x"); al.size"""))
    assertOk(nosafe.run("""LazyList.from(1).take(3).toList"""))
    assertOk(nosafe.run("""new scala.util.Random(42).nextInt(10)"""))
    assertOk(nosafe.run("""java.util.regex.Pattern.compile("a").matcher("a").matches()"""))
    assertOk(nosafe.run("""java.util.stream.Stream.of(1, 2, 3).count()"""))
    assertOk(nosafe.run("""import java.time.{Duration as JDuration}; JDuration.ofSeconds(90).toMinutes"""))
    assertOk(nosafe.run("""Thread.currentThread().getName.nonEmpty"""))

  // ── Default-deny allowlist enforced in BOTH modes ────────────────

  test("ambient IO, process, network, reflection, concurrency, and unlisted JDK APIs are rejected in both modes"):
    // File IO
    assertRejectedBoth("""import java.io.File""", "file-io-java")
    assertRejectedBoth("""import java.nio.file.Files""", "file-io-nio")
    assertRejectedBoth("""import scala.io.Source""", "file-io-scala")
    // Process
    assertRejectedBoth("""new ProcessBuilder("ls")""", "proc-builder")
    assertRejectedBoth("""java.lang.Runtime.getRuntime""", "proc-runtime")
    assertRejectedBoth("""java.lang.ProcessHandle.current()""", "proc-builder")
    assertRejectedBoth("""import scala.sys.process.*""", "proc-scala")
    // Network
    assertRejectedBoth("""import java.net.URL""", "net-java")
    assertRejectedBoth("""import javax.net.ssl.SSLContext""", "net-javax")
    assertRejectedBoth("""java.net.http.HttpClient.newHttpClient()""", "net-java")
    // Reflection & classloading
    assertRejectedBoth("""1.getClass""", "reflect-getclass")
    assertRejectedBoth("""1.`getClass`""", "reflect-getclass")
    assertRejectedBoth("""Class.forName("java.lang.String")""", "reflect-class")
    assertRejectedBoth("""classOf[String].getDeclaredMethods""", "reflect-class")
    assertRejectedBoth("""classOf[String].getClassLoader""", "classloader")
    assertRejectedBoth("""import java.lang.reflect.Method""", "reflect-java")
    assertRejectedBoth("""import java.lang.invoke.MethodHandles""", "jvm-invoke")
    assertRejectedBoth("""import java.net.URLClassLoader""", "classloader")
    assertRejectedBoth("""classOf[java.io.File]""", "file-io-java")
    assertRejectedBoth("""class MyThread extends Thread""", "sys-thread")
    assertRejectedBoth(
      """import scala.reflect.Selectable.reflectiveSelectable
        |def peek(s: { def length: Int }) = s.length""".stripMargin,
      "reflect-selectable",
    )
    // Concurrency & threads
    assertRejectedBoth("""new Thread(() => ()).start()""", "sys-thread")
    assertRejectedBoth("""Thread(() => ()).start()""", "sys-thread")
    assertRejectedBoth("""Thread.sleep(1)""", "sys-thread")
    assertRejected("""import java.lang.Thread.*""", "sys-thread", safe)
    assertRejected("""import java.lang.Thread.*""", "sandbox-disallowed", nosafe)
    assertRejectedBoth("""java.util.concurrent.Executors.newSingleThreadExecutor()""", "concurrency")
    assertRejectedBoth(
      """import scala.concurrent.ExecutionContext.Implicits.global; scala.concurrent.Future(1)""",
      "concurrency",
    )
    // Unlisted JDK APIs previously missed by regex blocklists when safeMode=false
    assertRejectedBoth("""new java.util.Timer()""", "sandbox-disallowed")
    assertRejectedBoth("""new java.util.Scanner("abc")""", "sandbox-disallowed")
    assertRejectedBoth("""new java.util.Properties()""", "sandbox-disallowed")
    assertRejectedBoth("""java.util.ServiceLoader.load(classOf[Object])""", "sandbox-disallowed")
    assertRejectedBoth("""val o = new Object; o.wait(1)""", "jvm-monitor")
    // Console, Predef.println, scala.sys, Properties, DynamicVariable, Using, scala.runtime, atc.lib.Runtime
    assertRejectedBoth("""Console.println("hi")""", "io-console")
    assertRejectedBoth("""scala.Predef.println("hi")""", "io-predef-print")
    assertRejectedBoth("""sys.exit(0)""", "sys-scala")
    assertRejectedBoth("""sys.env.get("PATH")""", "sys-scala")
    assertRejectedBoth("""sys.props("user.home")""", "sys-scala")
    assertRejectedBoth("""scala.util.Properties.envOrNone("HOME")""", "sys-properties")
    assertRejectedBoth("""val p: scala.util.Properties.type | Null = null""", "sys-properties")
    assertRejectedBoth("""new scala.util.DynamicVariable(1)""", "reject-safe")
    assertRejectedBoth("""import scala.util.Using""", "reject-safe")
    assertRejectedBoth("""scala.runtime.LazyVals.getOffset(classOf[Some[?]], "value")""", "scala-runtime")
    assertRejectedBoth("""scala.runtime.Statics.anyHash(1)""", "scala-runtime")
    assertRejectedBoth("""import scala.runtime.*""", "scala-runtime")
    assertRejectedBoth("""import runtime.*""", "scala-runtime")
    assertRejectedBoth("""import scala.{runtime as rt}""", "scala-runtime")
    assertRejectedBoth("""atc.lib.Runtime.rootIO""", "atc-runtime")
    assertRejectedBoth("""val h = Runtime; h.current""", "atc-runtime")
    assertRejectedBoth("""Runtime.`rootIO`""", "atc-runtime")
    // Casts, unsafe annotations, caps.unsafe, compiler/quoted
    assertRejectedBoth("""val x: Any = "a"; x.asInstanceOf[String]""", "cast-escape")
    assertRejectedBoth("""import caps.unsafe.*""", "cc-unsafe-caps")
    assertRejectedBoth("""caps.unsafe.unsafeAssumePure(() => 1)""", "cc-unsafe-caps")
    assertRejectedBoth("""@annotation.nowarn def f() = 0""", "nowarn")
    assertRejectedBoth("""import scala.annotation.nowarn; @nowarn def f() = 0""", "nowarn")
    assertRejectedBoth("""val x = (1: Any): @unchecked""", "cc-unsafe-annot")
    assertRejectedBoth("""type U = Int @scala.annotation.unchecked.uncheckedVariance""", "reject-safe")
    assertRejectedBoth("""type V = Int @scala.caps.unsafe.untrackedCaptures""", "cc-unsafe-caps")
    assertRejectedBoth("""import scala.quoted.*""", "scala-quoted")
    assertRejectedBoth("""object M { export scala.Console.* }""", "io-console")
    assertRejectedBoth("""object M { export scala.util.Properties.userName }""", "sys-properties")

  test("evasion via splits, comments, backticks, aliases, and interpolations is caught semantically"):
    assertRejectedBoth("import java.\n  io.File", "file-io-java")
    assertRejectedBoth("System.\ngetProperty(\"user.home\")", "sys-getprop")
    assertRejectedBoth("import java./* c */io.File", "file-io-java")
    assertRejectedBoth("System./*a*/getenv(\"HOME\")", "sys-getenv")
    assertRejectedBoth("new java.`io`.File(\"/x\")", "file-io-java")
    assertRejectedBoth("""val s = s"${System.getProperty("user.home")}"""", "sys-getprop")
    assertRejectedBoth("val s = raw\"\\${ 1.getClass }\"", "reflect-getclass")
    assertRejectedBoth("import java.{io as jio}\nnew jio.File(\"/x\")", "file-io-java")
    assertRejectedBoth("import scala.util.{Properties as P}\nP.userName", "sys-properties")

  test("directives and language imports are blocked before ReplDriver can process them"):
    assertRejectedBoth("""//> using dep "com.lihaoyi::os-lib:0.9.1"""", "directive-using")
    assertRejectedBoth("/* comment */\n//> using dep \"com.lihaoyi::os-lib:0.9.1\"", "directive-using")
    assertFails(safe.run("""import $ivy.`com.lihaoyi::os-lib:0.9.1`"""), "Identifier may not contain '$'")
    assertRejected("""import $ivy.`com.lihaoyi::os-lib:0.9.1`""", "directive-import", nosafe)
    assertRejectedBoth("import language.experimental.captureChecking", "language-import")
    assertRejectedBoth("import scala.language.experimental.safe", "language-import")
    assertRejectedBoth("import language.experimental.magic", "language-import")
    assertRejectedBoth("def f() = { import language.postfixOps; 1 }", "language-import")
    // Directive text inside string literals and ordinary comments is allowed.
    assertOk(safe.run("""val s = "//> using dep foo"; val t = "java.io.File" // System.exit(0)"""))

  // ── Type-aware `try / catch` safety ──────────────────────────────

  test("reject bare catch-alls, PartialFunction handlers, extractors, and stable-id arms"):
    assertRejectedBoth("try 1 catch case _ => 2", "catch-all")
    assertRejectedBoth("try 1 catch case e => 2", "catch-all")
    assertRejectedBoth("try 1 catch case e if true => 2", "catch-all")
    assertRejectedBoth("try 1 catch { case _: RuntimeException => 1; case _ => 2 }", "catch-all")
    assertRejectedBoth("try 1 catch case e @ _ => 2", "catch-all")
    assertRejectedBoth("try 1 catch case (e) => 2", "catch-all")
    assertRejectedBoth("try 1 catch case (_: Exception) | _ => 2", "catch-all")
    assertRejectedBoth("try 1 catch case e @ (_: Exception | _) => 2", "catch-all")
    assertRejectedBoth("val h: PartialFunction[Throwable, Int] = { case _ => 1 }; try 1 catch h", "catch-handler")
    assertRejectedBoth("val h: PartialFunction[Throwable, Int] = { case _ => 1 }; try 1 catch { h }", "catch-handler")
    assertRejectedBoth(
      "object CatchIt { def unapply(t: Throwable): Boolean = true }; try 1 catch case CatchIt() => 2",
      "catch-extractor",
    )
    assertRejectedBoth(
      "import scala.util.control.NonFatal; try 1 catch case NonFatal(e) => 2",
      "catch-extractor",
    )
    assertRejectedBoth(
      "object CatchIt { def unapply(t: Throwable): Boolean = true }; try 1 catch case _: IllegalStateException | CatchIt() => 2",
      "catch-extractor",
    )
    assertRejectedBoth("val Stop = new RuntimeException(\"s\"); try 1 catch case Stop => 2", "catch-extractor")
    assertRejectedBoth("try 1 catch case null => 2", "catch-extractor")

  test("reject catching fatal throwables, supertypes, stop signals, NoStackTrace, structural types, and catch helpers"):
    for t <- List(
        "Throwable",
        "java.lang.Throwable",
        "Error",
        "VirtualMachineError",
        "StackOverflowError",
        "OutOfMemoryError",
        "AssertionError",
        "NotImplementedError",
        "scala.util.control.ControlThrowable",
        "scala.util.control.NoStackTrace",
        "Any",
        "AnyRef",
        "Object",
        "java.lang.Object",
        "Serializable",
        "Matchable",
        "(Throwable)",
        "(RuntimeException | Throwable)",
        "(Throwable | RuntimeException)",
        "(Object & Serializable)",
        "{}",
        "{ def getMessage: String }",
      )
    do
      for (label, s) <- List("safe" -> safe, "nosafe" -> nosafe) do
        val r = s.run(s"try 1 catch case _: $t => 2")
        assert(!r.success, s"[$label] expected failure for `case _: $t`, got success: ${r.output}")
        assert(
          r.output.contains("[catch-fatal]") || r.error.exists(_.contains("[catch-fatal]")),
          s"[$label] expected [catch-fatal] for `case _: $t`, got: ${r.output} / ${r.error}",
        )

    assertRejectedBoth("throw new InterruptedException()", "throwable-interrupted")
    assertRejectedBoth("try 1 catch case _: InterruptedException => 2", "throwable-interrupted")
    assertRejectedBoth("throw new ThreadDeath()", "throwable-threaddeath")
    assertRejectedBoth("try 1 catch case _: ThreadDeath => 2", "throwable-threaddeath")
    assertRejectedBoth("import scala.util.control.Exception.*; allCatch.opt(1)", "catch-helper")
    assertRejectedBoth("scala.util.control.Breaks.breakable { 1 }", "catch-helper")
    assertRejectedBoth("import scala.util.control.NonLocalReturns.*; returning { 1 }", "catch-helper")
    assertRejectedBoth("import scala.util.control.{NonFatal, Breaks}", "catch-helper")
    assertRejectedBoth("import scala.util.control.*; Exception.allCatch.opt(1)", "catch-helper")

  test(
    "compiler dealiasing catches fatal aliases, parameterized aliases, match types, opaque types, and import/export aliases"
  ):
    assertRejectedBoth("type T = Throwable; try 1 catch case _: T => 2", "catch-fatal")
    assertRejectedBoth("type Id[A] = A; try 1 catch case _: Id[Throwable] => 2", "catch-fatal")
    assertRejectedBoth("type Id[A] = A; type F = Id[Throwable]; try 1 catch case _: F => 2", "catch-fatal")
    assertRejectedBoth("type !! = Throwable; try 1 catch case _: !! => 2", "catch-fatal")
    assertRejectedBoth("type F[A] = A match { case _ => Throwable }; try 1 catch case _: F[Int] => 2", "catch-fatal")
    assertRejectedBoth("type S = {}; try 1 catch case _: S => 2", "catch-fatal")
    assertRejectedBoth("import java.lang.Throwable as Fatal; try 1 catch case _: Fatal => 2", "catch-fatal")
    assertRejectedBoth(
      "object M { object Box { type FatalEx = Throwable }; export Box.FatalEx; def f = try 1 catch case _: FatalEx => 2 }",
      "catch-fatal",
    )
    assertRejectedBoth(
      """object OpaqueSecret:
        |  opaque type Hidden = Throwable
        |import OpaqueSecret.*
        |try 1 catch case _: Hidden => 2""".stripMargin,
      "catch-fatal",
    )

  test("reject catching type parameters, abstract type members, and unreduced match types"):
    assertRejectedBoth("def g[T](b: => Int) = try b catch case _: T => 0", "catch-type-param")
    assertRejectedBoth("def g[T <: Throwable](b: => Int) = try b catch case _: T => 0", "catch-type-param")
    assertRejectedBoth("def g[T](b: => Int) = try b catch case _: (T | IllegalStateException) => 0", "catch-type-param")
    assertRejectedBoth("def g()[T](b: => Unit) = try b catch case _: T => ()", "catch-type-param")
    assertRejectedBoth("class +:[T] { def run(b: => Unit) = try b catch case _: T => () }", "catch-type-param")
    assertRejectedBoth(
      "trait Holder { type X <: RuntimeException; def run(b: => Int) = try b catch case _: X => 0 }",
      "catch-type-param",
    )
    assertRejectedBoth(
      "def run[T](b: => Unit) = { type Alias = T; try b catch case _: Alias => () }",
      "catch-type-param",
    )
    assertRejectedBoth(
      "type Pick[A] = A match { case Int => IllegalStateException }; def g[A](b: => Int) = try b catch case _: Pick[A] => 0",
      "catch-type-param",
    )

  test("allow valid typed catches, concrete non-fatal aliases, reduced match types, and nested matches"):
    assertOk(safe.run("try 1 catch case _: RuntimeException => 2"))
    assertOk(safe.run("try 1 catch case e: Exception if e.getMessage != null => 2"))
    assertOk(safe.run("try 1 catch case _: IllegalStateException | _: IllegalArgumentException => 2"))
    assertOk(safe.run("try 1 catch case e @ (_: IllegalStateException | _: RuntimeException) => 2"))
    assertOk(safe.run("try 1 catch case _: (IllegalStateException | IllegalArgumentException) => 2"))
    assertOk(safe.run("try 1 catch case _: java.util.NoSuchElementException => 2"))
    assertOk(safe.run("try 1 catch { case _: IllegalArgumentException => List(1) match { case _ => 0 } }"))
    assertOk(safe.run("try 1 catch\n  case _: IllegalArgumentException =>\n    List(1) match\n      case _ => 0"))
    assertOk(safe.run("type Oops = IllegalStateException; try 1 catch case _: Oops => 2"))
    assertOk(
      safe.run("type Pick[A] = A match { case Int => IllegalStateException }; try 1 catch case _: Pick[Int] => 2")
    )
    assertOk(safe.run(
      "class BoxedEx[A](val a: A) extends RuntimeException; def g[T](b: => Int) = try b catch case _: BoxedEx[?] => 0; g[Int](1)"
    ))
    assertOk(safe.run("try 1 catch case _: RuntimeException if List.empty[Throwable].isEmpty => 2"))
    assertOk(safe.run("import scala.util.control.NonFatal; scala.util.Try(1).recover { case NonFatal(_) => 2 }"))
    assertOk(safe.run("scala.util.Try(1).recover { case _ => 2 }"))

  // ── Zero false positives from semantic resolution ────────────────

  test("zero false positives on user identifiers, non-catch Throwable references, and harmless aliases"):
    assertOk(safe.run("val Console = 1; val Properties = 2; val Runtime = 3; val ClassLoader = 4; val nowarn = 5"))
    assertOk(safe.run("val StringBuilder = 6; val runtime = 7; runtime.toString"))
    assertOk(safe.run(
      "case class MyBox(nowarn: Boolean, properties: Map[String, Int]) { def getClass(x: Int) = x }; MyBox(true, Map.empty).getClass(1)"
    ))
    assertOk(safe.run("case class Wrapped(e: Throwable)"))
    assertOk(safe.run("def describe[T <: Throwable](e: T): String = Option(e.getMessage).getOrElse(\"\")"))
    assertOk(safe.run("type Err = Throwable; val errs = List.empty[Err]"))
    assertOk(safe.run("import java.lang.Throwable as ErrAlias; val xs = List.empty[ErrAlias]"))
    assertOk(safe.run("import scala.util.*; Try(\"123\".toInt).getOrElse(0)"))
    assertOk(safe.run(
      "import scala.util.control.{NonFatal, NoStackTrace}; class Oops extends Exception(\"x\") with NoStackTrace"
    ))

  test(":type command enforces sandbox policy too"):
    assertRejected(":type atc.lib.Runtime.current", "atc-runtime")
    assertOk(safe.run(":type List(1, 2, 3)"))

  test("Classified.map cannot leak secrets through untracked stdlib mutable state in safe mode"):
    val secret = """val s = classify("s3cr3t")"""
    assertOk(safe.run(secret))
    assertRejected("""val b = List.newBuilder[String]; s.map(v => { b += v; 0 })""", "mutable-builder")
    assertRejected(
      """val e = new Exception("x"); s.map(v => { e.addSuppressed(new Exception(v)); 0 })""",
      "mutable-state"
    )
    assertRejected("""val sb = new StringBuilder; s.map(v => { sb.append(v); 0 })""", "mutable-builder")
    assertRejected("""val ll = LazyList(1); s.map(_ => ll.head)""", "mutable-state")
    assertRejected("""val r = new scala.util.Random(1); s.map(_ => r.nextInt())""", "mutable-state")

  test("explainDenied conditions safe-mode messaging on safeMode"):
    val path = SandboxPolicy.SymPath(
      "java.util.random",
      "java.util.random.RandomGenerator",
      "java.util.random.RandomGenerator",
      "RandomGenerator",
    )
    assert(SandboxPolicy.explainDenied(path, safeMode = true).message.contains("safe mode"))
    assert(!SandboxPolicy.explainDenied(path, safeMode = false).message.contains("safe mode"))
