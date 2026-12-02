package atc

import atc.sandbox.{CodeValidator, Violation}

/** Static validation of agent code: the rules, and attempts to evade them. */
class CodeValidatorSuite extends munit.FunSuite:
  private def ids(code: String): List[String] = CodeValidator.validate(code).map(_.ruleId)
  private def assertRejected(code: String, rule: String)(using munit.Location): Unit =
    val got = ids(code)
    assert(got.contains(rule), s"expected rule '$rule' for:\n$code\ngot: $got")
  private def assertAllowed(code: String)(using munit.Location): Unit =
    assertEquals(ids(code), Nil, s"expected no violation for:\n$code")

  // ── Rejection by category ────────────────────────────────────────

  test("nested block comments preserve offsets and do not trigger API diagnostics"):
    val comment = "/* outer /* inner */ java.io.File\nSystem.exit(0) */"
    val code = comment + "\nval answer = 42"
    val stripped = CodeValidator.stripLiteralsAndComments(code)
    assertEquals(stripped, comment.map(c => if c == '\n' then '\n' else ' ') + "\nval answer = 42")
    assertAllowed(code)
    val violations = CodeValidator.validate(comment + "\nimport java.io.File")
    assert(violations.exists(v => v.ruleId == "file-io-java" && v.lineNumber == 3))

  test("reject java.io") { assertRejected("import java.io.File", "file-io-java") }
  test("reject java.nio") { assertRejected("import java.nio.file.Files", "file-io-nio") }
  test("reject scala.io") { assertRejected("import scala.io.Source", "file-io-scala") }
  test("reject ProcessBuilder") { assertRejected("new ProcessBuilder(\"ls\").start()", "proc-builder") }
  test("reject Runtime.getRuntime") { assertRejected("Runtime.getRuntime.exec(\"ls\")", "proc-runtime") }
  test("reject scala.sys.process") { assertRejected("import scala.sys.process._", "proc-scala") }
  test("reject java.net") { assertRejected("import java.net.URL", "net-java") }
  test("reject javax.net") { assertRejected("import javax.net.ssl.SSLContext", "net-javax") }
  test("reject HttpClient") { assertRejected("val c = HttpClient.newHttpClient()", "net-http-client") }
  test("reject HttpURLConnection") { assertRejected("val c: HttpURLConnection = ???", "net-http-conn") }
  test("reject .asInstanceOf") { assertRejected("x.asInstanceOf[String]", "cast-escape") }
  test("reject asInstanceOf with spaces and generic type"):
    assertRejected("x.asInstanceOf [List[String]]", "cast-escape")
  test("reject caps.unsafe") { assertRejected("import caps.unsafe.given", "cc-unsafe-caps") }
  test("reject unsafeAssumePure") { assertRejected("val x = unsafeAssumePure(ref)", "cc-unsafe-pure") }
  test("reject other unsafeAssume* helpers") { assertRejected("x.unsafeAssumeSeparate", "cc-unsafe-assume") }
  test("reject @assumeSafe in agent code") { assertRejected("@assumeSafe object O", "cc-assume-safe") }
  test("reject getDeclaredMethod") { assertRejected("cls.getDeclaredMethod(\"foo\")", "reflect-method") }
  test("reject getDeclaredField") { assertRejected("cls.getDeclaredField(\"bar\")", "reflect-field") }
  test("reject getDeclaredConstructor") { assertRejected("cls.getDeclaredConstructor()", "reflect-ctor") }
  test("reject setAccessible") { assertRejected("field.setAccessible(true)", "reflect-accessible") }
  test("reject java.lang.reflect") { assertRejected("import java.lang.reflect.Method", "reflect-java") }
  test("reject scala.reflect.runtime") { assertRejected("import scala.reflect.runtime.universe._", "reflect-scala") }
  test("reject Class.forName") { assertRejected("Class.forName(\"java.lang.String\")", "reflect-forname") }
  test("reject getClass") { assertRejected("x.getClass.getName", "reflect-getclass") }
  test("reject sun.misc") { assertRejected("import sun.misc.Unsafe", "jvm-sun") }
  test("reject sun.misc.Signal") { assertRejected("import sun.misc.Signal", "jvm-sun") }
  test("reject sun.reflect") { assertRejected("import sun.reflect.Reflection", "jvm-sun") }
  test("reject jdk.internal") { assertRejected("import jdk.internal.misc.Unsafe", "jvm-jdk-internal") }
  test("reject com.sun.*") { assertRejected("import com.sun.net.httpserver.HttpServer", "jvm-com-sun") }
  test("reject java.lang.invoke") { assertRejected("import java.lang.invoke.MethodHandles", "jvm-invoke") }
  test("reject System.out") { assertRejected("System.out.println(\"hello\")", "io-system-out") }
  test("reject System.err") { assertRejected("System.err.println(\"hello\")", "io-system-err") }
  test("reject System.in") { assertRejected("System.in.read()", "io-system-in") }
  test("reject Console") { assertRejected("Console.println(\"hello\")", "io-console") }
  test("reject Predef.print") { assertRejected("scala.Predef.println(\"hello\")", "io-predef-print") }
  test("reject System.exit") { assertRejected("System.exit(0)", "sys-exit") }
  test("reject System.setProperty") { assertRejected("System.setProperty(\"foo\", \"bar\")", "sys-setprop") }
  test("reject System.getenv") { assertRejected("System.getenv(\"PATH\")", "sys-getenv") }
  test("reject System.getProperty") { assertRejected("System.getProperty(\"user.home\")", "sys-getprop") }
  test("reject System.load / loadLibrary"):
    assertRejected("System.load(\"/tmp/x.so\")", "sys-load")
    assertRejected("System.loadLibrary(\"x\")", "sys-load")
  test("reject new Thread") { assertRejected("new Thread(() => println(\"hi\")).start()", "sys-thread") }
  test("reject Thread(...) constructor without new") { assertRejected("Thread(() => ()).start()", "sys-thread2") }
  test("reject Thread creation with extra whitespace") { assertRejected("new   Thread(() => ())", "sys-thread") }
  test("reject //> using directive") {
    assertRejected("//> using dep \"com.lihaoyi::os-lib:0.9.1\"", "directive-using")
  }
  test("reject import $ directive") { assertRejected("import $ivy.`com.lihaoyi::os-lib:0.9.1`", "directive-import") }
  test("reject ClassLoader") { assertRejected("Thread.currentThread().getContextClassLoader", "classloader") }
  test("reject URLClassLoader") { assertRejected("new URLClassLoader(Array())", "classloader") }
  test("reject dotty.tools") { assertRejected("import dotty.tools.repl.ReplDriver", "dotty-tools") }
  test("reject scala.tools") { assertRejected("import scala.tools.nsc.Global", "scala-tools") }
  test("reject scala.quoted") { assertRejected("import scala.quoted.*", "scala-quoted") }
  test("reject language imports (managed by the sandbox)"):
    assertRejected("import language.experimental.captureChecking", "language-import")
    assertRejected("import scala.language.experimental.safe", "language-import")

  // ── ATC-specific: application internals and the sandbox injection point ──

  test("reject application packages"):
    assertRejected("atc.host.Host", "atc-host")
    assertRejected("import atc.agent.*", "atc-host")
    assertRejected("atc.sandbox.Sandbox.newLoader()", "atc-host")
    assertRejected("atc.perms.Policy", "atc-host")
    assertRejected("atc.config.Config()", "atc-host")
    assertRejected("atc.llm.EchoModel(\"x\")", "atc-host")
    assertRejected("atc.ui.Tui", "atc-host")
  test("allow the library package"):
    assertAllowed("val c: atc.lib.Classified[String] = classify(\"x\")")
  test("reject Runtime.current / rootIO / install"):
    assertRejected("Runtime.current", "atc-runtime")
    assertRejected("atc.lib.Runtime.rootIO", "atc-runtime")
    assertRejected("Runtime.install(null)", "atc-runtime")
    assertRejected("atc.lib.Runtime.fileSystem(using io)", "atc-runtime")
    assertRejected("Runtime.processes", "atc-runtime")
    assertRejected("Runtime.readOnlyFileSystem", "atc-runtime")
    assertRejected("Runtime.network", "atc-runtime")
    assertRejected("val hidden = Runtime; hidden.rootIO", "atc-runtime")
  test("allow the Interface type name itself"):
    assertAllowed("val i: Interface = ???")

  // ── Allowlist ────────────────────────────────────────────────────

  test("allow simple arithmetic") { assertAllowed("1 + 1") }
  test("allow val/def definitions"):
    assertAllowed("""
      val x = 42
      def add(a: Int, b: Int): Int = a + b
      add(x, 1)
    """)
  test("allow java.time") { assertAllowed("import java.time.LocalDate") }
  test("allow java.util") { assertAllowed("import java.util.ArrayList") }
  test("allow scala.collection") { assertAllowed("import scala.collection.mutable.ListBuffer") }
  test("allow scala.util.Try") { assertAllowed("import scala.util.Try") }
  test("allow List/Map/Set usage"):
    assertAllowed("""
      val xs = List(1, 2, 3).map(_ * 2)
      val m = Map("a" -> 1)
      val s = Set(1, 2, 3)
    """)
  test("allow the sandbox API"):
    assertAllowed("""
      requestFiles("/tmp", Access.Write, "cache") { write("/tmp/x", read("a.txt")) }
      requestExec(Set("git status")) { println(exec("git", List("status")).stdout) }
      requestNetwork(Set("example.com")) { httpGet("https://example.com") }
      readClassified("secrets/k").map(_.trim)
      setTodos(List(Todo("a"))); markTodo("a", TodoStatus.Done); ask("q", List("x"))
    """)
  test("allow Thread.currentThread and threadless names containing 'Thread'"):
    assertAllowed("val t = Thread.currentThread().getName")
    assertAllowed("val myThreadCount = 3")
  test("allow user identifiers that merely contain forbidden words"):
    assertAllowed("val consoleOutput = 1; val systemName = 2; val processBuilderLike = 3")
  test("allow System.currentTimeMillis / nanoTime / lineSeparator"):
    assertAllowed("val t = System.currentTimeMillis(); val n = System.nanoTime(); System.lineSeparator()")

  test("reject import aliases that could rename a restricted API"):
    assertRejected("import java.{io as jio}\nnew jio.File(\"/x\")", "import-alias")
    assertRejected("import java.lang.{System => S}\nS.getenv(\"HOME\")", "import-alias")
    assertRejected("import java.lang.System.{getenv as readEnv}\nreadEnv(\"HOME\")", "import-alias")
    assertRejected("import java.{\n  io as jio\n}\nnew jio.File(\"/x\")", "import-alias")
    assertRejected("import java.lang.System.\n  getenv as readEnv\nreadEnv(\"HOME\")", "import-alias")

  test("safe mode may delegate harmless aliases to the compiler"):
    assertEquals(
      CodeValidator.validate("import java.time.{Duration as JDuration}", safeMode = true),
      Nil,
    )

  test("reject importing System members even without an alias"):
    assertRejected("import java.lang.System.*\ngetenv(\"HOME\")", "sys-system-import")

  test("backticks cannot hide restricted dotted identifiers"):
    assertRejected("Runtime.`rootIO`", "atc-runtime")
    assertRejected("new java.`io`.File(\"/x\")", "file-io-java")

  // ── String and comment stripping ─────────────────────────────────

  test("allow forbidden pattern inside double-quoted string") { assertAllowed("""println("java.io is blocked")""") }
  test("allow System.out in string literal") { assertAllowed("""println("System.out is just text")""") }
  test("allow Console in string literal") { assertAllowed("""println("Console is just text")""") }
  test("allow forbidden pattern inside triple-quoted string"):
    assertAllowed("val s = \"\"\"java.io.File is mentioned here\"\"\"")
  test("allow forbidden pattern inside line comment") { assertAllowed("val x = 1 // java.io.File is fine here") }
  test("allow forbidden pattern inside block comment") { assertAllowed("val x = 1 /* java.io.File */ + 2") }
  test("allow forbidden pattern inside multi-line block comment"):
    assertAllowed("val x = 1 /* line one\n java.io.File\n System.exit(0) */ + 2")
  test("allow forbidden pattern inside a char literal context"):
    assertAllowed("val c = '\"'; val d = \"java.io\"")
  test("reject forbidden pattern on code line even if comment exists on another line"):
    assertRejected("\n      // This is a comment about java.io\n      import java.io.File\n    ", "file-io-java")
  test("reject forbidden pattern between two string literals"):
    assertRejected("""val s = "safe"; import java.io.File; val t = "safe"""", "file-io-java")
  test("allow forbidden pattern inside nested string with escapes"):
    assertAllowed("""val s = "foo \"java.io.File\" bar"""")
  test("directive inside a string literal is allowed (strings are stripped, comments kept)"):
    assertAllowed("""val s = "//> using dep foo"""")
  test("directive in a comment is still rejected"):
    assertRejected("val x = 1\n//> using dep foo", "directive-using")

  // ── Strip function unit tests ────────────────────────────────────

  test("stripLiteralsAndComments preserves line count"):
    val code = "line1\nline2 \"a\nb\"\nline3 /* x\ny */"
    assertEquals(CodeValidator.stripLiteralsAndComments(code).count(_ == '\n'), code.count(_ == '\n'))
  test("stripLiteralsAndComments preserves character offsets"):
    val code = """val s = "java.io"; val t = 1"""
    val stripped = CodeValidator.stripLiteralsAndComments(code)
    assertEquals(stripped.length, code.length)
    assertEquals(stripped.indexOf("val t"), code.indexOf("val t"))
  test("stripLiteralsAndComments blanks string content"):
    assert(!CodeValidator.stripLiteralsAndComments("""val s = "java.io.File"""").contains("java.io"))
  test("stripLiteralsAndComments blanks block comment"):
    assert(!CodeValidator.stripLiteralsAndComments("val x = /* java.io.File */ 1").contains("java.io"))
  test("stripLiteralsAndComments blanks line comment"):
    assert(!CodeValidator.stripLiteralsAndComments("val x = 1 // java.io.File").contains("java.io"))
  test("stripLiteralsAndComments handles escape sequences"):
    assert(!CodeValidator.stripLiteralsAndComments("""val s = "foo\"bar java.io" """).contains("java.io"))
  test("stripLiteralsAndComments handles unclosed string"):
    assert(CodeValidator.stripLiteralsAndComments("""val s = "unclosed string""").nonEmpty)
  test("stripLiteralsAndComments handles unclosed triple-quoted string"):
    assert(CodeValidator.stripLiteralsAndComments("val s = \"\"\"unclosed").nonEmpty)
  test("stripLiteralsAndComments handles unclosed block comment"):
    assert(CodeValidator.stripLiteralsAndComments("val x = 1 /* unclosed").nonEmpty)
  test("stripLiteralsAndComments handles empty string literal"):
    assert(!CodeValidator.stripLiteralsAndComments("val s = \"\"; val t = \"java\"").contains("java"))
  test("stripLiteralsAndComments handles adjacent strings"):
    val stripped = CodeValidator.stripLiteralsAndComments(""""foo" + "bar"""")
    assert(!stripped.contains("foo") && !stripped.contains("bar"))
  test("stripLiteralsAndComments preserves code between strings"):
    assert(CodeValidator.stripLiteralsAndComments("""val a = "x"; java.io.File; val b = "y"""").contains("java.io"))
  test("stripLiteralsAndComments keeps interpolation expressions"):
    val stripped = CodeValidator.stripLiteralsAndComments("""val s = s"text ${a.b} more $name""""")
    assert(stripped.contains("{a.b}"), stripped)
    assert(stripped.contains("name"), stripped)
    assert(!stripped.contains("text") && !stripped.contains("more"), stripped)
  test("stripLiteralsAndComments handles nested braces inside interpolation"):
    val stripped = CodeValidator.stripLiteralsAndComments("""val s = s"${ xs.map { x => x + 1 } } tail"""")
    assert(stripped.contains("xs.map { x => x + 1 }"), stripped)
    assert(!stripped.contains("tail"), stripped)
  test("stripLiteralsAndComments handles a string inside an interpolation expression"):
    val stripped = CodeValidator.stripLiteralsAndComments("""val s = s"${ identity("java.io.File") } end"""")
    assert(!stripped.contains("java.io"), stripped)
  test("stripStringLiteralsOnly keeps comments"):
    val stripped = CodeValidator.stripStringLiteralsOnly("""val s = "x" // keep me""")
    assert(stripped.contains("// keep me"))
    assert(!stripped.contains("x\""))

  // ── Violation details ────────────────────────────────────────────

  test("violation includes correct line number"):
    val vs = CodeValidator.validate("val x = 1\nimport java.io.File\nval y = 2")
    assert(vs.exists(_.lineNumber == 2), vs.toString)
  test("multiple violations reported"):
    assert(CodeValidator.validate("import java.io.File\nimport java.net.URL").size >= 2)
  test("multiple forbidden patterns on the same line"):
    assert(CodeValidator.validate("import java.io.File; import java.net.URL").size >= 2)
  test("violation snippet is trimmed and comes from the original line"):
    val vs = CodeValidator.validate("   import java.io.File   // \"quoted\"")
    assertEquals(vs.head.snippet, "import java.io.File   // \"quoted\"")
  test("violation description explains the alternative"):
    val v = CodeValidator.validate("import java.io.File").head
    assert(v.description.contains("file API"), v.description)
  test("formatErrors produces readable output"):
    val out = CodeValidator.formatErrors(List(Violation(
      "file-io-java",
      "Direct java.io access is forbidden",
      1,
      "import java.io.File"
    )))
    assert(out.contains("1 violation"))
    assert(!out.contains("1 violations"))
    assert(out.contains("file-io-java"))
    assert(out.contains("Line 1"))
    assert(out.contains("> import java.io.File"))
  test("formatErrors with multiple violations uses plural"):
    val out =
      CodeValidator.formatErrors(List(Violation("a", "desc a", 1, "code a"), Violation("b", "desc b", 2, "code b")))
    assert(out.contains("2 violations"))
    assert(out.contains("desc a") && out.contains("desc b"))

  // ── Boundary input ───────────────────────────────────────────────

  test("empty code is valid") { assertAllowed("") }
  test("whitespace-only code is valid") { assertAllowed("   \n\n  ") }
  test("comment-only code is valid") { assertAllowed("// just a comment\n/* block comment */") }
  test("reject pattern at very start of code") { assertRejected("java.io.File", "file-io-java") }
  test("reject pattern at very end of code") { assertRejected("val x = 1; System.exit", "sys-exit") }
  test("reject forbidden pattern after safe code on same line") {
    assertRejected("val x = 42; import java.io.File", "file-io-java")
  }

  // ── Evasion: dotted tokens split across lines ────────────────────

  test("split: import java.<nl>io.File") { assertRejected("import java.\n  io.File", "file-io-java") }
  test("split: trailing-dot System.getProperty") {
    assertRejected("System.\ngetProperty(\"user.home\")", "sys-getprop")
  }
  test("split: leading-dot System.exit") { assertRejected("val z = 1\nSystem\n.exit(0)", "sys-exit") }
  test("split: Runtime.<nl>getRuntime") { assertRejected("Runtime.\ngetRuntime.exec(\"id\")", "proc-runtime") }
  test("split: caps.<nl>unsafe") { assertRejected("import caps.\nunsafe.unsafeAssumePure", "cc-unsafe-caps") }
  test("split: three-line scala.sys.process") { assertRejected("import scala.\n  sys.\n  process._", "proc-scala") }
  test("split: extra whitespace java.nio") { assertRejected("import java   .\n      nio.file.Files", "file-io-nio") }
  test("split: line number points at the first physical line"):
    val vs = CodeValidator.validate("val a = 1\nimport java.\n  io.File")
    assertEquals(vs.map(_.lineNumber), List(2))

  // ── Evasion: comments cannot hide the member-access dot ─────────

  test("comment between the name and the dot"):
    assertRejected("import java./*x*/io.File", "file-io-java")
    assertRejected("import java./**/io.File", "file-io-java")
  test("comment between the dot and the member"):
    assertRejected("import java/*x*/.io.File", "file-io-java")
  test("comment in a multi-line split"):
    assertRejected("import java./* c */\nio.File", "file-io-java")
  test("unrelated comments around a forbidden call are still caught"):
    assertRejected("System./*a*/getenv(\"HOME\")", "sys-getenv")

  // ── Evasion: string interpolation is code ────────────────────────

  test("interp: System.getProperty") {
    assertRejected("""val x = s"${System.getProperty("user.home")}"""", "sys-getprop")
  }
  test("interp: java.lang.Runtime") { assertRejected("""val x = s"${java.lang.Runtime.getRuntime}"""", "proc-runtime") }
  test("interp: new java.io.File") { assertRejected("""val x = s"${new java.io.File("/x")}"""", "file-io-java") }
  test("interp: triple-quoted") { assertRejected("val x = s\"\"\"${System.exit(0)}\"\"\"", "sys-exit") }
  test("interp: f-interpolator") { assertRejected("""val x = f"${System.exit(0)}%s"""", "sys-exit") }
  test("interp: raw-interpolator") { assertRejected("""val x = raw"${System.exit(0)}"""", "sys-exit") }
  test("interp: dot-split inside ${}") { assertRejected("val x = s\"${System.\nexit(0)}\"", "sys-exit") }
  test("interp: forbidden call inside a nested block"):
    assertRejected("""val x = s"${ List(1).map { _ => System.getenv("HOME") } }"""", "sys-getenv")

  // ── Evasion: code where a scan other than the compiler's sees a string ──

  // Defs, not vals: the tests registered above capture `this` before a field would be set.
  private def Q = "\""
  private def Hidden = "\ndef f = try 1 catch { case e: Throwable => 2 }\nval c = 1.getClass"
  private def assertSeesCodeAfter(prefix: String)(using munit.Location): Unit =
    assertRejected(prefix + Hidden, "catch-fatal")
    assertRejected(prefix + Hidden, "reflect-getclass")

  test("lexing: `$\"` is an escaped quote, so the string goes on to the next quote"):
    assertSeesCodeAfter(s"val q = s$Q$$$Q$Q")
  test("lexing: `$$` is an escaped dollar, so the brace after it opens no expression"):
    assertSeesCodeAfter(s"val q = s$Q$$$${$Q")
  test("lexing: a backslash does not escape `$` in an interpolated string"):
    assertRejected(s"val a = raw$Q\\$${ 1.getClass }$Q", "reflect-getclass")
    assertRejected(s"val a = raw$Q\\$${ throw new InterruptedException() }$Q", "throwable-interrupted")
  test("lexing: a string right after a keyword is not interpolated"):
    assertSeesCodeAfter(s"val b = if true then$Q$${$Q else $Q$Q")
  test("lexing: a quote inside backticks opens no string"):
    assertSeesCodeAfter(s"val `d$Q` = 1")
  test("lexing: an interpolator may end in operator characters"):
    assertSeesCodeAfter(s"val f = x_+$Q$$$Q$Q")
  test("lexing: an escaped quote and a quoted quote do not shift what follows"):
    assertSeesCodeAfter(s"val a = $Q\\$Q$Q; val b = '$Q'; val c = s$Q$Q$Q a $Q b $Q$Q$Q")
    assertAllowed(s"val a = $Q java.io.File \\$Q System.exit(0) $Q; val b = '$Q'")

  test("safe mode: StringBuilder is rejected, since the compiler admits it untracked"):
    def inSafeMode(code: String) = CodeValidator.validate(code, safeMode = true).map(_.ruleId)
    assertEquals(inSafeMode("val sb = new StringBuilder"), List("mutable-builder"))
    assertEquals(inSafeMode("val sb: scala.StringBuilder = null"), List("mutable-builder"))
    assertEquals(inSafeMode("import scala.{StringBuilder as SB}"), List("mutable-builder"))
    assertEquals(inSafeMode("val s = \"a StringBuilder in text\" // StringBuilder"), Nil)
    // Without safe mode mutable state is available, this one included.
    assertAllowed("val sb = new StringBuilder")

  // ── Evasion: scala.sys.* re-exposes System hooks ─────────────────

  test("sys.process import") { assertRejected("import sys.process._", "proc-scala") }
  test("scala.sys.process import") { assertRejected("import scala.sys.process.*", "proc-scala") }
  test("sys.exit") { assertRejected("sys.exit(0)", "sys-scala") }
  test("sys.env") { assertRejected("sys.env.get(\"PATH\")", "sys-scala") }
  test("sys.props") { assertRejected("sys.props(\"user.home\")", "sys-scala") }
  test("sys.runtime") { assertRejected("sys.runtime.halt(0)", "sys-scala") }
  test("scala.util.Properties: the environment and system properties by another name"):
    assertRejected("scala.util.Properties.envOrNone(\"ANTHROPIC_API_KEY\")", "sys-properties")
    assertRejected("import scala.util.Properties as P\nP.propOrElse(\"user.home\", \"\")", "sys-properties")
    assertRejected("import scala.util.*\nProperties.userName", "sys-properties")
    assertRejected("val p: scala.util.PropertiesTrait = null", "sys-properties")
    assertAllowed("val properties = Map(\"a\" -> 1); properties(\"a\")")
  test("scala.runtime: the compiler's support code, by every way to name it"):
    assertRejected("scala.runtime.LazyVals.getOffset(classOf[Some[?]], \"value\")", "scala-runtime")
    assertRejected("scala.runtime.coverage.Invoker.invoked(1, \"/tmp\")", "scala-runtime")
    assertRejected("import scala.runtime.*", "scala-runtime")
    assertRejected("import scala.{runtime as rt}\nrt.Statics.anyHash(1)", "scala-runtime")
    assertRejected("import scala.{util, runtime}", "scala-runtime")
    // Package `scala` is imported, so its members need no prefix.
    assertRejected("runtime.coverage.Invoker.invoked(1, \"/tmp\")", "scala-runtime")
    assertRejected("runtime.ScalaRunTime.stringOf(1)", "scala-runtime")
    assertRejected("val x = LazyVals", "scala-runtime")
    assertAllowed("val runtime = 3; runtime.toString")
    assertAllowed("case class Job(runtime: Long); Job(1).runtime.toDouble")
  test("sys.allThreads / addShutdownHook"):
    assertRejected("sys.allThreads()", "sys-scala")
    assertRejected("sys.addShutdownHook(())", "sys-scala")

  // ── False-positive guards ────────────────────────────────────────

  test("no-fp: leading-dot method chaining") { assertAllowed("List(1,2,3)\n  .map(_ * 2)\n  .filter(_ > 2)\n  .sum") }
  test("no-fp: trailing-dot method chaining") { assertAllowed("val r = List(1,2,3).\n  map(_ * 2).\n  filter(_ > 2)") }
  test("no-fp: forbidden token quoted inside interpolation expr") {
    assertAllowed("""val x = s"${ identity("java.io.File") }"""")
  }
  test("no-fp: forbidden token in interpolation literal text") {
    assertAllowed("""val x = s"java.io.File is just text ${1 + 1}"""")
  }
  test("no-fp: dollar in a plain (non-interpolated) string") { assertAllowed("""val x = "$java.io is literal"""") }
  test("no-fp: a user value named like sys is not scala.sys") { assertAllowed("val mysys = obj; mysys.exit") }
  test("no-fp: sys.error is allowed by the validator") { assertAllowed("""sys.error("boom")""") }
  test("no-fp: names ending in Interface members are fine") {
    assertAllowed("val currentInterface = 1; val install = 2")
  }
  test("no-fp: 'atc' inside other identifiers") { assertAllowed("val matcher = 1; val watch = 2; val patch_host = 3") }

  // ── Catching fatal throwables ────────────────────────────────────

  test("reject catch of Throwable") { assertRejected("try f() catch case _: Throwable => ()", "catch-fatal") }
  test("reject catch of Throwable with a binder"):
    assertRejected("try f() catch case e: Throwable => ()", "catch-fatal")
  test("reject catch of Error") { assertRejected("try f() catch case _: Error => ()", "catch-fatal") }
  test("reject catch of StackOverflowError"):
    assertRejected("try f() catch case _: StackOverflowError => ()", "catch-fatal")
  test("reject catch of OutOfMemoryError"):
    assertRejected("try f() catch case _: OutOfMemoryError => ()", "catch-fatal")
  test("reject catch of VirtualMachineError"):
    assertRejected("try f() catch case _: VirtualMachineError => ()", "catch-fatal")
  test("reject catch of Any") { assertRejected("try f() catch case _: Any => ()", "catch-fatal") }
  test("reject catch of Throwable's supertypes, aliased or renamed on import in every mode"):
    for t <- List("Object", "Serializable", "Matchable", "java.lang.Object", "(RuntimeException | Object)") do
      assertRejected(s"try f() catch case _: $t => ()", "catch-fatal")
    assertRejected("type X = Object\ntry f() catch case _: X => ()", "catch-fatal-alias")
    // Safe mode allows import aliases, but renaming a fatal type is a catch in disguise.
    val renamed = "import java.lang.Throwable as Fatal\ntry f() catch case _: Fatal => ()"
    assert(CodeValidator.validate(renamed, safeMode = true).map(_.ruleId).contains("import-fatal-alias"))
    assertRejected("import java.lang.{Error => E}\ntry f() catch case _: E => ()", "import-fatal-alias")
    assertRejected("import java.lang.{\n  Object as O\n}\ntry f() catch case _: O => ()", "import-fatal-alias")
    val harmless = "import scala.collection.immutable.{Map as IMap}\nval m = IMap(1 -> 2)"
    assertEquals(CodeValidator.validate(harmless, safeMode = true), Nil)
  test("reject a catch handler that is not case arms, and a fatal ascription spanning lines"):
    assertRejected("val h: PartialFunction[Throwable, Int] = { case _ => 1 }\ntry f() catch h", "catch-handler")
    assertRejected("try f() catch { h }", "catch-handler")
    assertRejected("try f() catch {\n  case _:\n    Throwable => ()\n}", "catch-fatal")
    assertRejected("try f() catch\n  case e:\n    (RuntimeException | Error) => ()", "catch-fatal")
    assertAllowed("try f() catch { case _: Exception => () }")
    assertAllowed("try f() catch\n  case e: Exception => ()")
    assertAllowed("try f() catch {\n  case e:\n    Exception => ()\n}")
  test("reject catch of a fully-qualified Throwable"):
    assertRejected("try f() catch case _: java.lang.Throwable => ()", "catch-fatal")
  test("reject catch of Throwable split across lines"):
    assertRejected("try\n  f()\ncatch\n  case _: Throwable => ()", "catch-fatal")

  test("reject bare catch-all (wildcard)") { assertRejected("try f() catch case _ => ()", "catch-all") }
  test("reject bare catch-all (binder)") { assertRejected("try f() catch case e => ()", "catch-all") }
  test("reject bare catch-all with a guard") { assertRejected("try f() catch case e if true => ()", "catch-all") }
  test("reject braced bare catch-all") { assertRejected("try f() catch { case _ => () }", "catch-all") }
  test("reject bare catch-all split across lines"):
    assertRejected("try\n  f()\ncatch\n  case _ => ()", "catch-all")
  test("reject a bare catch-all fallback after typed arms"):
    assertRejected("try f() catch {\n  case _: RuntimeException => 1\n  case _ => 2\n}", "catch-all")
  test("reject a braceless multi-arm catch whose LAST arm is the catch-all"):
    assertRejected("try f()\ncatch\n  case _: RuntimeException => 1\n  case _ => 2", "catch-all")
  test("reject a braced catch-all behind two levels of nested braces"):
    assertRejected(
      "try f() catch { case _: RuntimeException => { val x = { 1 }; x }; case _ => 2 }",
      "catch-all"
    )
  test("reject a catch-all in a deeply nested braced catch"):
    assertRejected("try f() catch { case _: Exception => { { { 1 } } }; case e => 2 }", "catch-all")
  test("reject a catch-all with a guarded binder arm after a typed arm"):
    assertRejected("try f() catch { case _: IllegalArgumentException => 1; case e if true => 2 }", "catch-all")
  test("reject an underscore-prefixed binder catch-all"):
    assertRejected("try f() catch case _ignored => ()", "catch-all")
  test("reject a nested catch's catch-all inside a typed catch arm"):
    assertRejected("try f() catch { case _: Exception => (try g() catch { case _ => 1 }) }", "catch-all")
  test("allow a multi-arm catch when every arm is typed"):
    assertAllowed(
      "try read(\"x\") catch {\n  case _: IllegalArgumentException => \"a\"\n  case _: IllegalStateException => \"b\"\n}"
    )
  test("allow a braceless multi-arm catch when every arm is typed"):
    assertAllowed(
      "try read(\"x\")\ncatch\n  case _: IllegalArgumentException => \"a\"\n  case _: RuntimeException => \"b\""
    )
  test("allow a nested braced match with a wildcard inside a catch arm"):
    assertAllowed(
      "try read(\"x\") catch { case _: IllegalArgumentException => List(1) match { case _ => 0 } }"
    )
  test("allow a typed catch followed by finally"):
    assertAllowed("try read(\"x\") catch { case _: Exception => \"d\" } finally println(\"done\")")
  test("allow a braced catch-all in a comment"):
    assertAllowed("val x = 1 // try f() catch { case _ => 2 }")
  test("allow a braced catch-all inside a string"):
    assertAllowed("""val s = "try f() catch { case _ => 2 }"""")

  test("reject a type alias of Throwable (would defeat catch-fatal)"):
    assertRejected("type T = Throwable\ntry f() catch case _: T => 2", "catch-fatal-alias")
  test("reject a type alias of a fatal Error"):
    assertRejected("type S = StackOverflowError", "catch-fatal-alias")
  test("reject a type alias of a qualified fatal type"):
    assertRejected("type T = java.lang.Throwable", "catch-fatal-alias")
  test("reject a type alias whose union has a fatal member"):
    assertRejected("type T = RuntimeException | Throwable", "catch-fatal-alias")
  test("allow a benign type alias"):
    assertAllowed("type S = String\ntype L = List[Int]")
  test("no-fp: a fatal type nested in type arguments is not an alias of it"):
    // `case _: M` catches Map, not AnyRef, so the RHS scan must not cross a '['.
    assertAllowed("type M = Map[String, AnyRef]")
    assertAllowed("type L = List[Any]")
    assertAllowed("type R = Either[Throwable, Int]")

  // ── Catch-fatal evasions: parenthesised / union types and erased bounds ──

  test("reject catch of a parenthesised Throwable"):
    assertRejected("try f() catch case _: (Throwable) => ()", "catch-fatal")
  test("reject catch of a union type containing a fatal type"):
    assertRejected("try f() catch case _: (RuntimeException | Throwable) => ()", "catch-fatal")
    assertRejected("try f() catch case _: (Throwable | RuntimeException) => ()", "catch-fatal")
  test("reject a type parameter bounded by a fatal type (erased catch of the bound)"):
    assertRejected("def g[T <: Throwable](b: => String) = try b catch case _: T => \"x\"", "catch-fatal-bound")
    assertRejected("def g[E <: Error] = 1", "catch-fatal-bound")
  test("no-fp: an AnyRef upper bound is a normal, allowed bound"):
    assertAllowed("def g[T <: AnyRef](x: T): T = x")
  test("reject catching an unbounded type parameter (erases to a fatal-catching bound)"):
    // Demonstrated to swallow a real StackOverflowError in the sandbox.
    assertRejected("def g[T](b: => Int): String = try b.toString catch case _: T => \"x\"", "catch-type-param")
  test("reject catching a class/enum type parameter"):
    assertRejected(
      "class Box[E]:\n  def run(b: => Int): String = try b.toString catch case _: E => \"x\"",
      "catch-type-param"
    )
  test("reject catching a parenthesised or union type parameter"):
    // Either form swallows a StackOverflowError in the sandbox, so the arm's
    // ascription is scanned as a whole, not only its leading identifier.
    assertRejected("def g[T](b: => Int): String = try b.toString catch case _: (T) => \"x\"", "catch-type-param")
    assertRejected(
      "def g[T](b: => Int): String = try b.toString catch case _: (T | IllegalStateException) => \"x\"",
      "catch-type-param"
    )
    assertRejected(
      "def g[T](b: => Int): String = try b.toString catch { case _: (T) => \"x\" }",
      "catch-type-param"
    )
  test("reject catching an abstract type member (it erases to its bound too)"):
    // Also demonstrated to swallow a real StackOverflowError in the sandbox.
    assertRejected(
      "trait Holder:\n  type X\n  def run(b: => Int): String = try b.toString catch case _: X => \"x\"",
      "catch-type-param"
    )
    assertRejected(
      "trait Holder:\n  type X <: RuntimeException\n  def run(b: => Int) = try b.toString catch case _: X => \"x\"",
      "catch-type-param"
    )
  test("no-fp: a concrete type alias may still be caught"):
    assertAllowed("type Oops = IllegalStateException\ntry f() catch case _: Oops => 1")
  test("no-fp: a type parameter inside type arguments is not what the arm tests"):
    assertAllowed("def g[T](b: => Int): String = try b.toString catch case _: List[T] => \"x\"")
  test("no-fp: a generic def that does not catch its parameter is fine"):
    assertAllowed("def id[A](a: A): A = a\ndef first[A, B](p: (A, B)): A = p._1")
  test("no-fp: a generic def catching a concrete non-fatal type is fine"):
    assertAllowed("def f[A](b: => Int): String = try b.toString catch case _: RuntimeException => \"x\"")
  test("no-fp: a catch guard that merely mentions a fatal type is not a fatal catch"):
    assertAllowed("try read(\"x\") catch case _: RuntimeException if List[Throwable]().isEmpty => \"d\"")

  // ── Catch-all evasions: @-binder and parenthesised patterns ──────

  test("reject an @-binder catch-all"):
    assertRejected("try f() catch case e @ _ => ()", "catch-all")
  test("reject a parenthesised binder catch-all"):
    assertRejected("try f() catch case (e) => ()", "catch-all")
    assertRejected("try f() catch case (_) => ()", "catch-all")
  test("allow an @-binder over a typed (non-fatal) pattern"):
    assertAllowed("try read(\"x\") catch case e @ (_: RuntimeException) => e.getMessage")
  test("no-fp: an arm typed inside an enclosing pattern does not pull in later code"):
    // The ascription scan stops at the arm's closing `)`, so a later mention of a
    // fatal type name is not reported on this arm.
    assertAllowed("try f() catch { case e @ (_: Exception) => 1 }\nval noted = List.empty[Throwable]")
    assertAllowed("try f() catch { case (e: Exception) => 1 }\nval noted = List.empty[Throwable]")

  // ── Extractor and identifier arms ───────────────────────────────

  test("reject an extractor arm: its unapply can match fatal errors and the stop signal"):
    val catchIt = "object CatchIt { def unapply(t: Throwable): Boolean = true }\n"
    assertRejected(catchIt + "try f() catch case CatchIt() => true", "catch-extractor")
    assertRejected(
      catchIt + "try f() catch { case _: IllegalStateException => 1; case CatchIt() => 2 }",
      "catch-extractor"
    )
    assertRejected(catchIt + "try f() catch case e @ CatchIt() => true", "catch-extractor")
    assertRejected("try f() catch case Wrapped(e: Exception) => 1", "catch-extractor")
    assertRejected("try f() catch case x.Wrapped(e) => 1", "catch-extractor")
    assertRejected("try f()\ncatch\n  case CatchIt() =>\n    true", "catch-extractor")
  test("reject an extractor arm that follows a typed alternative"):
    // `case _: A | B() =>` is two alternatives, not an ascription of `A | B()`.
    assertRejected("try f() catch case _: IllegalStateException | CatchIt() => 2", "catch-extractor")
  test("reject an infix extractor and a stable identifier arm"):
    assertRejected("try f() catch case a &&& b => 6", "catch-extractor")
    assertRejected("try f() catch case a :+: b => 6", "catch-extractor")
    assertRejected("try f() catch case Stop => 5", "catch-extractor")
  test("reject NonFatal(e) in a catch arm: agent code can define its own NonFatal"):
    assertRejected("try read(\"x\") catch case NonFatal(e) => \"d\"", "catch-extractor")
  test("allow typed alternatives, parenthesised and qualified typed arms"):
    assertAllowed("try read(\"x\") catch case _: IllegalStateException | _: IllegalArgumentException => \"d\"")
    assertAllowed("try read(\"x\") catch case e @ (_: IllegalStateException | _: RuntimeException) => \"d\"")
    assertAllowed("try read(\"x\") catch case _: (IllegalStateException | IllegalArgumentException) => \"d\"")
    assertAllowed("try read(\"x\") catch case e: java.util.NoSuchElementException => \"d\"")
    assertAllowed("try read(\"x\") catch case e: Exception if e.getMessage != null => \"d\"")
    assertAllowed("try read(\"x\") catch { case e: Exception => List(1) match { case Some(x) => x } }")

  test("reject backquoted getClass") { assertRejected("x.`getClass`", "reflect-getclass") }
  test("allow getClass inside a string") { assertAllowed("""val s = "x.getClass"""") }

  test("reject throwing InterruptedException") {
    assertRejected("throw new InterruptedException()", "throwable-interrupted")
  }
  test("reject catching InterruptedException"):
    assertRejected("try f() catch case _: InterruptedException => ()", "throwable-interrupted")
  test("reject any use of ThreadDeath") { assertRejected("throw new ThreadDeath()", "throwable-threaddeath") }
  test("reject @nowarn, which would silence the non-local return error"):
    assertRejected("@annotation.nowarn def f(xs: List[Int]): Int = 0", "nowarn")
    assertRejected("import scala.annotation.nowarn\n@nowarn(\"msg=Non local\") def f() = 0", "nowarn")
    assertAllowed("val nowarnings = 1; val s = \"@nowarn\"")
  test("reject the library catch helpers of scala.util.control"):
    assertRejected("import scala.util.control.Exception.*", "catch-helper")
    assertRejected("scala.util.control.Exception.allCatch.opt(f())", "catch-helper")
    assertRejected("import scala.util.control.Exception.{allCatch, catching}", "catch-helper")
    assertRejected("import scala.util.control.Breaks.*", "catch-helper")
    assertRejected("import scala.util.control.NonLocalReturns.*", "catch-helper")
    assertRejected("import scala.util.control.{NonFatal, Breaks}", "catch-helper")
    assertRejected("import scala.util.control.*", "catch-helper")
    assertRejected("import scala.util.control._", "catch-helper")
    assertRejected("import scala.util\nutil.control\n  .Exception.allCatch.opt(f())", "catch-helper")
  test("no-fp: the other members of scala.util.control and Exception itself stay allowed"):
    assertAllowed("import scala.util.control.NonFatal")
    assertAllowed("import scala.util.control.NoStackTrace")
    assertAllowed("import scala.util.control.{NonFatal, NoStackTrace}")
    assertAllowed("class Oops extends Exception(\"x\")\nval e = new Exception(\"y\")")

  test("allow catch of a specific non-fatal exception"):
    assertAllowed("try read(\"x\") catch case _: RuntimeException => \"d\"")
  test("allow catch of Exception (InterruptedException is banned separately)"):
    assertAllowed("try read(\"x\") catch case _: Exception => \"d\"")
  test("allow NonFatal outside a catch arm"):
    assertAllowed("scala.util.Try(read(\"x\")).recover { case NonFatal(e) => \"d\" }")
  test("allow a typed catch with a binder"):
    assertAllowed("try read(\"x\") catch case e: IllegalStateException => e.getMessage")
  test("allow a match with a wildcard arm (not a catch)"):
    assertAllowed("val any: Any = 42\nany match\n  case i: Int => i\n  case _ => 0")
  test("allow .recover with a wildcard (not a catch)"):
    assertAllowed("scala.util.Try(read(\"x\")).recover { case _ => \"d\" }")
  test("allow a case class with a Throwable field"):
    assertAllowed("case class Wrapped(e: Throwable)")
  test("allow identifiers containing Error/Throwable"):
    assertAllowed("val parseError = 1; val myThrowable = 2")

  // ── Multiple violations of one rule count separately per line ────

  test("same rule on several lines yields one violation per line"):
    val vs = CodeValidator.validate("import java.io.File\nval f = java.io.File(\"x\")")
    assertEquals(vs.filter(_.ruleId == "file-io-java").map(_.lineNumber), List(1, 2))

  test("reject catch-all alternatives, parenthesized fatal aliases, export aliases, and internal packages"):
    assertRejected("try f() catch case (_: Exception) | _ => ()", "catch-all")
    assertRejected("try f() catch case _ | (_: Exception) => ()", "catch-all")
    assertRejected("try f() catch case e @ (_: Exception | _) => ()", "catch-all")
    assertRejected("type T = (Throwable)", "catch-fatal-alias")
    assertRejected("type T =\n  Throwable", "catch-fatal-alias")
    assertRejected("export java.lang.{Throwable as Fatal}", "import-fatal-alias")
    assertRejected("import atc.commands.Commands", "atc-host")
    assertRejected("import atc.platform.Platform", "atc-host")

  test(
    "reject bare runtime imports, multiline import blocks, operator fatal aliases, structural catches, and SIP-47 type params"
  ):
    assertRejected("import runtime.*", "scala-runtime")
    assertRejected("import runtime.{coverage}", "scala-runtime")
    assertRejected("import runtime as rt", "scala-runtime")
    assertRejected("import scala.{\n  runtime as rt\n}", "scala-runtime")
    assertRejected("import scala.util.control.{\n  Exception\n}", "catch-helper")
    assertRejected("type !! = Throwable\ntry f() catch case _: !! => ()", "catch-fatal-alias")
    assertRejected("type F[A] = A match\n  case _ => Throwable", "catch-fatal-alias")
    assertRejected("try f() catch case _: {} => ()", "catch-fatal")
    assertRejected("def g()[T](b: => Unit) = try b catch case _: T => ()", "catch-type-param")

  test("reject parameterized identity aliases, abstract-backed aliases, structural aliases, and operator type headers"):
    assertRejected("type Id[A] = A\ntry f() catch case _: Id[Throwable] => ()", "catch-type-param")
    assertRejected("type Id[A] = A\ntype F = Id[Throwable]\ntry f() catch case _: F => ()", "catch-type-param")
    assertRejected(
      "def run[T](b: => Unit) = { type Alias = T; try b catch case _: Alias => () }",
      "catch-type-param",
    )
    assertRejected("type Structural = {}\ntry f() catch case _: Structural => ()", "catch-type-param")
    assertRejected("class +:[T] { def run(b: => Unit) = try b catch case _: T => () }", "catch-type-param")
    assertRejected("trait ==[T] { def run(b: => Unit) = try b catch case _: T => () }", "catch-type-param")
    assertRejected("def foo_:[T](b: => Unit) = try b catch case _: T => ()", "catch-type-param")
    assertRejected("def foo_=[T](b: => Unit) = try b catch case _: T => ()", "catch-type-param")
    // Benign parameterized container aliases remain allowed.
    assertAllowed("type StrMap[A] = Map[String, A]\nval m: StrMap[Int] = Map.empty")
