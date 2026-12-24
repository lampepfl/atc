package atc

import atc.confine.CommandSandbox
import atc.evaluator.{Channel, Decoder, Encoder, EvaluatorSession, ProtocolException, Rpc}
import atc.host.HostDispatch
import atc.llm.LocalServer
import atc.perms.*
import atc.platform.{Platform, PlatformPath}
import atc.sandbox.SandboxConfig

import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.file.{Files, Paths}
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.jar.{Attributes, JarOutputStream, Manifest}
import scala.jdk.CollectionConverters.*

/** The agent's REPL in a separate evaluator process: every API call crosses to the host,
  * and the process itself runs under the OS sandbox where there is one. */
class EvaluatorSuite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  private lazy val sandbox: CommandSandbox = CommandSandbox.detect("auto")

  test("the evaluator expands manifest classpaths with relative URLs, spaces and cycles"):
    val root = TestEnv.tempDir("atc-classpath").toRealPath().nn
    val classes = Files.createDirectories(root.resolve("classes with spaces")).nn
    def jar(name: String, classpath: String): java.nio.file.Path =
      val manifest = Manifest()
      manifest.getMainAttributes.nn.put(Attributes.Name.MANIFEST_VERSION, "1.0")
      manifest.getMainAttributes.nn.put(Attributes.Name.CLASS_PATH, classpath)
      val path = root.resolve(name).nn
      JarOutputStream(Files.newOutputStream(path), manifest).close()
      path
    val dependency = jar("dependency.jar", "launcher.jar")
    val launcher = jar("launcher.jar", "dependency.jar classes%20with%20spaces/ missing.jar")
    assertEquals(EvaluatorSession.classpathEntries(launcher.toString), List(launcher, dependency, classes))

  test("the Windows launcher loads classes from Unicode paths and preserves the library environment"):
    val root = TestEnv.tempDir("atc-java-classpath").toRealPath().nn
    val classes = Files.createDirectories(root.resolve("classes with spaces λ")).nn
    val source = classes.resolve("ClasspathProbe.java").nn
    Files.writeString(
      source,
      s"""public class ClasspathProbe {
         |  public static void main(String[] args) throws Exception {
         |    System.out.write(System.getenv("${LauncherEnvironment.LibraryClasspath}").getBytes(java.nio.charset.StandardCharsets.UTF_8));
         |  }
         |}
         |""".stripMargin
    )
    assertEquals(javax.tools.ToolProvider.getSystemJavaCompiler.nn.run(null, null, null, source.toString), 0)
    val jar = EvaluatorSession.javaClasspathJar(root, List(classes))
    val java = ProcessFixture.javaCommand("unused").head
    val builder = ProcessBuilder(java, "-cp", jar.getFileName.toString, "ClasspathProbe").directory(root.toFile).nn
    builder.environment().nn.put(LauncherEnvironment.LibraryClasspath, classes.toString)
    val result = ProcessFixture.run(
      builder,
      "Java classpath manifest",
      30_000
    )
    assertEquals(result.exitCode, 0, result.stderr)
    assertEquals(result.stdout, classes.toString)

  private def withSession[T](env: TestEnv, mode: Mode = Mode.Full, timeout: Option[Long] = Some(60_000L))(
    body: EvaluatorSession => T
  ): T =
    if Platform.isWindows && ProcessEnvironment.get("ATC_REQUIRE_MXC_TESTS").contains("1") then
      assert(sandbox.confined, sandbox.describe)
    assume(!Platform.isWindows || sandbox.confined, "Windows MXC is unavailable")
    env.policy.mode = mode
    val session = EvaluatorSession.start(SandboxConfig(true, mode, timeout), env.host, sandbox)
    env.session = Some(session) // host-side prints go to the evaluator, as in the application
    try body(session)
    finally session.close()

  test("the evaluator runs code and forwards file operations to the host"):
    val env = TestEnv(prefix = "atc-evaluator")
    env.file("a.txt", "hello")
    withSession(env): session =>
      val read = session.run("""read("a.txt").length""")
      assert(read.success && read.output.contains("5"), read.render)
      val written = session.run("""write("b.txt", "written"); println("done")""")
      assert(written.success && written.output.contains("done"), written.render)
      assertEquals(env.contents("b.txt"), "written")
      val outside = ujson.write(TestEnv.outsideDir().resolve("private.txt").toString)
      val denied = session.run(s"read($outside)")
      assert(!denied.success && denied.render.contains("Access denied"), denied.render)

  test("the evaluator forwards named inputs, images, scoped memory and environment overrides"):
    val env = TestEnv(
      commands = List(ProcessFixture.pattern("value")),
      environmentRules = List(EnvironmentRule("ATC_SAMPLE", List("sample"))),
      prefix = "atc-evaluator-inputs",
    )
    Files.write(env.root.resolve("sample.png"), TestImages.pngBytes())
    env.decisions = List(Decision.AllowOnce)
    withSession(env): session =>
      val result = session.run(
        """viewImage("sample.png")
          |requestMemory("global/prefs", Access.Write, "save") {
          |  remember("global/prefs/theme", texts("value"))
          |  println(memoryEntry("global/prefs/theme").read().map(_.content))
          |}
          |println(help("execReadOnly").contains("execReadOnly"))""".stripMargin,
        Map("value" -> "dark"),
        () => false
      )
      assert(result.success && result.output.contains("Some(dark)") && result.output.contains("true"), result.render)
      assertEquals(result.images.size, 1)
      assertEquals(env.policy.openScopeCount, 0)
      val command = ScalaSource.stringLiteral(ProcessFixture.command("value", "ATC_SAMPLE"))
      val value = session.run(s"""withEnv(Map("ATC_SAMPLE" -> "sample")) { println(exec($command).stdout) }""")
      assert(value.success && value.output.contains("sample"), value.render)
      assert(session.run("texts.isEmpty").output.contains("true"))

  test("a monitor runs in the evaluator and sends its result to the host"):
    val env = TestEnv(prefix = "atc-evaluator-monitor")
    env.file("message", "from evaluator")
    withSession(env): session =>
      val result = session.run(
        """addMonitor("reader", Schedule(everyMs = 1000, maxRuns = 1)) { () => send => send(read("message")) }"""
      )
      assert(result.success, result.render)
      val deadline = System.nanoTime() + 10_000_000_000L
      while env.host.runningMonitors.nonEmpty && System.nanoTime() < deadline do Thread.sleep(20)
      assertEquals(env.monitorMessages.synchronized(env.monitorMessages.toList), List((1, "reader", "from evaluator")))

  test("definitions persist between runs, and compile errors come back as results"):
    val env = TestEnv(prefix = "atc-evaluator-defs")
    withSession(env): session =>
      assert(session.run("val x = 41").success)
      assert(session.run("x + 1").output.contains("42"))
      val broken = session.run("val y: Int = \"no\"")
      assert(!broken.success && broken.render.contains("Found"), broken.render)

  test("a request block runs its callback in the evaluator and closes its scope"):
    val env = TestEnv(prefix = "atc-evaluator-request")
    val outside = TestEnv.outsideDir("from-outside")
    env.decisions = List(Decision.AllowOnce)
    withSession(env): session =>
      val code = s"""requestFiles(${env.scalaString(outside)}) { read(${env.scalaString(outside.resolve("o.txt"))}) }"""
      val result = session.run(code)
      assert(result.success && result.output.contains("from-outside"), result.render)
      assertEquals(env.policy.openScopeCount, 0)

  test("prints from the evaluator and from the host reach the result in order"):
    val env = TestEnv(prefix = "atc-evaluator-print")
    env.file("f.txt", "file line")
    withSession(env): session =>
      val result = session.run("""println("before"); cat("f.txt"); println("after")""")
      val output = result.output
      assert(output.indexOf("before") < output.indexOf("file line"), output)
      assert(output.indexOf("file line") < output.indexOf("after"), output)
      assert(env.userOut.toString.contains("before"), env.userOut.toString)

  test("parallel tasks call the host from their own threads"):
    val env = TestEnv(prefix = "atc-evaluator-parallel")
    env.file("a.txt", "abc")
    withSession(env): session =>
      val result = session.run("""parallel(List.fill(6)(() => read("a.txt").length)).sum""")
      assert(result.success && result.output.contains("18"), result.render)

  test("classified values stay masked for the model and readable for the user"):
    val env = TestEnv(prefix = "atc-evaluator-classified")
    withSession(env): session =>
      val result = session.run("""println(classify("s3cr3t").map(_.toUpperCase))""")
      assert(
        result.success && !result.output.contains("S3CR3T") && result.output.contains("Classified(***)"),
        result.render
      )
      assert(env.userOut.toString.contains("S3CR3T"), env.userOut.toString)

  test("a classified block runs in the evaluator and reads classified files for the user only"):
    val env = TestEnv(mkRules = TestEnv.withSecrets, prefix = "atc-evaluator-block")
    env.file("secrets/k.txt", "s3cr3t-in-a-file")
    withSession(env): session =>
      val result = session.run("""println(classified { read("secrets/k.txt").toUpperCase })""")
      assert(
        result.success && !result.output.contains("S3CR3T") && result.output.contains("Classified(***)"),
        result.render
      )
      assert(env.userOut.toString.contains("S3CR3T-IN-A-FILE"), env.userOut.toString)
      val written = session.run("""classified { write("public.txt", read("secrets/k.txt")) }""")
      assert(!written.success, "a classified block writes nothing: write does not compile there")
      assert(!env.existsOnDisk("public.txt"))
      assertEquals(env.policy.openScopeCount, 0)

  test("control flow that depends on a classified value stays inside it, and so does its failure"):
    val env = TestEnv(mkRules = TestEnv.withSecrets, prefix = "atc-evaluator-control")
    env.file("secrets/k.txt", "S")
    withSession(env): session =>
      assert(session.run("""val c = classified { read("secrets/k.txt") }""").success)
      // Scala 3 rejects non-local returns before the callback can run.
      for code <- List(
          "c.map(s => if s.nonEmpty then return true else 0)",
          "classified { if c.reveal.nonEmpty then return true else 0 }",
        )
      do
        val result = session.run(s"def bit(): Boolean = { $code; false }")
        assert(!result.success && result.render.contains("Non local returns"), result.render)
      val written = session.run(
        """class Boom extends RuntimeException { override def getMessage: String = throw IllegalStateException("seen") }
          |writeClassified("secrets/n.txt", c.map(_ => throw Boom()))
          |println("written")""".stripMargin
      )
      assert(written.success && written.output.contains("written"), written.render)

  test("an interrupted loop stops and the session stays usable"):
    val env = TestEnv(prefix = "atc-evaluator-interrupt")
    withSession(env, timeout = None): session =>
      val stopper = Thread(() => { Thread.sleep(1500); session.interrupt() })
      stopper.start()
      val stopped = session.run("while true do ()")
      assert(!stopped.success, stopped.render)
      assert(session.alive)
      assert(session.run("1 + 1").output.contains("2"))

  test("an interrupt during a run with a time limit stops the command the host runs for it"):
    val env = TestEnv(commands = List(ProcessFixture.pattern("sleep")), prefix = "atc-evaluator-stop-command")
    def sleeping = ProcessHandle.current().nn.descendants().nn.iterator().nn.asScala
      .exists(p =>
        p.info().nn.arguments().nn.orElse(Array.empty[String]).nn.toList.takeRight(3) ==
          List("atc.TestProcess", "sleep", "30000")
      )
    withSession(env): session =>
      val stopper = Thread: () =>
        val deadline = System.nanoTime() + 20_000_000_000L
        while !sleeping && System.nanoTime() < deadline do Thread.sleep(100)
        session.interrupt()
      stopper.start()
      val stopped = session.run(s"""exec(${ujson.write(ProcessFixture.command("sleep", "30000"))})""")
      assert(!stopped.success, stopped.render)
      val deadline = System.nanoTime() + 5_000_000_000L
      while sleeping && System.nanoTime() < deadline do Thread.sleep(100)
      assert(!sleeping, "the command outlived the interrupt")
      assert(session.alive)

  test("the time limit is the host's: a loop stops at it, inside a classified block too, and the session goes on"):
    val env = TestEnv(prefix = "atc-evaluator-timeout")
    withSession(env, timeout = Some(2000L)): session =>
      assert(session.run("val kept = 41").success)
      for code <- List("while true do ()", "classified { while true do (); 1 }") do
        val stopped = session.run(code)
        assert(!stopped.success && stopped.render.contains("timed out after 2000ms"), stopped.render)
        assert(session.alive, s"the evaluator was ended for: $code")
      assert(session.run("kept + 1").output.contains("42"), "the definitions are kept")

  test("the stop of one run does not end the next"):
    val env = TestEnv(commands = List(ProcessFixture.pattern("sleep")), prefix = "atc-evaluator-next-run")
    withSession(env, timeout = None): session =>
      val stopper = Thread(() => { Thread.sleep(1000); session.interrupt() })
      stopper.start()
      assert(!session.run("while true do ()").success)
      // Runs past the grace period that began with the first run's stop.
      val next = session.run(s"""exec(${ujson.write(ProcessFixture.command("sleep", "6000"))}).exitCode""")
      assert(next.success && next.output.contains("0"), next.render)

  test("a result too large for the channel is an error, and the session goes on"):
    val env = TestEnv(prefix = "atc-evaluator-large")
    Files.write(env.root.resolve("big.txt"), Array.fill[Byte](70 * 1024 * 1024)('a'.toByte))
    withSession(env): session =>
      val large = session.run("""read("big.txt").length""")
      assert(!large.success && large.render.contains("more than the channel carries"), large.render)
      assert(session.run("1 + 1").output.contains("2"))

  test("a run that ignores the stop is ended with its process"):
    val env = TestEnv(prefix = "atc-evaluator-kill")
    withSession(env, timeout = None): session =>
      val stopper = Thread(() => { Thread.sleep(1500); session.interrupt() })
      stopper.start()
      // JDK code, which the REPL does not instrument, never looks at the stop flag, and this
      // power takes far longer than the grace period.
      val result = session.run("BigInt(3).pow(200000000).bitLength")
      assert(!result.success && result.render.contains("evaluator process stopped"), result.render)
      assert(!session.alive)

  test("the evaluator's OS sandbox lets it read the JDK and nothing of the user's"):
    assume(sandbox.confined, s"no OS sandbox here: ${sandbox.describe}")
    val work = PlatformPath.canonical(TestEnv.tempDir("atc-evaluator-probe"))
    val probe = work.resolve("Probe.java").nn
    val secret = PlatformPath.canonical(Files.createTempFile(PlatformPath.userHome, ".atc-probe", ".txt").nn)
    Files.writeString(secret, "user data")
    Files.writeString(
      probe,
      s"""public class Probe {
         |  static void attempt(String what, java.util.concurrent.Callable<Object> body) {
         |    try { body.call(); System.out.println(what + " allowed"); }
         |    catch (Throwable e) { System.out.println(what + " denied"); }
         |  }
         |  public static void main(String[] args) {
         |    attempt("home", () -> java.nio.file.Files.readString(java.nio.file.Path.of(${ujson.write(
          secret.toString
        )})));
         |    attempt("network", () -> new java.net.Socket("1.1.1.1", 443));
         |    attempt("write", () -> java.nio.file.Files.writeString(java.nio.file.Path.of(${ujson.write(
          work.toString
        )}, "out.txt"), "x"));
         |    attempt("exec", () -> new ProcessBuilder("/bin/echo").start().waitFor());
         |  }
         |}""".stripMargin,
    )
    try
      val java = PlatformPath.canonical(
        Paths.get(System.getProperty("java.home"), "bin", if Platform.isWindows then "java.exe" else "java").nn
      )
      val javaHome = PlatformPath.canonical(Paths.get(System.getProperty("java.home")).nn)
      val launch = sandbox.evaluator(java, List(javaHome, work)).get
      val builder = ProcessBuilder((launch.prefix ++ List(java.toString, "-Xlog:disable", probe.toString)).asJava)
        .directory(work.toFile).redirectErrorStream(true)
      builder.environment().nn.clear()
      val process = launch.start(builder)
      val output = String(process.getInputStream.nn.readAllBytes().nn)
      process.waitFor()
      // On Linux a program the evaluator starts stays inside the same sandbox; the macOS
      // profile allows executing nothing but `java`.
      for what <- List("home", "network", "write") ++ Option.when(atc.platform.Platform.isMac)("exec") do
        assert(output.contains(s"$what denied"), output)
    finally Files.deleteIfExists(secret)

  test(
    "oversized writeClassified stays failure-blind, http preserves headers, and addMonitor/withNetwork validate early"
  ):
    val env = TestEnv(mkRules = TestEnv.withSecrets, hosts = List("127.0.0.1"), prefix = "atc-evaluator-hardening")
    val server = LocalServer.start: http =>
      http.createContext(
        "/",
        exchange =>
          val custom = Option(exchange.getRequestHeaders.nn.getFirst("X-Custom")).getOrElse("missing")
          val body = s"${exchange.getRequestMethod}:$custom".getBytes("UTF-8")
          exchange.sendResponseHeaders(200, body.length.toLong)
          exchange.getResponseBody.nn.write(body)
          exchange.close()
      )
    try
      withSession(env): session =>
        // 1. Oversized classified payload (>32 MiB) degrades to failure-blind empty write, not a plain frame error.
        val oversized = session.run(
          """writeClassified("secrets/huge.txt", classify("x" * (33 * 1024 * 1024)))
            |println("ok")""".stripMargin
        )
        assert(oversized.success && oversized.output.contains("ok"), oversized.render)
        assert(env.existsOnDisk("secrets/huge.txt"))
        assertEquals(env.contents("secrets/huge.txt"), "")
        // 2. httpPost and httpRequest preserve custom headers when contentType/body are omitted.
        val http = session.run(
          s"""val a = httpPost(${ujson.write(server.url + "/p")}, "body", Map("X-Custom" -> "post-hdr"))
             |val b = httpRequest("PUT", ${ujson.write(server.url + "/r")}, Map("X-Custom" -> "req-hdr")).body
             |println(a + "|" + b)""".stripMargin
        )
        assert(http.success && http.output.contains("POST:post-hdr|PUT:req-hdr"), http.render)
        // 3. addMonitor validates Schedule on the host before executing create()'s side effects.
        val monitor = session.run(
          """val outcome =
            |  try { addMonitor("bad", Schedule(everyMs = 1)) { () => throw IllegalStateException("create-ran") }; "ok" }
            |  catch
            |    case _: IllegalArgumentException => "validated-early"
            |    case e: IllegalStateException => e.getMessage
            |println(outcome)""".stripMargin
        )
        assert(monitor.success && monitor.output.contains("validated-early"), monitor.render)
        // 4. withNetwork validates mode on the host via CheckWithNetwork before running its body.
        env.policy.mode = Mode.Local
        val localNet = session.run("""withNetwork { println("body-ran"); 1 }""")
        assert(!localNet.success && !localNet.output.contains("body-ran"), localNet.render)
    finally server.close()

  test("Channel closes on untrusted protocol errors, bounds encodeError, rejects idle RPC, and handles nested cancel"):
    // 1. encodeError handles throwing getMessage and huge messages without throwing or blowing frame limits.
    val throwing = new RuntimeException("ignored"):
      override def getMessage: String = throw IllegalStateException("broken getMessage")
    val decodedThrowing = Channel.decodeError(Channel.encodeError(throwing))
    assert(decodedThrowing.getMessage.nn.nonEmpty)
    val huge = IllegalArgumentException("a" * 200_000)
    val decodedHuge = Channel.decodeError(Channel.encodeError(huge))
    assert(decodedHuge.isInstanceOf[IllegalArgumentException])
    assert(decodedHuge.getMessage.nn.length < 70_000)

    // 2. HostDispatch rejects RPCs while idle (isActive() == false and no monitor running).
    val env = TestEnv(prefix = "atc-dispatch-idle")
    val dummyOut = java.io.ByteArrayOutputStream()
    val dummyChannel = Channel("dummy", java.io.ByteArrayInputStream(Array.emptyByteArray), dummyOut, 0)
    val dispatch = HostDispatch(env.host, dummyChannel, isActive = () => false)
    val idle = intercept[SecurityException](dispatch.handle(Rpc.Texts, Array.emptyByteArray))
    assert(idle.getMessage.nn.contains("while idle"), idle.getMessage)

    def socketPair(): (Socket, Socket) =
      val srv = ServerSocket(0, 1, InetAddress.getLoopbackAddress)
      try
        val client = Socket(InetAddress.getLoopbackAddress, srv.getLocalPort)
        val server = srv.accept().nn
        (client, server)
      finally srv.close()

    // 3. Malformed payload closes an untrusted channel (`closeOnProtocolError = true`).
    val (s1a, s1b) = socketPair()
    val hostCh = Channel("host-proto", s1a.getInputStream.nn, s1a.getOutputStream.nn, 0, closeOnProtocolError = true)
    val evalCh = Channel("eval-proto", s1b.getInputStream.nn, s1b.getOutputStream.nn, 1)
    hostCh.handler = (_, payload) =>
      Decoder(payload).string() // truncated payload triggers ProtocolException
      Array.emptyByteArray
    hostCh.start()
    evalCh.start()
    try
      intercept[java.io.IOException](evalCh.call("bad", Array[Byte](0, 0, 0, 50)))
      val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
      while !hostCh.isClosed && System.nanoTime() < deadline do Thread.sleep(10)
      assert(hostCh.isClosed, "host channel must close on ProtocolException")
    finally
      hostCh.close()
      evalCh.close()
      s1a.close()
      s1b.close()

    // 4. Nested depth-2 callback cancellation interrupts inner callback and cleanly restores outer call.
    val (s2a, s2b) = socketPair()
    val left = Channel("left", s2a.getInputStream.nn, s2a.getOutputStream.nn, 0)
    val right = Channel("right", s2b.getInputStream.nn, s2b.getOutputStream.nn, 1)
    val inInner = CountDownLatch(1)
    val innerInterrupted = CountDownLatch(1)
    right.handler = (m, _) =>
      m match
        case "outer" =>
          try right.call("cb1", Array.emptyByteArray)
          catch case _: InterruptedException => "outer-recovered".getBytes("UTF-8")
        case "cb2" =>
          inInner.countDown()
          try Thread.sleep(10_000)
          catch case _: InterruptedException => innerInterrupted.countDown()
          Array.emptyByteArray
        case _ => Array.emptyByteArray
    left.handler = (m, _) =>
      m match
        case "cb1" => left.call("cb2", Array.emptyByteArray)
        case _ => Array.emptyByteArray
    left.start()
    right.start()
    try
      val conv = left.newConversation()
      val canceller = Threads.startVirtual("cancel-nested"): () =>
        assert(inInner.await(5, TimeUnit.SECONDS))
        left.cancel(conv)
      val res = left.withConversation(conv)(left.call("outer", Array.emptyByteArray))
      canceller.join(5000)
      assert(innerInterrupted.await(5, TimeUnit.SECONDS), "inner depth-2 callback must be interrupted")
      assertEquals(String(res, "UTF-8"), "outer-recovered")
    finally
      left.close()
      right.close()
      s2a.close()
      s2b.close()
