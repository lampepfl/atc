package atc.host

import atc.{ProcessFixture, TestEnv}
import atc.lib.{Classified, Exec, FileSystem, Sealed}
import atc.perms.*

import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import scala.annotation.nowarn
import scala.util.Try

/** `Classified` semantics: the host implementation as a value, and the file
  * system / output / LLM sinks that enforce the classified boundary. */
class ClassifiedSuite extends munit.FunSuite:

  private val nl = System.lineSeparator

  val env =
    TestEnv(mkRules = TestEnv.withSecrets, commands = List(ProcessFixture.pattern("cat")), prefix = "atc-classified")
  import env.given
  import env.host.*

  env.file("public.txt", "public data")
  env.file("secrets/data.txt", "TOP SECRET DATA")
  env.file("secrets/docs/deep.txt", "DEEPER SECRET")
  env.file(".env", "API_KEY=abc")
  env.file("config/.env", "NESTED=1")

  override def beforeEach(context: BeforeEach): Unit = env.reset()

  private def secret(rel: String): FileEntryImpl =
    FileEntryImpl(env.fs.asInstanceOf[FileSystemImpl], env.host.entryPath(rel))

  private def inBlock[T](op: FileSystem ?=> T)(using parent: FileSystem): Classified[T] =
    env.host.classified(using parent, summon[Exec])((_: Sealed, f: FileSystem, _: Exec) ?=> op(using f))

  // ── ClassifiedImpl as a value ────────────────────────────────────

  test("wrap creates a classified value whose toString hides the content"):
    val c = ClassifiedImpl.wrap("secret-password")
    assertEquals(c.toString, "Classified(***)")
    assertEquals(s"$c", "Classified(***)")
    assertEquals(TestEnv.reveal(c), "secret-password")

  test("map transforms with a pure function and stays classified"):
    val upper = ClassifiedImpl.wrap("hello").map(_.toUpperCase)
    assertEquals(upper.toString, "Classified(***)")
    assertEquals(TestEnv.reveal(upper), "HELLO")

  test("a classified block can combine values with reveal"):
    val first = classify("a")
    val second = classify(1)
    val both = classified { (first.reveal, second.reveal) }
    assertEquals(TestEnv.reveal(both), ("a", 1))

  test("an exception thrown inside map does not leak the value"):
    val secret = ClassifiedImpl.wrap("super-secret-password")
    val failed = secret.map(s => throw RuntimeException(s"leaked: $s"))
    assertEquals(failed.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(failed).isFailure)

  test("fatal errors and control throwables inside map and classified stay classified failures"):
    // A secret-dependent stack overflow or non-local return that left `map` could be
    // observed by a catch or `finally` in agent code.
    val thrown = List[Throwable](
      StackOverflowError(),
      OutOfMemoryError("boom"),
      scala.runtime.NonLocalReturnControl(Object(), true),
      new scala.util.control.ControlThrowable {},
    )
    for t <- thrown do
      assert(ClassifiedImpl.unwrap(ClassifiedImpl.wrap("x").map[Int](_ => throw t)).isFailure, t.toString)
      assert(ClassifiedImpl.unwrap(inBlock[Int](throw t)).isFailure, t.toString)

  test("the stop signals propagate through map and classified, never kept as a failure"):
    // Caught by hand rather than with `intercept`, so no fatal error reaches the runner.
    val stopSignals = List[Throwable](ThreadDeath(): @nowarn("cat=deprecation"), InterruptedException())
    for stop <- stopSignals do
      def propagates(op: => Unit): Boolean =
        try { op; false }
        catch case t: Throwable => t eq stop
      assert(propagates(ClassifiedImpl.wrap("x").map[Int](_ => throw stop)), stop.toString)
      assert(propagates(inBlock[Int](throw stop)), stop.toString)

  test("a break inside a classified computation stays in the classified value"):
    import scala.util.control.Breaks.{break, breakable}
    var escaped = true
    breakable:
      assert(ClassifiedImpl.unwrap(ClassifiedImpl.wrap("x").map[Int](_ => break())).isFailure)
      assert(ClassifiedImpl.unwrap(inBlock(break())).isFailure)
      escaped = false
    assert(!escaped, "the break left the computation")

  test("a classified block sees no process started outside it and asks for nothing"):
    env.host.spawn(ProcessFixture.command("cat"))(using summon[Exec], fs)
    try
      assert(env.host.runningProcesses.nonEmpty)
      val listed = env.host.classified(using fs, summon[Exec])((_: Sealed, _: FileSystem, e: Exec) ?=>
        env.host.runningProcesses(using e).size
      )
      assertEquals(TestEnv.reveal(listed), 0)
      val sealedScope = env.policy.openSealedScope(ScopeId.Base)
      try
        intercept[SecurityException](env.policy.requestExec(sealedScope, List("ls"), "test"))
        intercept[SecurityException](env.policy.requestNet(sealedScope, List("example.com"), "test"))
        intercept[SecurityException](env.policy.requestFile(sealedScope, env.root, Access.Read, "test"))
      finally env.policy.closeScope(sealedScope)
    finally env.host.killProcesses()

  test("map on a failed value short-circuits without running the function"):
    val failed = ClassifiedImpl.wrap("secret").map(_ => throw RuntimeException("boom"))
    var executed = false
    val r = failed.map: _ =>
      executed = true; "should not run"
    assert(!executed)
    assert(ClassifiedImpl.unwrap(r).isFailure)

  test("a failed effect stays classified"):
    val c = ClassifiedImpl(Try(throw IllegalArgumentException("nope")))
    assert(ClassifiedImpl.unwrap(c).isFailure)
    assertEquals(c.toString, "Classified(***)")

  test("classified values compare by reference only (no equality oracle)"):
    val a = ClassifiedImpl.wrap("guess")
    val b = ClassifiedImpl.wrap("guess")
    assert(a != b)
    assert(a == a)

  test("a foreign Classified implementation is rejected at the sinks"):
    val foreign = new Classified[String]:
      def map[B](op: String => B): Classified[B] = this.asInstanceOf[Classified[B]]
    intercept[SecurityException](ClassifiedImpl.unwrap(foreign))

  // ── Host-level enforcement ──────────────────────────────────────

  test("isClassified reflects the policy"):
    assert(secret("secrets/data.txt").isClassified)
    assert(secret("secrets/docs/deep.txt").isClassified)
    assert(secret("secrets").isClassified)
    assert(secret(".env").isClassified)
    assert(secret("config/.env").isClassified)
    assert(!secret("public.txt").isClassified)
    assert(!secret("config").isClassified)

  test("content-revealing operations on a classified file throw and name the alternative"):
    val f = secret("secrets/data.txt")
    for op <- List[() => Any](
        () => f.read(),
        () => f.readBytes(),
        () => f.readLines(),
        () => f.forEachLine((_, _) => ()),
        () => read("secrets/data.txt"),
        () => readLines("secrets/data.txt"),
        () => grep("secrets/data.txt", "SECRET"),
        () => cat("secrets/data.txt"),
        () => sed("secrets/data.txt", "S", "x"),
        () => replaceLines("secrets/data.txt", 1, 1, "x"),
        () => insertLines("secrets/data.txt", 1, "x"),
      )
    do
      val e = intercept[SecurityException](op())
      assert(e.getMessage.nn.contains("classified"), e.getMessage)
      assert(e.getMessage.nn.contains("classified { ... } block"), e.getMessage)

  test("move/copy out of a classified path are refused (the read check fires first), nothing is created"):
    intercept[SecurityException](move("secrets/data.txt", "moved.txt"))
    intercept[SecurityException](copy("secrets/data.txt", "copied.txt"))
    assert(!env.existsOnDisk("moved.txt") && !env.existsOnDisk("copied.txt"))
    assertEquals(env.contents("secrets/data.txt"), "TOP SECRET DATA") // and the source is untouched

  test("plain writes into a classified path are refused"):
    val f = secret("secrets/data.txt")
    val e1 = intercept[SecurityException](f.write("nope"))
    assert(e1.getMessage.nn.contains("writeClassified"), e1.getMessage) // what to use instead
    intercept[SecurityException](f.append("nope"))
    intercept[SecurityException](write("secrets/other.txt", "x"))
    intercept[SecurityException](append("secrets/other.txt", "x"))
    assertEquals(env.contents("secrets/data.txt"), "TOP SECRET DATA")
    assert(!env.existsOnDisk("secrets/other.txt"))

  test("structure of a classified directory is hidden from plain listings"):
    val d = secret("secrets")
    val e = intercept[SecurityException](d.children)
    assert(e.getMessage.nn.contains("classified { ... } block"), e.getMessage)
    intercept[SecurityException](d.walk())
    intercept[SecurityException](ls("secrets"))
    intercept[SecurityException](walk("secrets"))
    // ... but its existence in the parent is visible, and it is not entered
    val top = ls(".").map(p => Path.of(p).getFileName.toString)
    assert(top.contains("secrets"), top.toString)
    val walked = walk(".").map(env.rel)
    assert(walked.contains("secrets"))
    assert(!walked.exists(_.startsWith("secrets/")), walked.toString)
    // classified files under a non-classified directory are listed but unreadable
    assert(walked.contains(".env"), walked.toString)
    assert(walked.contains("config/.env"), walked.toString)
    intercept[SecurityException](read(".env"))

  test("grepRecursive and find skip / respect classified files"):
    val matches = grepRecursive(".", "SECRET|API_KEY|public")
    assert(matches.exists(_.file.endsWith("public.txt")), matches.toString)
    assert(!matches.exists(_.line.contains("SECRET")), matches.toString)
    assert(!matches.exists(_.line.contains("API_KEY")), matches.toString)
    val found = find(".", "*.txt").map(env.rel)
    assert(found.contains("public.txt"))
    assert(!found.exists(_.startsWith("secrets/")), found.toString)

  test("metadata operations work on classified paths"):
    val f = secret("secrets/data.txt")
    assert(f.exists)
    assert(!f.isDirectory)
    assertEquals(f.name, "data.txt")
    assert(f.path.endsWith("secrets/data.txt"))
    assert(secret("secrets").isDirectory)
    assert(!secret("secrets/missing.txt").exists)
    assert(exists("secrets/data.txt"))
    assert(isDirectory("secrets"))

  test("classified read/write round-trip through map"):
    writeClassified("secrets/round.txt", classify("original-secret"))
    val read1 = inBlock(read("secrets/round.txt"))
    assertEquals(read1.toString, "Classified(***)")
    val transformed = read1.map(s => s"processed: $s")
    writeClassified("secrets/round2.txt", transformed)
    assertEquals(env.contents("secrets/round2.txt"), "processed: original-secret")
    val check = inBlock(read("secrets/round2.txt")).map(_.startsWith("processed:"))
    assertEquals(TestEnv.reveal(check), true)
    // writing creates parent directories inside the classified subtree
    writeClassified("secrets/new/dir/x.txt", classify("x"))
    assertEquals(env.contents("secrets/new/dir/x.txt"), "x")

  test("a classified block works on any readable file; writeClassified only on classified paths"):
    assertEquals(TestEnv.reveal(inBlock(read("public.txt"))), "public data")
    val e = intercept[SecurityException](writeClassified("public-copy.txt", classify("x")))
    assert(e.getMessage.nn.contains("declassify"), e.getMessage)
    assert(!env.existsOnDisk("public-copy.txt"))
    assertEquals(env.contents("public.txt"), "public data")

  test("a classified value cannot be laundered through a non-classified path"):
    val s = inBlock(read("secrets/data.txt"))
    intercept[SecurityException](writeClassified("leak.txt", s))
    intercept[SecurityException](writeClassified(env.root.resolve("leak2.txt").toString, s.map(_.toUpperCase)))
    assert(!env.existsOnDisk("leak.txt") && !env.existsOnDisk("leak2.txt"))

  test("writeClassified of a failed computation is failure-blind for the agent"):
    // The failure bit must not reach the agent (a pure `map` failing conditionally
    // on the secret would be a per-bit oracle). It must not leak through a thrown
    // exception NOR through the target's existence: the file is created either way
    // (empty on failure), so `exists` cannot distinguish success from failure. The
    // user sees a sanitized note; the agent gets nothing.
    env.clearOutput()
    val failed = inBlock(read("secrets/data.txt")).map(s => throw RuntimeException(s"oops $s"))
    writeClassified("secrets/failed.txt", failed) // no throw
    assert(env.existsOnDisk("secrets/failed.txt")) // created, so existence does not reveal the failure
    assertEquals(env.contents("secrets/failed.txt"), "") // but empty: no content was written
    assert(env.userOut.toString.contains("failed computation"), env.userOut.toString)
    assert(!env.userOut.toString.contains("TOP SECRET"), env.userOut.toString)
    assert(!env.agentOut.toString.contains("failed computation"), env.agentOut.toString)

  test("writeClassified masks post-unwrapping I/O failures"):
    // A directory is a predictably invalid write target on every supported
    // platform. Success and classified-computation failure must both return
    // normally and expose no bit through the agent channel.
    env.dir("secrets/write-target")
    env.clearOutput()
    writeClassified("secrets/write-target", classify("secret-value"))
    val failed = classify("secret-value").map(value => throw RuntimeException(value))
    writeClassified("secrets/write-target", failed)
    assertEquals(env.agentOut.toString, "")
    assertEquals(env.userOut.toString.linesIterator.count(_.contains("writing")), 2)

  test("new classified files are owner-only even when the computation fails"):
    assume(env.root.getFileSystem.nn.supportedFileAttributeViews().nn.contains("posix"))
    val secret = classify("private")
    writeClassified("secrets/owner-only.txt", secret)
    writeClassified("secrets/owner-only-failed.txt", secret.map(_ => throw RuntimeException()))
    for name <- List("owner-only.txt", "owner-only-failed.txt") do
      val permissions = Files.getPosixFilePermissions(env.root.resolve("secrets/" + name))
      assertEquals(permissions, PosixFilePermissions.fromString("rw-------"))

  test("writeClassified creates a new target even when the content cannot be encoded"):
    // A lone surrogate fails UTF-8 encoding before the file is opened. Were the
    // target created only on success, `exists` would reveal the secret predicate.
    env.clearOutput()
    def written(rel: String, prefix: String): Boolean =
      val content =
        inBlock(read("secrets/data.txt")).map(s => if s.startsWith(prefix) then 0xd800.toChar.toString else "ok")
      writeClassified(rel, content)
      exists(rel)
    assert(written("secrets/unencodable.txt", "TOP"))
    assert(written("secrets/encodable.txt", "NOT"))
    assertEquals(env.contents("secrets/encodable.txt"), "ok")
    assertEquals(env.agentOut.toString, "")

  test("a classified read of an unreadable path fails inside the Classified"):
    val outside = TestEnv.outsideDir("nope")
    val c = inBlock(read(s"$outside/o.txt"))
    assertEquals(c.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(c).isFailure)

  test("classified ls and walk reveal structure only as Classified"):
    val kids = TestEnv.reveal(inBlock(ls("secrets"))).map(p => Path.of(p).getFileName.toString)
    assert(kids.contains("data.txt") && kids.contains("docs"), kids.toString)
    val all = TestEnv.reveal(inBlock(walk(".")))
    assert(all.contains("secrets/docs/deep.txt"), all.toString)
    assert(all.contains("public.txt"))

  test("delete and mkdir on classified paths need only write access (content is not revealed)"):
    writeClassified("secrets/tmp.txt", classify("x"))
    delete("secrets/tmp.txt")
    assert(!env.existsOnDisk("secrets/tmp.txt"))
    mkdir("secrets/made")
    assert(Files.isDirectory(env.root.resolve("secrets/made")))

  test("classified sub-directory cannot be opened wider through requestFiles"):
    // Granting more access to `secrets/docs` (a classified subtree) still keeps it classified.
    env.decisions = List(Decision.AllowSession)
    val got = requestFiles(env.root.resolve("secrets/docs").toString, atc.lib.Access.Write, "bypass attempt") {
      intercept[SecurityException](read(env.root.resolve("secrets/docs/deep.txt").toString))
      intercept[SecurityException](ls(env.root.resolve("secrets/docs").toString))
      TestEnv.reveal(inBlock(read(env.root.resolve("secrets/docs/deep.txt").toString)))
    }
    assertEquals(got, "DEEPER SECRET")
    assert(env.requests.isEmpty, "write on the cwd is already held: no prompt expected")

  // ── Output sinks ────────────────────────────────────────────────

  test("println: the agent sees a mask, the user sees the content"):
    env.clearOutput()
    println(classify("real"))
    println("same")
    print(classify("p"))
    println()
    printf("score=%d name=%s%n", 42, classify("alice"))
    assertEquals(env.agentOut.toString, s"Classified(***)\nsame\nClassified(***)\nscore=42 name=Classified(***)$nl")
    assertEquals(env.userOut.toString, s"<real\n>same\n<p>\n<score=42 name=alice$nl>")

  test("println of a failed classified value shows the error to the user only"):
    env.clearOutput()
    println(classify("v").map(s => throw RuntimeException(s"boom-$s")))
    assertEquals(env.agentOut.toString, "Classified(***)\n")
    assert(env.userOut.toString.contains("<classified error: boom-v>"), env.userOut.toString)

  test("classified rendering failures cannot escape through println, print, or printf"):
    env.clearOutput()
    val value = classify("RENDER-SECRET").map(secret =>
      new Object:
        override def toString: String = throw RuntimeException(secret)
    )
    println(value)
    print(value)
    printf("%s%n", value)
    assertEquals(
      env.agentOut.toString,
      s"Classified(***)\nClassified(***)Classified(***)$nl",
    )
    assert(!env.agentOut.toString.contains("RENDER-SECRET"), env.agentOut.toString)
    assert(env.userOut.toString.contains("RENDER-SECRET"), env.userOut.toString)

  test("a malicious Throwable.getMessage stays behind the classified output boundary"):
    env.clearOutput()
    val failed = classify("MESSAGE-SECRET").map(secret =>
      throw new RuntimeException("outer"):
        override def getMessage: String = throw RuntimeException(secret)
    )
    println(failed)
    printf("%s%n", failed)
    assertEquals(env.agentOut.toString, s"Classified(***)\nClassified(***)$nl")
    assert(!env.agentOut.toString.contains("MESSAGE-SECRET"), env.agentOut.toString)
    assert(env.userOut.toString.contains("error details could not be rendered"), env.userOut.toString)

  test("a fatal error or control throwable from a classified rendering stays behind the output boundary"):
    env.clearOutput()
    val overflowing = classify("x").map(_ =>
      new Object:
        override def toString: String = throw StackOverflowError()
    )
    val controlling = classify("y").map(_ =>
      throw new RuntimeException("outer"):
        override def getMessage: String = throw scala.runtime.NonLocalReturnControl(Object(), "y")
    )
    println(overflowing)
    println(controlling)
    assertEquals(env.agentOut.toString, "Classified(***)\nClassified(***)\n")
    assert(env.userOut.toString.contains("rendering failed: java.lang.StackOverflowError"), env.userOut.toString)
    assert(env.userOut.toString.contains("error details could not be rendered"), env.userOut.toString)

  test("printf with no classified arguments is identical for both"):
    env.clearOutput()
    printf("%s-%d%n", "a", 1)
    assertEquals(env.agentOut.toString, s"a-1$nl")
    assertEquals(env.userOut.toString, s"a-1$nl")

  // ── LLM sink ────────────────────────────────────────────────────

  test("classifiedChat in a classified block goes to the classified model and stays classified"):
    val answer = inBlock(classifiedChat(read("secrets/data.txt").toLowerCase))
    assertEquals(answer.toString, "Classified(***)")
    assertEquals(env.classifiedChats.toList, List("top secret data"))
    assertEquals(TestEnv.reveal(answer), "safe:top secret data")
    assert(env.chats.isEmpty)

  test("a classified block with a failed value does not call the model"):
    val before = env.classifiedChats.size
    val failed = classify("s").map(_ => throw RuntimeException("x"))
    val r = env.host.classified(using fs, summon[Exec])((token: Sealed, _: FileSystem, _: Exec) ?=>
      classifiedChat(env.host.reveal(failed)(using token))
    )
    assert(ClassifiedImpl.unwrap(r).isFailure)
    assertEquals(env.classifiedChats.size, before)

  test("chat(String) goes to the normal model"):
    assertEquals(chat("hello"), "normal:hello")
    assertEquals(env.chats.toList, List("hello"))

  test("classifiedChat(String) returns the trusted classified model's plain response"):
    assertEquals(classifiedChat("hello"), "safe:hello")
    assert(env.classifiedChats.contains("hello"), env.classifiedChats.toString)

  test("a classified block masks a trusted-model failure"):
    val throwing = new HostLlm:
      def chat(message: String): String = message
      def classifiedChat(message: String): String = throw RuntimeException(s"provider failed on $message")
    val host = Host(env.policy, env.root, env.output, throwing, env.ui)
    val direct = intercept[RuntimeException](host.classifiedChat("PLAIN"))
    assert(direct.getMessage.nn.contains("PLAIN")) // the String overload is an ordinary pure primitive
    val wrapped = host.classified(using host.fileSystem, host.processes)((token: Sealed, _: FileSystem, _: Exec) ?=>
      host.classifiedChat(host.reveal(host.classify("WRAPPED-SECRET"))(using token))
    )
    assertEquals(wrapped.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(wrapped).isFailure)
    assert(!env.agentOut.toString.contains("WRAPPED-SECRET"), env.agentOut.toString)

  test("parallel tasks launched inside Classified.map inherit classified execution status"):
    val flags = classify("secret").map(_ => parallel(List(() => ClassifiedImpl.running, () => ClassifiedImpl.running)))
    assertEquals(TestEnv.reveal(flags), List(true, true))
    assert(!ClassifiedImpl.running)

  test("classified blocks preserve withEnv and requestExec grants, and refuse reveal/cat/viewImage misuse"):
    val env2 = TestEnv(
      mkRules = TestEnv.withSecrets,
      commands = List(ProcessFixture.pattern("value")),
      environmentRules = List(EnvironmentRule("ATC_SECRET_FLAG", List("yes"))),
      prefix = "atc-classified-block-env",
    )
    env2.file("public.txt", "public")
    Files.write(env2.root.resolve("sample.png"), atc.TestImages.pngBytes())
    env2.decisions = List(Decision.AllowOnce)
    import env2.given
    // `withEnv` and `requestExec` grants carry into a nested `classified { ... }` block.
    val observedEnv = env2.host.withEnv(Map("ATC_SECRET_FLAG" -> "yes")) {
      env2.host.classified(using summon[FileSystem], summon[Exec])((_: Sealed, _: FileSystem, e: Exec) ?=>
        e.asInstanceOf[ExecImpl].env
      )
    }
    assertEquals(TestEnv.reveal(observedEnv), Map("ATC_SECRET_FLAG" -> "yes"))
    val inheritedCmd = env2.host.requestExec(List("git status"), "read status") {
      env2.host.classified(using summon[FileSystem], summon[Exec])((_: Sealed, _: FileSystem, e: Exec) ?=>
        env2.policy.commandAllowed(e.asInstanceOf[ExecImpl].scope, "git status")
      )
    }
    assertEquals(TestEnv.reveal(inheritedCmd), true)
    // `cat` and `viewImage` refuse sealed capabilities and active classified execution.
    val catRefused =
      env2.host.classified(using summon[FileSystem], summon[Exec])((_: Sealed, f: FileSystem, _: Exec) ?=>
        env2.host.cat("public.txt")(using f, summon[atc.lib.UserIO])
      )
    assert(ClassifiedImpl.unwrap(catRefused).failed.toOption.exists(_.isInstanceOf[SecurityException]))
    val imgRefused =
      env2.host.classified(using summon[FileSystem], summon[Exec])((_: Sealed, f: FileSystem, _: Exec) ?=>
        env2.host.viewImage("sample.png")(using f, summon[atc.lib.UserIO])
      )
    assert(ClassifiedImpl.unwrap(imgRefused).failed.toOption.exists(_.isInstanceOf[SecurityException]))
    // `reveal` outside an active block or with a closed scope throws SecurityException.
    var leakedToken: Option[Sealed] = None
    env2.host.classified(using summon[FileSystem], summon[Exec])((tok: Sealed, _: FileSystem, _: Exec) ?=>
      leakedToken = Some(tok)
    )
    intercept[SecurityException](env2.host.reveal(env2.host.classify("x"))(using leakedToken.get))
    // Unsealed commands inside Classified.map are refused at the host level.
    val unsealedExec = env2.host.classify("x").map(_ =>
      env2.host.exec(ProcessFixture.command("value", "ATC_SECRET_FLAG"))(using summon[Exec], summon[FileSystem])
    )
    assert(ClassifiedImpl.unwrap(unsealedExec).failed.toOption.exists(_.isInstanceOf[SecurityException]))
