package atc.sandbox

import atc.{Cli, ProcessFixture, ReplAssertions, ScalaSource, TestEnv}
import atc.perms.*

/** The three sandbox modes. A mode decides which capabilities the REPL preamble
  * hands the agent, so most of what a mode forbids is a *compile* error; the
  * policy then refuses the same things at run time as defence in depth.
  *
  * | mode      | read | write | exec      | network | talk to the user |
  * |-----------|------|-------|-----------|---------|------------------|
  * | read-only | yes  | no    | read-only | no      | yes              |
  * | local     | yes  | yes   | yes       | no      | yes              |
  * | full      | yes  | yes   | yes       | yes     | yes              |
  *
  * The capability *typing* rules behind this (read-only views, `update`
  * methods, escapes, the `Classified.map` contract) live in
  * [[CapabilitySuite]]; here we only check what each mode provides. Each mode
  * gets one host and one session, reused across tests. */
class ModeSuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  private val echoCommand = ProcessFixture.command("echo")
  private val echoPattern = ProcessFixture.pattern("echo")

  /** One host + one session for a mode, created on first use. */
  private final class ModeEnv(val mode: Mode):
    val env: TestEnv =
      TestEnv(commands = List(echoPattern), hosts = List("example.com"), prefix = s"atc-mode-${mode.label}")
    env.file("a.txt", "hello")
    env.defaultDecision = Decision.AllowOnce
    @volatile private var opened: Option[ReplSession] = None
    lazy val session: ReplSession =
      val s = env.newSession(mode = mode)
      opened = Some(s)
      s
    def run(code: String): ExecutionResult =
      env.policy.mode = mode
      session.run(code)
    def close(): Unit = opened.foreach(_.close())

  private val readOnly = ModeEnv(Mode.ReadOnly)
  private val isolated = ModeEnv(Mode.Isolate)
  private val local = ModeEnv(Mode.Local)
  private val full = ModeEnv(Mode.Full)
  private def of(m: Mode): ModeEnv = m match
    case Mode.ReadOnly => readOnly
    case Mode.Isolate => isolated
    case Mode.Local => local
    case Mode.Full => full
  private val allModes = List(Mode.ReadOnly, Mode.Local, Mode.Full)

  override def afterAll(): Unit = Mode.values.foreach(of(_).close())

  /** Assert `code` compiles+runs in exactly the modes in `allowed`. */
  private def onlyIn(allowed: Set[Mode], code: String)(using munit.Location): Unit =
    for m <- allModes do
      val r = of(m).run(code)
      if allowed(m) then assert(r.success, s"[${m.label}] expected success for `$code`:\n${r.output}\n${r.error}")
      else assert(!r.success, s"[${m.label}] expected rejection for `$code`, got:\n${r.output}")

  // ── Capability hierarchy ──────────────────────────────────────

  test("full and local system capabilities retain the full io root in their capture types"):
    val rooted =
      """val root: IOCap^ = io
        |val files: FileSystem^{io} = fs
        |val memory: Memory^{io} = mem
        |val commands: Exec^{io} = ex
        |read("a.txt")(using files).length + memory.hashCode + commands.hashCode + root.hashCode""".stripMargin
    assertOk(full.run(rooted))
    assertOk(local.run(rooted))
    assertOk(full.run("""val network: Network^{io} = net; network.hashCode"""))

  test("read-only system capabilities retain the read-only io root in their capture types"):
    assertOk(readOnly.run(
      """val root: IOCap^{io.rd} = io
        |val files: FileSystem^{io.rd} = fs
        |val memory: Memory^{io.rd} = mem
        |read("a.txt")(using files).length + memory.hashCode + root.hashCode""".stripMargin
    ))
    assertFails(readOnly.run("""val root: IOCap^ = io; root.hashCode"""), "read-only")

  test("the preamble declares one consistent io-rooted system capability hierarchy"):
    val fullChunks = ReplSession.preambleChunks(Mode.Full)
    val localChunks = ReplSession.preambleChunks(Mode.Local)
    val readOnlyChunks = ReplSession.preambleChunks(Mode.ReadOnly)

    for chunks <- List(fullChunks, localChunks) do
      assert(chunks.contains("@assumeSafe implicit val io: IOCap^ = atc.lib.Runtime.rootIO"))
      assert(chunks.contains("@assumeSafe implicit val fs: FileSystem^{io} = atc.lib.Runtime.fileSystem"))
      assert(chunks.contains("@assumeSafe implicit val mem: Memory^{io} = atc.lib.Runtime.memory"))
      assert(chunks.contains("@assumeSafe implicit val ex: Exec^{io} = atc.lib.Runtime.processes"))
    assert(fullChunks.contains("@assumeSafe implicit val net: Network^{io} = atc.lib.Runtime.network"))
    assert(!localChunks.exists(_.contains("val net:")))

    assert(readOnlyChunks.contains("@assumeSafe implicit val io: IOCap = atc.lib.Runtime.rootIO"))
    assert(readOnlyChunks.contains(
      "@assumeSafe implicit val fs: FileSystem^{io.rd} = atc.lib.Runtime.readOnlyFileSystem"
    ))
    assert(readOnlyChunks.contains(
      "@assumeSafe implicit val mem: Memory^{io.rd} = atc.lib.Runtime.readOnlyMemory"
    ))
    assert(readOnlyChunks.contains("@assumeSafe implicit val ex: Exec^ = atc.lib.Runtime.readOnlyProcesses"))
    assert(!readOnlyChunks.exists(_.contains("val net:")))

  // ── Reading and reporting work everywhere ───────────────────────

  test("isolate permits writes in the copy but keeps memory read-only and omits network"):
    isolated.env.policy.copyRoot = Some(isolated.env.root)
    assertOk(isolated.run("""write("test.txt", "in copy"); read("test.txt")"""))
    assertFails(isolated.run("""remember("project/note", "secret")"""))
    assertFails(isolated.run("""httpGet("https://example.com")"""))

  test("reading files works in every mode"):
    onlyIn(allModes.toSet, """read("a.txt")""")
    onlyIn(allModes.toSet, """cat("a.txt")""")
    onlyIn(allModes.toSet, """cat("a.txt", 1, 1)""")
    onlyIn(allModes.toSet, """Json.parse("{\"a\": [1, 2.5, \"x\"]}")("a")(1).num""")
    onlyIn(allModes.toSet, """Json.obj("k" -> Json.Str("v"), "n" -> Json.Num(1)).render.length""")
    onlyIn(allModes.toSet, """Json.parse("[1]")(5).isNull""")
    onlyIn(allModes.toSet, """ls(".").size + walk(".").size + grepRecursive(".", "hello").size""")
    onlyIn(allModes.toSet, """listMemories().size + searchMemory("x").size""")
    onlyIn(
      allModes.toSet,
      """recall("project/absent").isEmpty && recallClassified("project/absent").toString.nonEmpty"""
    )
    onlyIn(allModes.toSet, """memoryEntry("project/absent").exists == false""")

  test("talking to the user works in every mode"):
    // `user: UserIO^` is handed out by every mode, so the agent can always report.
    onlyIn(allModes.toSet, """println("reporting"); print(""); printf("%d", 1); 1""")
    onlyIn(allModes.toSet, """setTodos(List(Todo("t"))); markTodo("t", TodoStatus.Done); todos.size""")
    onlyIn(allModes.toSet, """setTitle("t"); 1""")
    onlyIn(allModes.toSet, """ask("q?", List("a", "b")).isDefined""")
    onlyIn(allModes.toSet, """chat("hello").length""")

  test("classified reads and the classified model work in every mode"):
    onlyIn(allModes.toSet, """classify("x").map(_.length)""")
    onlyIn(allModes.toSet, """classified { classifiedChat(read("a.txt")) }.toString.length""")
    onlyIn(allModes.toSet, """classify("x").map(classifiedChat).toString.length""")

  // ── Writing: local and full only ────────────────────────────────

  test("writing compiles only where the mode grants a full file system"):
    val rw = Set(Mode.Local, Mode.Full)
    onlyIn(rw, """write("w.txt", "x")""")
    onlyIn(rw, """append("a.txt", "!")""")
    onlyIn(rw, """sed("a.txt", "^(h)ello", "$1i")""")
    // the quoting pair the prompt recommends for literal text (safe mode refuses Regex.quote)
    onlyIn(rw, """sed("a.txt", quote("i!"), quoteReplacement("$!"))""")
    onlyIn(rw, """mkdir("sub")""")
    onlyIn(rw, """remember("project/mode-note", "ok")""")
    onlyIn(rw, """rememberClassified("project/secrets/mode-secret", classify("shh"))""")
    onlyIn(rw, """memoryEntry("project/mode-note").write("ok2")""")
    onlyIn(rw, """forget("project/mode-note")""")

  test("read-only mode: the ambient fs is read-only, so it cannot write"):
    assertFails(readOnly.run("""write("a.txt", "y")(using fs)"""))
    assertEquals(readOnly.env.contents("a.txt"), "hello")

  test("read-only mode: a rejected write really does not touch the file"):
    assertFails(readOnly.run("""write("a.txt", "clobbered")"""))
    assertEquals(readOnly.env.contents("a.txt"), "hello")

  // ── Commands: local and full only ───────────────────────────────

  test("running commands compiles only in local and full mode"):
    val canExec = Set(Mode.Local, Mode.Full)
    val echo = ScalaSource.stringLiteral(echoCommand)
    val echoLine = ScalaSource.stringLiteral(ProcessFixture.command("echo", "hi", "there"))
    val spawned = ScalaSource.stringLiteral(ProcessFixture.command("echo", "spawned"))
    val pattern = ScalaSource.stringLiteral(echoPattern)
    onlyIn(canExec, s"""exec($echo, List("hi")).exitCode""")
    onlyIn(canExec, s"""execOutput($echo).length""")
    onlyIn(canExec, s"""exec($echoLine).stdout""") // split like a shell line
    onlyIn(canExec, s"""val p: Process^{ex} = spawn($spawned); p.readUntil("spawned", 5000).length""")
    onlyIn(allModes.toSet, """runningProcesses.size""")
    onlyIn(canExec, s"""exec($echo, Seq("a"), ExecOptions(stdin = "")).exitCode""")
    onlyIn(canExec, s"""requestExec(List($pattern)) { exec($echo, Vector("x")).exitCode }""") // Iterable / Seq
    onlyIn(canExec, s"""requestExec(Set($pattern)) { exec($echo, List("x")).exitCode }""")

  test("read-only mode: its Exec runs nothing that writes, and the full derivation is out of reach"):
    assertOk(readOnly.run("""val x: Exec^ = ex; 1"""))
    assertFails(readOnly.run(s"""exec(${ujson.write(echoCommand)}).exitCode"""))
    assertFails(readOnly.run("""val x: Exec^ = atc.lib.Runtime.processes; 1"""))
    // ex is Exec^ (not Exec^{io.rd}), so a pure Classified.map cannot capture it to leak secrets via args.
    assertFails(readOnly.run(s"""classify("s").map(s => execReadOnly(${ujson.write(echoCommand)}, List(s)))"""))
    assertFails(readOnly.run("""classify("s").map(_ => runningProcesses)"""))

  test("execReadOnly compiles in every mode and needs the OS sandbox at run time"):
    val echo = ujson.write(echoCommand)
    onlyIn(allModes.toSet, s"""def r(): ProcessResult = execReadOnly($echo, List("hi")); 1""")
    // The suite's hosts run commands unconfined, where a read-only command cannot be kept read-only.
    for m <- allModes do assertFails(of(m).run(s"""execReadOnly($echo).exitCode"""), "OS sandbox")

  test("withNetwork compiles only in full mode"):
    val echo = ujson.write(echoCommand)
    onlyIn(Set(Mode.Full), s"""def f(): Int = withNetwork { exec($echo, List("x")).exitCode }; 1""")
    onlyIn(Set(Mode.Full), s"""withNetwork { exec($echo, List("x")).exitCode }""")

  // ── Network: full only ──────────────────────────────────────────

  test("network compiles only in full mode"):
    // Defined but never called, so the suite makes no real request: what is
    // under test is whether the `Network` capability exists in the mode.
    val canNet = Set(Mode.Full)
    onlyIn(canNet, """def get(): String = httpGet("http://example.com"); 1""")
    onlyIn(canNet, """def post(): String = httpPost("http://example.com", "b"); 1""")
    onlyIn(canNet, """def req(): HttpResponse = httpRequest("GET", "http://example.com"); 1""")
    onlyIn(canNet, """val n: Network^{io} = net; 1""")
    onlyIn(canNet, """requestNetwork(Set("example.com")) { 1 }""")

  test("local mode: there is no Network capability, and the derivation is out of reach"):
    assertFails(local.run("""val n: Network^{io} = net; 1"""))
    assertFails(local.run("""def get(): String = httpGet("http://example.com"); 1"""))
    assertFails(local.run("""atc.lib.Runtime.fileSystem(using io)"""), "atc-runtime")
    assertFails(local.run("""atc.lib.Runtime.processes(using io)"""), "atc-runtime")
    assertFails(local.run("""atc.lib.Runtime.network(using io)"""), "atc-runtime")

  // ── requestFiles adapts to the mode ─────────────────────────────

  test("requestFiles grants a file system exactly as capable as the mode's"):
    // The block's `fs` inherits the caller's capture set: writable in local/full,
    // read-only in read-only mode. So the same call site works in every mode
    // for reading, and only where writing is allowed for writing.
    onlyIn(allModes.toSet, """requestFiles("/tmp") { 1 }""")
    onlyIn(Set(Mode.Local, Mode.Full), """requestFiles("/tmp", Access.Write) { write("/tmp/atc-mode.txt", "x"); 1 }""")
    onlyIn(allModes.toSet, """requestMemory("global") { 1 }""")
    onlyIn(
      Set(Mode.Local, Mode.Full),
      """requestMemory("global/mode", Access.Write) { remember("global/mode/k", "v"); 1 }"""
    )

  test("read-only mode: requestFiles can still ask for more read access"):
    val outside = TestEnv.outsideDir("outside-secret")
    readOnly.env.decisions = List(Decision.AllowOnce)
    val r = assertOk(readOnly.run(
      s"requestFiles(${readOnly.env.scalaString(outside)}) { read(${readOnly.env.scalaString(outside.resolve("o.txt"))}) }"
    ))
    assert(r.output.contains("outside-secret"), r.output)

  // ── The policy enforces the mode at run time too ────────────────

  test("policy downgrades effective file access to read outside of write modes"):
    val e = TestEnv(prefix = "atc-mode-policy")
    val p = e.host.canonical("a.txt")
    e.policy.mode = Mode.ReadOnly
    assertEquals(e.policy.effective(ScopeId.Base, p).access, Access.Read)
    assertEquals(e.policy.effectiveMemory(ScopeId.Base, "project/a").access, Access.Read)
    for m <- List(Mode.Local, Mode.Full) do
      e.policy.mode = m
      assertEquals(e.policy.effective(ScopeId.Base, p).access, Access.Write, s"in ${m.label}")
      assertEquals(e.policy.effectiveMemory(ScopeId.Base, "project/a").access, Access.Write, s"in ${m.label}")

  test("policy refuses writes, commands and hosts that the mode forbids"):
    val e = TestEnv(commands = List("echo"), hosts = List("example.com"), prefix = "atc-mode-policy2")
    val p = e.host.canonical("a.txt")
    e.policy.mode = Mode.ReadOnly
    intercept[SecurityException](e.host.writeFile(ScopeId.Base, p, "x", append = false))
    assert(!e.policy.commandAllowed(ScopeId.Base, "echo hi"), "a command grant cannot enable writable commands")
    assert(!e.policy.hostAllowed(ScopeId.Base, "example.com"))
    intercept[SecurityException](e.policy.requestFile(ScopeId.Base, p, Access.Write, "why"))
    intercept[SecurityException](e.policy.requestMemory(ScopeId.Base, "project", Access.Write, "why"))
    intercept[SecurityException](e.policy.requestExec(ScopeId.Base, List("ls"), "why"))
    intercept[SecurityException](e.policy.requestNet(ScopeId.Base, List("x.com"), "why"))
    locally:
      import e.given
      val refused = intercept[SecurityException](e.host.exec("echo", List("hi")))
      assert(refused.getMessage.contains("execReadOnly"), refused.getMessage)
    e.policy.mode = Mode.Local
    assert(e.policy.commandAllowed(ScopeId.Base, "echo hi"), "local mode allows commands")
    assert(!e.policy.hostAllowed(ScopeId.Base, "example.com"), "local mode still has no network")
    e.policy.mode = Mode.Full
    assert(e.policy.hostAllowed(ScopeId.Base, "example.com"), "full mode allows the configured host")

  test("the policy summary names the mode"):
    val e = TestEnv(prefix = "atc-mode-summary")
    for m <- allModes do
      e.policy.mode = m
      assert(e.policy.summary.contains(m.label), s"summary should mention ${m.label}")

  // ── A pure Classified.map may still read ────────────────────────

  test("every mode may read through the ambient fs inside a pure map, and none may write"):
    // `Classified.map` admits read-only captures (`->{any.rd}`). A read through the
    // ambient `fs` is charged as `fs.rd` in every mode; a write needs the full `fs`.
    onlyIn(allModes.toSet, """classify("x").map(s => read("a.txt").length + s.length)""")
    onlyIn(allModes.toSet, """classify("x").map(s => ls(".").size)""")
    onlyIn(Set.empty, """classify("s").map(s => { write("leak.txt", s); s })""")
    assertFails(readOnly.run("""classify("s").map(s => { println(s); s })"""))

  // ── Monitors ────────────────────────────────────────────────────

  test("a monitor has the capabilities of its mode"):
    val later = "Schedule(everyMs = 60000, delayMs = 60000)"
    try
      onlyIn(allModes.toSet, s"""addMonitor("reads", $later) { () => send => send(read("a.txt")) }""")
      onlyIn(
        allModes.toSet,
        s"""addMonitor("mem-reads", $later) { () => send => recall("project/a").foreach(r => send(r.content)) }"""
      )
      onlyIn(Set(Mode.Local, Mode.Full), s"""addMonitor("writes", $later) { () => send => write("b.txt", "x") }""")
      onlyIn(
        Set(Mode.Local, Mode.Full),
        s"""addMonitor("mem-writes", $later) { () => send => remember("project/m", "x") }"""
      )
      onlyIn(Set(Mode.Local, Mode.Full), s"""addMonitor("runs", $later) { () => send => send(execOutput("echo")) }""")
      onlyIn(Set(Mode.Full), s"""addMonitor("fetches", $later) { () => send => send(httpGet("http://example.com")) }""")
    finally allModes.foreach(of(_).env.host.stopMonitors())

  // ── Mode plumbing: config and command line ──────────────────────

  test("the mode can be set in the config and is validated"):
    assertEquals(atc.config.Config().mode, None)
    val cfg = upickle.default.read[atc.config.Config]("""{ "mode": "readonly" }""")
    assertEquals(cfg.mode, Some("readonly"))
    assertEquals(cfg.mode.map(Mode.parse), Some(Mode.ReadOnly))
    atc.config.ConfigValidation.validate(cfg) // accepted
    val bad = upickle.default.read[atc.config.Config]("""{ "mode": "sideways" }""")
    val e = intercept[IllegalArgumentException](atc.config.ConfigValidation.validate(bad))
    assert(e.getMessage.nn.contains("sideways"), e.getMessage)

  test("--mode selects the sandbox mode on the command line"):
    assertEquals(Cli.parse(Nil).mode, None)
    assertEquals(Cli.parse(List("--mode", "readonly")).mode, Some(Mode.ReadOnly))
    assertEquals(Cli.parse(List("--mode", "local")).mode, Some(Mode.Local))
    assertEquals(Cli.parse(List("--mode", "full")).mode, Some(Mode.Full))
    intercept[IllegalArgumentException](Cli.parse(List("--mode", "sideways")))

  test("every mode has a human-readable description naming it"):
    for m <- allModes do
      val d = m.describe
      assert(d.contains(m.label), s"description of ${m.label} should name it: $d")

  // ── The Mode value itself ───────────────────────────────────────

  test("Mode.parse accepts the documented spellings and rejects others"):
    for s <- List("readonly", "read-only", "ro", "read", "READONLY", " ReadOnly ") do
      assertEquals(Mode.parse(s), Mode.ReadOnly, s)
    for s <- List("local", "rw", "LOCAL") do assertEquals(Mode.parse(s), Mode.Local, s)
    for s <- List("full", "all", "Full") do assertEquals(Mode.parse(s), Mode.Full, s)
    intercept[IllegalArgumentException](Mode.parse("nonsense"))

  test("cycling visits every mode and the flags match the table"):
    assertEquals(Mode.ReadOnly.next, Mode.Local)
    assertEquals(Mode.Local.next, Mode.Full)
    assertEquals(Mode.Full.next, Mode.ReadOnly)
    assertEquals(allModes.map(_.allowsWrite), List(false, true, true))
    assertEquals(allModes.map(_.allowsNetwork), List(false, false, true))
