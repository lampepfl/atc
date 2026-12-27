package atc.perms

import atc.{ProcessFixture, ReplAssertions, ScalaSource, TestEnv, TestHelpers}
import atc.host.*
import atc.lib.{Classified, Exec, ExecOptions, FileSystem}
import atc.llm.LocalServer
import atc.platform.{Platform, PlatformPath}
import atc.sandbox.ReplSession

import com.sun.net.httpserver.{HttpExchange, HttpHandler}
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger
import scala.util.Using

/** Exec and network permission enforcement, at the host level and end-to-end
  * through a sandbox REPL. */
class PermissionSuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  // A local HTTP server so network tests never touch the real internet.
  private var serverHandle: LocalServer.Handle | Null = null
  var port: Int = 0
  var host: String = ""
  val echoRequests = AtomicInteger(0)
  private val valuePattern = ProcessFixture.pattern("value")
  @volatile private var sharedReplSession: Option[ReplSession] = None

  override def beforeAll(): Unit =
    def handler(status: Int, body: HttpExchange => String) = new HttpHandler:
      def handle(ex: HttpExchange): Unit =
        val b = body(ex).getBytes("UTF-8")
        ex.sendResponseHeaders(status, b.length.toLong)
        val os = ex.getResponseBody.nn
        os.write(b); os.close()
    def sizedHandler(size: Int) = new HttpHandler:
      def handle(ex: HttpExchange): Unit =
        ex.sendResponseHeaders(200, size.toLong)
        val out = ex.getResponseBody.nn
        try
          val chunk = Array.fill[Byte](8192)('x'.toByte)
          var remaining = size
          while remaining > 0 do
            val count = math.min(remaining, chunk.length)
            out.write(chunk, 0, count)
            remaining -= count
        finally out.close()
    val handle = LocalServer.start: server =>
      server.createContext("/ok", handler(200, _ => "hello"))
      server.createContext(
        "/echo",
        handler(
          200,
          ex => {
            echoRequests.incrementAndGet()
            String(ex.getRequestBody.nn.readAllBytes(), "UTF-8")
          }
        )
      )
      server.createContext(
        "/header",
        handler(200, ex => Option(ex.getRequestHeaders.nn.getFirst("X-Token")).getOrElse("(none)"))
      )
      server.createContext("/method", handler(200, ex => ex.getRequestMethod.nn))
      server.createContext(
        "/content-type",
        handler(200, ex => ex.getRequestHeaders.nn.get("Content-Type").nn.toString) // e.g. "[text/plain]"
      )
      server.createContext("/not-found", handler(404, _ => """{"error":"not found"}"""))
      server.createContext("/boom", handler(500, _ => "internal error: broke"))
      server.createContext("/max-body", sizedHandler(Host.HttpMaxResponseBytes))
      server.createContext("/too-large", sizedHandler(Host.HttpMaxResponseBytes + 1))
      server.createContext(
        "/redirect",
        new HttpHandler:
          def handle(ex: HttpExchange): Unit =
            ex.getResponseHeaders.nn.add("Location", "/ok")
            ex.sendResponseHeaders(302, -1)
            ex.close()
      )
    serverHandle = handle
    port = handle.port
    host = handle.host

  override def afterAll(): Unit =
    sharedReplSession.foreach(_.close())
    val h = serverHandle
    if h != null then h.close()

  private def url(path: String): String = s"http://$host:$port$path"

  private def fixture(mode: String, args: String*): String = ProcessFixture.command(mode, args*)
  private def permits(modes: String*): List[String] = modes.map(ProcessFixture.pattern).toList

  // ── Exec, at the host level ─────────────────────────────────────

  test("exec runs an allowed command and captures stdout/exit code"):
    val env = TestEnv(commands = permits("echo"))
    import env.given
    val r = env.host.exec(fixture("echo"), List("hello", "world"))
    assertEquals(r.exitCode, 0)
    assertEquals(r.stdout.trim, "hello world")
    assertEquals(r.stderr, "")
    assertEquals(env.host.execOutput(fixture("echo"), List("out")).trim, "out")
    assertEquals(env.commandsWrapped, 2) // both ran inside the clock-pausing hook

  test("exec rejects a disallowed command with a request hint"):
    val env = TestEnv(commands = List("echo"))
    import env.given
    val e = intercept[SecurityException](env.host.exec("rm", List("-rf", "/")))
    assert(e.getMessage.nn.contains("no permitted pattern"), e.getMessage)
    assert(e.getMessage.nn.contains("requestExec"), e.getMessage)

  test("exec captures a non-zero exit code and stderr instead of throwing"):
    val env = TestEnv(commands = permits("fail"))
    import env.given
    val r = env.host.exec(fixture("fail"), List("7", "no-such-file-xyz"))
    assertEquals(r.exitCode, 7)
    assertEquals(r.stderr, "no-such-file-xyz\n")

  test("exec respects an explicit working directory"):
    val env = TestEnv(commands = permits("pwd"))
    env.dir("sub")
    import env.given
    val r = env.host.exec(fixture("pwd"), Nil, env.root.resolve("sub").toString)
    assertEquals(Path.of(r.stdout.trim), env.root.resolve("sub"))

  test("exec rejects a working directory the agent cannot read"):
    val env = TestEnv(commands = permits("pwd"))
    val outside = TestEnv.outsideDir()
    import env.given
    val e = intercept[SecurityException](env.host.exec(fixture("pwd"), Nil, outside.toString))
    assert(e.getMessage.nn.contains("Access denied"), e.getMessage)

  test("exec rejects a working directory inside a classified area"):
    val env = TestEnv(
      mkRules = root =>
        List(
          FileRule(PathPattern(".", root), Some(Access.Write), None),
          FileRule(PathPattern("secrets", root), None, Some(true)),
        ),
      commands = permits("pwd"),
    )
    env.dir("secrets")
    import env.given
    val secrets = env.root.resolve("secrets").toString
    val e = intercept[SecurityException](env.host.exec(fixture("pwd"), Nil, secrets))
    assert(e.getMessage.nn.contains("classified"), e.getMessage)
    assert(e.getMessage.nn.contains(PlatformPath.portable(Path.of(secrets))), e.getMessage) // the path, not "$dir"

  test("exec's working-directory check honours a requestFiles grant (allow once)"):
    val env = TestEnv(commands = permits("pwd"))
    val outside = TestEnv.outsideDir()
    import env.given
    env.decisions = List(Decision.AllowOnce)
    val out = env.host.requestFiles(outside.toString, atc.lib.Access.Read, "run there") {
      env.host.exec(fixture("pwd"), Nil, outside.toString).stdout.trim
    }
    assertEquals(Path.of(out), outside)
    assertEquals(env.requests.size, 1)
    // the grant was for the block only
    intercept[SecurityException](env.host.exec(fixture("pwd"), Nil, outside.toString))

  test("exec's default working directory is allowed even when cwd is reached through a symlink"):
    val env = TestEnv(commands = permits("pwd"))
    val link = TestEnv.tempDir("atc-link").resolve("proj").nn
    assume(TestEnv.trySymbolicLink(link, env.root), "symbolic links are unavailable for this account")
    // A host whose cwd is the symlink (as `atc -C /tmp/proj` would be on macOS, where /tmp -> /private/tmp).
    val host = Host(env.policy, link, env.output, env.llm, env.ui)
    import env.io
    given Exec = host.processes
    given FileSystem = host.fileSystem
    val r = host.exec(fixture("pwd"))
    assertEquals(r.exitCode, 0, r.stderr)
    assertEquals(Path.of(host.execOutput(fixture("pwd")).trim), env.root)

  test("exec enforces a timeout"):
    val env = TestEnv(commands = permits("sleep"))
    import env.given
    val e = intercept[RuntimeException](
      env.host.exec(fixture("sleep"), List("30000"), ExecOptions(timeoutMs = 150L))
    )
    assert(e.getMessage.nn.contains("timed out"), e.getMessage)

  test("command matching is arg-aware: a glob pattern still filters arguments"):
    val env = TestEnv(commands = List("git status", "git diff*", "npm *"))
    // command-word matching happens per full command line
    assert(env.policy.commandAllowed(ScopeId.Base, "git status"))
    assert(env.policy.commandAllowed(ScopeId.Base, "git status --short"))
    assert(env.policy.commandAllowed(ScopeId.Base, "git difftool")) // "git diff*"
    assert(env.policy.commandAllowed(ScopeId.Base, "npm install"))
    assert(!env.policy.commandAllowed(ScopeId.Base, "git push"))
    assert(!env.policy.commandAllowed(ScopeId.Base, "npm")) // "npm *" requires an arg

  test("permission matching preserves argv boundaries"):
    val env = TestEnv(commands = List("./allowed safe"))
    import env.given
    // This is one executable whose filename contains a space, not `./allowed`
    // with argument `safe`; its canonical permission line retains the quotes.
    val error = intercept[SecurityException](env.host.exec("'./allowed safe'"))
    assert(error.getMessage.nn.contains("no permitted pattern"), error.getMessage)

  test("exec rejects non-positive timeouts before starting a process"):
    val env = TestEnv(commands = permits("echo"))
    import env.given
    for timeout <- List(0L, -1L, Long.MinValue) do
      val error = intercept[IllegalArgumentException](
        env.host.exec(fixture("echo"), List("must-not-run"), ExecOptions(timeoutMs = timeout))
      )
      assert(error.getMessage.nn.contains("positive"), error.getMessage)

  // ── requestExec scopes ──────────────────────────────────────────

  test("requestExec opens a scope, prompts once, and closes it"):
    val env = TestEnv(commands = Nil)
    import env.given
    env.decisions = List(Decision.AllowOnce)
    val pattern = ProcessFixture.pattern("pwd")
    val out = env.host.requestExec(Set(pattern), "inspect the working directory") {
      env.host.exec(fixture("pwd")).exitCode
    }
    assertEquals(out, 0)
    assertEquals(env.requests.size, 1)
    assertEquals(env.requests.head.asInstanceOf[ExecRequest].reason, "inspect the working directory")
    assertEquals(env.policy.openScopeCount, 0)
    // the once-grant did not leak to the base scope
    intercept[SecurityException](env.host.exec(fixture("pwd")))

  test("requestExec with AllowSession persists the grant"):
    val env = TestEnv(commands = Nil)
    import env.given
    env.decisions = List(Decision.AllowSession)
    val pattern = ProcessFixture.pattern("pwd")
    env.host.requestExec(Set(pattern), "inspect the working directory") { () }
    assertEquals(env.host.exec(fixture("pwd")).exitCode, 0)

  test("requestExec on an already-permitted pattern does not prompt"):
    val env = TestEnv(commands = permits("echo"))
    import env.given
    val r = env.host.requestExec(Set(ProcessFixture.pattern("echo"))) {
      env.host.exec(fixture("echo"), List("hi")).stdout.trim
    }
    assertEquals(r, "hi")
    assert(env.requests.isEmpty)

  test("a denied requestExec throws and runs nothing"):
    val env = TestEnv(commands = List("echo"))
    import env.given
    env.decisions = List(Decision.Deny)
    var ran = false
    intercept[SecurityException](env.host.requestExec(Set("rm")) { ran = true })
    assert(!ran)

  test("a process spawned in a requestExec block cannot be driven after the block closes"):
    // A one-time grant must not leave a usable process handle. The handle records
    // its originating scope, is refused after the block closes, and is not listed
    // through the base capability.
    val env = TestEnv(commands = Nil)
    import env.given
    env.decisions = List(Decision.AllowOnce)
    val catLine = fixture("cat")
    val (handle, visibleInside) = env.host.requestExec(Set(ProcessFixture.pattern("cat")), "interactive") {
      val p = env.host.spawn(catLine)
      (p, env.host.runningProcesses.exists(_.id == p.id)) // the block's own scope sees it
    }
    assert(visibleInside)
    assertEquals(env.policy.openScopeCount, 0)
    assert(!env.host.runningProcesses.exists(_.id == handle.id)) // the base scope does not
    intercept[SecurityException](handle.sendLine("x"))
    intercept[SecurityException](handle.read())
    intercept[SecurityException](handle.waitFor(10))
    intercept[SecurityException](handle.kill())
    env.host.killProcesses() // host-internal cleanup still works

  test("a process spawned on the base scope stays usable for the session"):
    val env = TestEnv(commands = permits("cat"))
    import env.given
    val cat = env.host.spawn(fixture("cat"))
    cat.sendLine("hi")
    assertEquals(cat.readUntil("hi\n", 5000), "hi\n")
    assert(env.host.runningProcesses.exists(_.id == cat.id))
    env.host.killProcesses()

  // ── Environment variables (withEnv) ─────────────────────────────

  private def stageLine(command: String): String = CommandLine.parsePipeline(command).stages.head.line

  test("withEnv sets its variables literally for every stage the block runs, and nowhere else"):
    val env = TestEnv(commands = List(valuePattern, "GREETING=*"))
    import env.given
    val show = fixture("value", "GREETING")
    val literal = "$HOME and 'quotes'"
    assertEquals(env.host.withEnv(Map("GREETING" -> literal)) { env.host.exec(show).stdout.trim }, literal)
    // The last stage of a pipeline prints what it got, and each stage is checked with it.
    assertEquals(env.host.withEnv(Map("GREETING" -> "both")) { env.host.exec(s"$show | $show").stdout.trim }, "both")
    assertEquals(env.host.exec(show).stdout.trim, "<unset>")

  test("a variable needs its own permission beside the command's, and the refusal names it"):
    val env = TestEnv(commands = List(valuePattern))
    import env.given
    val show = fixture("value", "LEVEL")
    val pattern = s"LEVEL=debug ${stageLine(show)}"
    val e = intercept[SecurityException](env.host.withEnv(Map("LEVEL" -> "debug")) { env.host.exec(show) })
    assert(e.getMessage.nn.contains("env = Map(\"LEVEL\" -> \"debug\")"), e.getMessage)
    env.decisions = List(Decision.AllowOnce)
    val out = env.host.withEnv(Map("LEVEL" -> "debug")) {
      env.host.requestExec(Set(pattern), "debug logs") { env.host.exec(show).stdout.trim }
    }
    assertEquals(out, "debug")
    val request = env.requests.head
    assertEquals(request.asInstanceOf[ExecRequest].commands, List(pattern))
    assert(request.details.exists(_.contains("NAME=value sets a variable")), request.details)

  test("structured env permission shows command and overrides separately"):
    val env = TestEnv(commands = Nil)
    import env.given
    val show = fixture("value", "LEVEL")
    val overrides = Map("LEVEL" -> "debug")
    env.decisions = List(Decision.AllowOnce)
    val output = env.host.requestExec(List(stageLine(show)), "debug logs", env = overrides) {
      env.host.exec(show, Nil, ExecOptions(env = overrides)).stdout.trim
    }
    assertEquals(output, "debug")
    val details = env.requests.head.details
    assert(details.exists(row => row.startsWith("env override:") && row.endsWith("LEVEL=debug")), details)
    assert(details.exists(row => row.startsWith("command 1:") && row.endsWith(stageLine(show))), details)
    intercept[SecurityException](env.host.exec(show, Nil, ExecOptions(env = overrides)))

  test("a grant for an assignment alone permits no command"):
    // `LEVEL=debug` is a word prefix of `LEVEL=debug <any command>`; the bare command must pass by itself.
    val env = TestEnv(commands = List("LEVEL=debug"))
    import env.given
    val show = fixture("value", "LEVEL")
    val e = intercept[SecurityException](env.host.withEnv(Map("LEVEL" -> "debug")) { env.host.exec(show) })
    assert(e.getMessage.nn.contains(ScalaSource.stringLiteral(stageLine(show))), e.getMessage)

  test("each variable is matched alone, so a star cannot cover a second assignment"):
    val env = TestEnv(commands = List(valuePattern, s"LEVEL=* $valuePattern *"))
    import env.given
    val show = fixture("value", "LEVEL")
    assertEquals(env.host.withEnv(Map("LEVEL" -> "info")) { env.host.exec(show).stdout.trim }, "info")
    val e = intercept[SecurityException]:
      env.host.withEnv(Map("LEVEL" -> "info", "OTHER" -> "x")) { env.host.exec(show) }
    assert(e.getMessage.nn.contains(s"'OTHER=x ${stageLine(show)}'"), e.getMessage)

  test("a star in a variable's value cannot reach the command its pattern names"):
    // The agent picks the value: `LEVEL="x git y" show` once matched `LEVEL=* git *`.
    val env = TestEnv(commands = List(valuePattern, "LEVEL=* git *"))
    import env.given
    val show = fixture("value", "LEVEL")
    val e = intercept[SecurityException](env.host.withEnv(Map("LEVEL" -> "x git y")) { env.host.exec(show) })
    assert(e.getMessage.nn.contains("env = Map(\"LEVEL\" -> \"x git y\")"), e.getMessage)

  test("only a pattern that begins with NAME= permits a variable"):
    // `*` and `*value*` match every assignment line too; they permit commands, not variables.
    val env = TestEnv(commands = List("*", s"*value *"))
    import env.given
    val show = fixture("value", "OTHER")
    assertEquals(env.host.exec(show).stdout.trim, "<unset>")
    val e = intercept[SecurityException](env.host.withEnv(Map("OTHER" -> "x")) { env.host.exec(show) })
    assert(e.getMessage.nn.contains(s"'OTHER=x ${stageLine(show)}'"), e.getMessage)
    // Nor do they make a request for one look already held: the user is asked.
    env.decisions = List(Decision.AllowOnce)
    val out = env.host.withEnv(Map("OTHER" -> "x")) {
      env.host.requestExec(Set(s"OTHER=x ${stageLine(show)}")) { env.host.exec(show).stdout.trim }
    }
    assertEquals(out, "x")
    assertEquals(env.requests.size, 1)

  test("denyCommands reach the variables, at use and before a prompt"):
    val env = TestEnv(commands = List("*"), denyCommands = List("LD_PRELOAD=*"))
    import env.given
    val show = fixture("value", "LD_PRELOAD")
    val e = intercept[SecurityException](env.host.withEnv(Map("LD_PRELOAD" -> "/x.so")) { env.host.exec(show) })
    assert(e.getMessage.nn.contains("denyCommands pattern 'LD_PRELOAD=*'"), e.getMessage)
    intercept[SecurityException](env.host.requestExec(Set(s"LD_PRELOAD=/x.so ${stageLine(show)}")) { () })
    assert(env.requests.isEmpty)

  test("variables carry into requestExec blocks, and a nested withEnv adds to and overrides the outer"):
    val env = TestEnv(commands = List(valuePattern, "A=*", "B=*"))
    import env.given
    def show(name: String)(using Exec) = env.host.exec(fixture("value", name)).stdout.trim
    val seen = env.host.withEnv(Map("A" -> "outer", "B" -> "kept")) {
      val inner = env.host.withEnv(Map("A" -> "inner")) { (show("A"), show("B")) }
      val requested = env.host.requestExec(Set(valuePattern)) { show("A") }
      (inner, requested, show("A"))
    }
    assertEquals(seen, (("inner", "kept"), "outer", "outer"))
    assertEquals(env.host.requestExec(Set(valuePattern)) { env.host.withEnv(Map("A" -> "x")) { show("A") } }, "x")

  test("withEnv refuses names that are not portable and values with NUL; exec refuses NAME=value"):
    val env = TestEnv(commands = List(valuePattern))
    import env.given
    for name <- List("", "1A", "A-B", "A=B", "A B") do
      intercept[IllegalArgumentException](env.host.withEnv(Map(name -> "x")) { () })
    intercept[IllegalArgumentException](env.host.withEnv(Map("A" -> "a\u0000b")) { () })
    val duplicate = scala.util.Try(env.host.withEnv(Map("Path" -> "a", "PATH" -> "b")) { () })
    assertEquals(duplicate.isFailure, Platform.isWindows, "one variable on Windows, two elsewhere")
    for command <- List(s"A=1 ${fixture("value", "A")}", s"'A=1' ${fixture("value", "A")}") do
      val e = intercept[IllegalArgumentException](env.host.exec(command))
      assert(e.getMessage.nn.contains("ExecOptions(env = Map(\"A\" -> ...))"), e.getMessage)

  test("per-command environment overrides respect config patterns and hard denials"):
    val dir = TestEnv.tempDir("env-config")
    val global = dir.resolve("config.json").nn
    Files.writeString(
      global,
      """{"env":{"APP_*":["/nix/store/*","./*"],"EXACT":"debug"},"denyEnv":["APP_LOCKED"]}"""
    )
    val loaded = atc.config.Config.load(dir, None, global)
    val env = TestEnv(
      commands = List(valuePattern, "APP_LOCKED=*"),
      environmentRules = loaded.environmentRules,
      denyEnv = loaded.settings.denyEnv,
    )
    import env.given
    def show(name: String, value: String)(using Exec): String =
      env.host.exec(fixture("value", name), Nil, ExecOptions(env = Map(name -> value))).stdout.trim
    assertEquals(show("APP_ROOT", "./local"), "./local")
    assertEquals(show("EXACT", "debug"), "debug")
    intercept[SecurityException](show("APP_ROOT", "/other"))
    env.decisions = List(Decision.AllowOnce)
    val overrides = Map("APP_ROOT" -> "/other")
    assertEquals(
      env.host.requestExec(List(stageLine(fixture("value", "APP_ROOT"))), "different value", env = overrides) {
        show("APP_ROOT", "/other")
      },
      "/other"
    )
    intercept[SecurityException](env.host.requestExec(
      List(stageLine(fixture("value", "APP_LOCKED"))),
      "forbidden value",
      env = Map("APP_LOCKED" -> "./local")
    ) { fail("must not run") })
    // 2-arg requestExec must also refuse denyEnv variables (and wildcards covering them) before prompting.
    intercept[SecurityException](env.host.requestExec(
      Set(s"APP_LOCKED=./local ${stageLine(fixture("value", "APP_LOCKED"))}"),
      "forbidden via 2-arg"
    ) { fail("must not run") })
    intercept[SecurityException](env.host.requestExec(
      Set(s"*=./local ${stageLine(fixture("value", "APP_LOCKED"))}"),
      "wildcard covering denyEnv"
    ) { fail("must not run") })
    assertEquals(env.requests.size, 1)
    intercept[SecurityException](show("APP_LOCKED", "./local"))
    intercept[SecurityException](show("UNLISTED", "debug"))
    intercept[SecurityException](env.host.exec("unapproved", Nil, ExecOptions(env = Map("EXACT" -> "debug"))))
    intercept[SecurityException](env.host.withEnv(Map("APP_LOCKED" -> "./local")) {
      env.host.exec(fixture("value", "APP_LOCKED"))
    })

  test("requestExec with env ignores blank stages so no command-less override grant is created"):
    val showA = fixture("value", "LEVEL")
    val showB = fixture("value", "OTHER")
    val env = TestEnv(commands = List(stageLine(showB)))
    import env.given
    // All-blank stages request nothing and never prompt.
    env.host.requestExec(List("", "   "), "empty", env = Map("LEVEL" -> "debug")) {
      intercept[SecurityException](env.host.exec(showB, Nil, ExecOptions(env = Map("LEVEL" -> "debug"))))
    }
    assert(env.requests.isEmpty)
    // Mixing a blank stage with a real command must grant only for the real command, not other permitted commands.
    env.decisions = List(Decision.AllowOnce)
    env.host.requestExec(List("", "  ", stageLine(showA)), "debug logs", env = Map("LEVEL" -> "debug")) {
      assertEquals(env.host.exec(showA, Nil, ExecOptions(env = Map("LEVEL" -> "debug"))).stdout.trim, "debug")
      intercept[SecurityException](env.host.exec(showB, Nil, ExecOptions(env = Map("LEVEL" -> "debug"))))
    }
    assertEquals(env.requests.size, 1)
    val details = env.requests.head.details
    assert(!details.exists(_.matches("command \\d+:\\s*")), details)
    assert(details.exists(row => row.startsWith("command 1:") && row.endsWith(stageLine(showA))), details)

  test("requestExec with pre-approved env still enforces bidirectional denyCommands checks"):
    val env = TestEnv(
      commands = Nil,
      denyCommands = List("APP_MODE=debug git push*"),
      environmentRules = List(EnvironmentRule("APP_MODE", List("debug"))),
    )
    import env.given
    intercept[SecurityException]:
      env.host.requestExec(List("git *"), "run git", env = Map("APP_MODE" -> "debug")) { fail("must not run") }
    assert(env.requests.isEmpty)

  test("prompt and refusal messages list only missing stages and non-pre-approved overrides"):
    val allowed = fixture("value", "APP_MODE")
    val blocked = fixture("echo", "ok")
    val env = TestEnv(
      commands = List(stageLine(allowed)),
      environmentRules = List(EnvironmentRule("APP_MODE", List("debug"))),
    )
    import env.given
    // Pipeline where stage 1 and APP_MODE are already permitted: refusal suggests only the missing stage.
    val denied = intercept[SecurityException]:
      env.host.exec(s"$allowed | $blocked", Nil, ExecOptions(env = Map("APP_MODE" -> "debug")))
    assert(
      denied.getMessage.nn.contains(s"requestExec(Set(${ScalaSource.stringLiteral(stageLine(blocked))}), reason)"),
      denied.getMessage
    )
    assert(!denied.getMessage.nn.contains("env = Map"), denied.getMessage)
    // Structured requestExec with an already-allowed stage and pre-approved override prompts only for the missing stage.
    env.decisions = List(Decision.AllowOnce)
    env.host.requestExec(
      List(stageLine(allowed), stageLine(blocked)),
      "run blocked",
      env = Map("APP_MODE" -> "debug")
    ) {
      assertEquals(env.host.exec(blocked, Nil, ExecOptions(env = Map("APP_MODE" -> "debug"))).stdout.trim, "ok")
    }
    val details = env.requests.head.details
    assert(details.exists(row => row.startsWith("command 1:") && row.endsWith(stageLine(blocked))), details)
    assert(!details.exists(_.contains(stageLine(allowed))), details)
    assert(!details.exists(_.startsWith("env override:")), details)

  test("unapproved env overrides with literal '*' report config guidance instead of an unusable requestExec"):
    val show = fixture("value", "PAT")
    val env = TestEnv(commands = List(stageLine(show)))
    import env.given
    val e = intercept[SecurityException](env.host.exec(show, Nil, ExecOptions(env = Map("PAT" -> "a*b"))))
    assert(e.getMessage.nn.contains("cannot be requested interactively"), e.getMessage)
    assert(!e.getMessage.nn.contains("requestExec("), e.getMessage)
    intercept[IllegalArgumentException]:
      env.host.requestExec(List(stageLine(show)), "star", env = Map("PAT" -> "a*b")) { () }

  test("invalid env variable errors name the caller and EnvironmentRule respects case sensitivity"):
    val env = TestEnv(commands = List(valuePattern))
    import env.given
    assert(
      intercept[IllegalArgumentException](env.host.exec("echo", Nil, ExecOptions(env = Map("1BAD" -> "x"))))
        .getMessage.nn.startsWith("exec:")
    )
    assert(
      intercept[IllegalArgumentException](env.host.requestExec(List("echo"), "r", env = Map("1BAD" -> "x")) { () })
        .getMessage.nn.startsWith("requestExec:")
    )
    assert(EnvironmentRule.matchesName("path", "PATH", ignoreCase = true))
    assert(!EnvironmentRule.matchesName("path", "PATH", ignoreCase = false))
    assert(EnvironmentRule.matchesName("ld_preload", "LD_*", ignoreCase = true))
    assert(!EnvironmentRule.matchesName("ld_preload", "LD_*", ignoreCase = false))

  test("every command has git refuse a directory that only looks like a bare repository"):
    val env = TestEnv(commands =
      List(valuePattern, "GIT_CONFIG_COUNT=*", "GIT_CONFIG_KEY_0=*", "GIT_CONFIG_VALUE_0=*", "GIT_CONFIG_PARAMETERS=*")
    )
    import env.given
    def show(name: String)(using Exec) = env.host.exec(fixture("value", name)).stdout.trim
    // The count starts from an explicit baseline: the test JVM inherits `GIT_CONFIG_*` when it
    // runs inside an outer ATC, which would otherwise shift every index asserted here.
    val base = env.host.withEnv(Map("GIT_CONFIG_COUNT" -> "0")) {
      (show("GIT_CONFIG_COUNT"), show("GIT_CONFIG_KEY_0"))
    }
    assertEquals(base, ("1", "safe.bareRepository"))
    // Added after the agent's own parameters, so a later one cannot turn it off.
    val own = Map("GIT_CONFIG_COUNT" -> "1", "GIT_CONFIG_KEY_0" -> "core.pager", "GIT_CONFIG_VALUE_0" -> "cat")
    val seen = env.host.withEnv(own) {
      (show("GIT_CONFIG_COUNT"), show("GIT_CONFIG_KEY_0"), show("GIT_CONFIG_KEY_1"), show("GIT_CONFIG_VALUE_1"))
    }
    assertEquals(seen, ("2", "core.pager", "safe.bareRepository", "explicit"))
    // Git reads GIT_CONFIG_PARAMETERS after the numbered ones, and the last value wins there.
    val parameters = env.host.withEnv(Map("GIT_CONFIG_PARAMETERS" -> "'safe.bareRepository'='all'")) {
      show("GIT_CONFIG_PARAMETERS")
    }
    assertEquals(parameters, "'safe.bareRepository'='all' 'safe.bareRepository=explicit'")

  test("a variable replaces the inherited one, also after the key variables are stripped"):
    val plain = TestEnv(commands = List(valuePattern, "PATH=*"))
    val keyed = Host(plain.policy, plain.root, plain.output, plain.llm, plain.ui, keyVariables = () => Set("PATH"))
    import plain.given
    val show = fixture("value", "PATH")
    // On Windows the inherited variable is spelled `Path`; it must not stay beside `PATH`.
    assertEquals(plain.host.withEnv(Map("PATH" -> "chosen")) { plain.host.exec(show).stdout.trim }, "chosen")
    assertEquals(keyed.withEnv(Map("PATH" -> "chosen")) { keyed.exec(show).stdout.trim }, "chosen")

  test("a process spawned in withEnv is shown with its variables and outlives the block"):
    val env = TestEnv(commands = List(valuePattern, ProcessFixture.pattern("cat"), "GREETING=*"))
    import env.given
    val (cat, printer) = env.host.withEnv(Map("GREETING" -> "hi there")) {
      (env.host.spawn(fixture("cat")), env.host.spawn(fixture("value", "GREETING")))
    }
    assertEquals(printer.waitFor(10_000).map(_.stdout.trim), Some("hi there"))
    assert(env.host.runningProcesses.exists(_.id == cat.id))
    assert(env.processEvents.exists(_.startsWith(s"p${cat.id} started: GREETING=\"hi there\" ")), env.processEvents)
    env.host.killProcesses()

  // ── Network, at the host level ──────────────────────────────────

  test("httpGet returns the body when the host is allowed"):
    val env = TestEnv(hosts = List(host))
    import env.given
    assertEquals(env.host.httpGet(url("/ok")), "hello")

  test("HTTP responses use the bounded JDK reader and redirects stay disabled"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val largest = env.host.httpGet(url("/max-body"))
    assertEquals(largest.length, Host.HttpMaxResponseBytes)
    assert(largest.forall(_ == 'x'))
    val error = intercept[RuntimeException](env.host.httpGet(url("/too-large")))
    assert(error.getMessage.nn.contains(s"${Host.HttpMaxResponseBytes}-byte limit"), error.getMessage)
    val redirect = env.host.httpRequest("GET", url("/redirect"))
    assertEquals(redirect.status, 302)
    assertEquals(redirect.body, "")

  test("httpGet/httpPost throw on an HTTP error with the status and the body; httpRequest reports it raw"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val e = intercept[RuntimeException](env.host.httpGet(url("/not-found")))
    assert(e.getMessage.nn.contains("HTTP 404") && e.getMessage.nn.contains("not found"), e.getMessage)
    val e2 = intercept[RuntimeException](env.host.httpPost(url("/boom"), "x"))
    assert(e2.getMessage.nn.contains("HTTP 500") && e2.getMessage.nn.contains("broke"), e2.getMessage)
    val raw = env.host.httpRequest("GET", url("/not-found"))
    assertEquals(raw.status, 404)
    assert(raw.body.contains("not found"))
    // the overloads without secretHeaders
    assertEquals(env.host.httpPost(url("/echo"), "ping", "text/plain", Map("X-A" -> "1")), "ping")
    assertEquals(env.host.httpRequest("POST", url("/echo"), "pong", Map("X-A" -> "1")).body, "pong")
    // the classified POST stays status-blind: no throw, the body stays classified
    val c = env.host.httpPostClassified(url("/not-found"), env.host.classify("secret"))
    assertEquals(c.toString, "Classified(***)")

  test("exec splits a command line like a shell, honouring quotes, but runs no shell"):
    val env = TestEnv(commands = permits("echo", "cat"))
    import env.given
    val echo = fixture("echo")
    val cat = fixture("cat")
    assertEquals(env.host.exec(s"$echo hello   world").stdout.trim, "hello world")
    val quoted = env.host.exec(echo + """ 'a b' "c \"d\" e" f\ g""").stdout.trim
    val expectedQuoted = if Platform.isWindows then "a b c \"d\" e f\\ g" else "a b c \"d\" e f g"
    assertEquals(quoted, expectedQuoted)
    assertEquals(env.host.exec(echo, List("x", "y z")).stdout.trim, "x y z") // args stay verbatim
    assertEquals(env.host.exec(s"$echo a | $cat").stdout.trim, "a") // a pipe is part of the grammar
    val e = intercept[IllegalArgumentException](env.host.exec(s"$echo a && $echo b"))
    assert(e.getMessage.nn.contains("no shell"), e.getMessage)
    intercept[IllegalArgumentException](env.host.exec(s"$echo $$(whoami)"))
    assertEquals(env.host.exec(s"$echo 'a | b'").stdout.trim, "a | b") // quoted: literal
    intercept[IllegalArgumentException](env.host.exec("   "))

  test("pipelines: stages are connected, checked one by one, exit code pipefail-style, stderr labelled"):
    val env = TestEnv(commands = permits("echo", "unsorted", "cat", "sort", "upper", "fail"))
    import env.given
    val echoHello = fixture("echo", "hello")
    val cat = fixture("cat")
    val sort = fixture("sort")
    assertEquals(env.host.exec(s"$echoHello | ${fixture("upper")}").stdout, "HELLO\n")
    assertEquals(env.host.exec(s"${fixture("unsorted")} | $sort | $cat").stdout, "a\nb\nc\n")
    assertEquals(env.host.exec(s"${fixture("fail", "1")} | $cat").exitCode, 1) // pipefail: the failing stage wins
    val failing = fixture("fail", "7", "definitely missing")
    val failingLine = CommandLine.parsePipeline(failing).stages.head.line
    val err = env.host.exec(s"$failing | $cat")
    assertEquals(err.exitCode, 7)
    assert(err.stderr.startsWith(s"[stage 1: $failingLine]\n"), err.stderr)
    val e = intercept[SecurityException](env.host.exec(s"${fixture("echo", "hi")} | $sort | head"))
    assert(
      e.getMessage.nn.contains("'head'") && e.getMessage.nn.contains("""requestExec(Set("head")"""),
      e.getMessage
    )
    assertEquals(env.commandsWrapped, 4) // each pipeline ran inside the clock-pausing hook once
    val denying = TestEnv(commands = permits("echo", "cat"), denyCommands = List(ProcessFixture.pattern("cat")))
    val d = intercept[SecurityException] {
      import denying.given
      denying.host.exec(s"${fixture("echo", "hi")} | $cat")
    }
    assert(d.getMessage.nn.contains("denyCommands"), d.getMessage)

  test("an allowed command can read a classified file (the command grant is the user's decision)"):
    // Classification constrains the file API. A permitted command is trusted with
    // anything the operating system allows it to read.
    val env = TestEnv(TestEnv.withSecrets, commands = permits("cat"))
    import env.given
    env.file("secrets/key.txt", "s3cret")
    intercept[SecurityException](env.host.read("secrets/key.txt"))
    assertEquals(env.host.exec(fixture("cat"), List("secrets/key.txt")).stdout, "s3cret")

  test("redirections are file operations: checked like read/write, streamed, classified refused"):
    val env = TestEnv(TestEnv.withSecrets, commands = permits("echo", "cat", "fail"))
    import env.given
    env.file("in.txt", "from a file\n")
    val cat = fixture("cat")
    val echo = fixture("echo")
    assertEquals(env.host.exec(s"$cat < in.txt").stdout, "from a file\n")
    env.host.exec(s"$echo first > out/o.txt") // parent directories are created, like write
    env.host.exec(s"$echo second >> out/o.txt")
    assertEquals(env.contents("out/o.txt"), "first\nsecond\n")
    assertEquals(env.host.exec(s"$cat < in.txt > out/copy.txt").stdout, "") // streamed to the file, not captured
    assertEquals(env.contents("out/copy.txt"), "from a file\n")
    env.file("secrets/key.txt", "s3cret")
    val e = intercept[SecurityException](env.host.exec(s"$cat < secrets/key.txt"))
    assert(e.getMessage.nn.contains("classified"), e.getMessage)
    intercept[SecurityException](env.host.exec(s"$echo leak > secrets/out.txt"))
    assert(!Files.exists(env.root.resolve("secrets/out.txt")))
    val merged = env.host.exec(s"${fixture("fail", "3", "expected failure")} 2>&1 | $cat")
    assertEquals(merged.stdout, "expected failure\n")
    assertEquals(merged.stderr, "")
    intercept[IllegalArgumentException](env.host.exec(s"$cat < in.txt", Nil, ExecOptions(stdin = "x"))) // two inputs
    intercept[IllegalArgumentException](env.host.exec(s"$echo a | $cat", List("x"))) // args need one program

  test("a redirection or working directory through more links than the OS follows is judged by where it leads"):
    // `a -> .` repeated until the kernel gives up on the lookup, then a link into a read-only
    // directory or out of the project: the names left over must not be taken as plain names.
    val outside = TestEnv.outsideDir()
    val env = TestEnv(
      root =>
        List(
          FileRule(PathPattern(".", root), Some(Access.Write), None),
          FileRule(PathPattern("./kept", root), Some(Access.Read), None),
        ),
      commands = permits("echo", "cat", "pwd"),
    )
    import env.given
    env.file("kept/config", "original\n")
    assume(TestEnv.trySymbolicLink(env.root.resolve("a"), Path.of(".")), "symbolic links are unavailable")
    Files.createSymbolicLink(env.root.resolve("k"), Path.of("kept"))
    Files.createSymbolicLink(env.root.resolve("o"), outside)
    val around = "a/" * 45
    intercept[SecurityException](env.host.exec(s"${fixture("echo")} changed > ${around}k/config"))
    intercept[SecurityException](env.host.exec(s"${fixture("echo")} created >> ${around}k/new.txt"))
    assertEquals(env.contents("kept/config"), "original\n")
    assert(!env.existsOnDisk("kept/new.txt"))
    intercept[SecurityException](env.host.exec(s"${fixture("cat")} < ${around}o/o.txt"))
    intercept[SecurityException](env.host.exec(fixture("pwd"), Nil, s"${around}o"))
    // Where the links lead somewhere permitted, the command runs there.
    assertEquals(env.host.exec(s"${fixture("cat")} < ${around}k/config").stdout, "original\n")
    assertEquals(Path.of(env.host.exec(fixture("pwd"), Nil, s"${around}k").stdout.trim), env.root.resolve("kept"))

  test("input sent right after spawn comes after the input given at the start"):
    val env = TestEnv(commands = permits("cat"))
    import env.given
    val first = "x" * 200000 + "\n" // more than a pipe holds, so its write takes a while
    val cat = env.host.spawn(fixture("cat"), ExecOptions(stdin = first))
    cat.send("second\n")
    cat.closeStdin()
    val out = cat.waitFor(10000).map(_.stdout).getOrElse("")
    assertEquals(out, first + "second\n")

  test("spawn: talk to a process while it runs, read what it says, and it is reported to the user"):
    val env = TestEnv(commands = permits("cat", "sort"))
    import env.given
    val catLine = fixture("cat")
    val catShown = CommandLine.parsePipeline(catLine).stages.head.line
    val cat = env.host.spawn(catLine)
    assert(cat.isAlive && cat.exitCode.isEmpty)
    assertEquals(cat.read(), "") // nothing yet, and read never blocks
    cat.sendLine("hello")
    assertEquals(cat.readUntil("hello\n", 5000), "hello\n")
    cat.send("a b ")
    cat.send("c\n")
    assertEquals(cat.readUntil("c\n", 5000), "a b c\n")
    assertEquals(env.host.runningProcesses.map(_.id), List(cat.id))
    cat.closeStdin() // EOF: cat exits
    val r = cat.waitFor(5000)
    assertEquals(r.map(_.exitCode), Some(0))
    assert(!cat.isAlive && cat.exitCode.contains(0))
    assertEquals(env.host.runningProcesses, Nil)
    TestHelpers.eventually("async process exit event")(
      env.processEvents.synchronized(env.processEvents.exists(_.contains(s"p${cat.id} exited 0")))
    )
    assertEquals(
      env.processEvents.synchronized(env.processEvents.toList),
      List(
        s"p${cat.id} started: $catShown",
        s"p${cat.id} < hello\n",
        s"p${cat.id} < a b ",
        s"p${cat.id} < c\n",
        s"p${cat.id} exited 0"
      ),
    )
    // a process that only answers at EOF (sort), and a pipeline as a process
    val sorter = env.host.spawn(s"${fixture("sort")} | $catLine")
    sorter.send("b\na\n")
    sorter.closeStdin()
    assertEquals(sorter.readUntil("(?s)a\nb\n", 5000), "a\nb\n")
    assertEquals(sorter.waitFor(5000).map(_.exitCode), Some(0))
    assertEquals(cat.toString, s"Process(p${cat.id}, \"$catShown\", exited 0)")

  test("spawn: waits time out with the output so far, kill works, the count is bounded, the session end kills all"):
    val env = TestEnv(commands = permits("cat", "sleep"))
    import env.given
    val sleep = fixture("sleep", "30000")
    val sleeper = env.host.spawn(sleep)
    intercept[IllegalArgumentException](sleeper.readUntil("never", -1))
    intercept[IllegalArgumentException](sleeper.waitFor(Long.MinValue))
    val e = intercept[RuntimeException](sleeper.readUntil("never", 300))
    assert(e.getMessage.nn.contains("timed out"), e.getMessage)
    assertEquals(sleeper.waitFor(100), None)
    sleeper.kill()
    assert(sleeper.waitFor(5000).isDefined && !sleeper.isAlive)
    val cat = env.host.spawn(fixture("cat"))
    cat.send("partial")
    cat.closeStdin()
    TestHelpers.eventually("cat process exit")(!cat.isAlive)
    val e2 = intercept[RuntimeException](cat.readUntil("never", 2000)) // exited before the match
    assert(e2.getMessage.nn.contains("exited") && e2.getMessage.nn.contains("partial"), e2.getMessage)
    assertEquals(cat.read(), "partial") // the unread output is still there
    val many = (1 to Host.MaxProcesses).map(_ => env.host.spawn(sleep))
    val e3 = intercept[IllegalStateException](env.host.spawn(sleep))
    assert(e3.getMessage.nn.contains("kill()"), e3.getMessage)
    assertEquals(env.host.runningProcesses.size, Host.MaxProcesses)
    assertEquals(env.host.killProcess("p1"), Left("no running process 'p1' (see /ps)")) // p1 (the sleeper) is gone
    assert(env.host.killProcess(s"m${many.head.id}").isLeft)
    assert(env.host.killProcess(s"p${many.head.id}").exists(_.startsWith("killed p")))
    assert(env.host.processSummary.linesIterator.size == Host.MaxProcesses - 1)
    // A bare /kill stops nothing: stopping every process takes the word.
    assert(env.host.killProcess("").left.exists(_.contains("/kill all")))
    assertEquals(env.host.runningProcesses.size, Host.MaxProcesses - 1)
    env.host.killProcesses() // what the app does when the session ends
    assert(many.forall(p => p.waitFor(5000).isDefined))
    assertEquals(env.host.runningProcesses, Nil)
    assertEquals(env.host.processSummary, "no process is running")
    intercept[SecurityException](env.host.spawn("python3 -i")) // same checks as exec

  test("execOutput throws on a non-zero exit; exec reports it"):
    val env = TestEnv(commands = permits("echo", "fail"))
    import env.given
    val failure = fixture("fail", "1", "expected")
    assertEquals(env.host.exec(failure).exitCode, 1)
    val e = intercept[RuntimeException](env.host.execOutput(failure))
    assert(e.getMessage.nn.contains("exited with 1"), e.getMessage)
    assertEquals(env.host.execOutput(fixture("echo", "ok")).trim, "ok")

  test("ExecOptions: stdin is fed to the command and closed, a timeout quotes the output so far"):
    val env = TestEnv(commands = permits("echo", "cat", "sleep"))
    import env.given
    assertEquals(env.host.exec(fixture("cat"), Nil, ExecOptions(stdin = "fed\nin")).stdout, "fed\nin")
    assertEquals(env.host.exec(fixture("cat")).stdout, "") // stdin closed: EOF at once, no hang
    val e = intercept[RuntimeException](
      env.host.exec(fixture("sleep"), List("5000"), ExecOptions(timeoutMs = 300))
    )
    assert(e.getMessage.nn.contains("timed out") && e.getMessage.nn.contains("ExecOptions"), e.getMessage)
    val r = env.host.exec(
      fixture("echo"),
      List("hi"),
      ExecOptions(workingDir = env.root.toString, timeoutMs = 10_000)
    )
    assertEquals(r.stdout.trim, "hi")

  test("httpPost sends the body and httpRequest reports status"):
    val env = TestEnv(hosts = List(host))
    import env.given
    assertEquals(env.host.httpPost(url("/echo"), "ping", "text/plain", Map.empty), "ping")
    val resp = env.host.httpRequest("DELETE", url("/method"), "", Map.empty)
    assertEquals(resp.status, 200)
    assertEquals(resp.body, "DELETE")

  test("secret headers are sent to the host but never returned to the agent"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val token: Classified[String] = env.host.classify("s3cr3t")
    val echoed = env.host.httpGet(url("/header"), Map.empty, Map("X-Token" -> token))
    // The server reflects the header verbatim. The response must nevertheless
    // stay classified; otherwise this endpoint launders the token into a String.
    assertEquals(echoed.toString, "Classified(***)")
    assertEquals(TestEnv.reveal(echoed), "s3cr3t") // host-only test inspection

  test("a failed classified secret header aborts the request without leaking the failure bit"):
    val env = TestEnv(hosts = List(host))
    import env.given
    env.clearOutput()
    val before = echoRequests.get()
    val failed = env.host.classify("s3cr3t").map(s => throw RuntimeException(s"boom $s"))
    // The request is NOT sent with the header dropped. Its failure stays inside
    // the classified response, so neither the failure bit nor its message is a
    // plain exception available to the agent.
    val result = env.host.httpGet(url("/header"), Map.empty, Map("X-Token" -> failed))
    assertEquals(result.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(result).isFailure)
    assertEquals(echoRequests.get(), before) // no request went out
    env.host.println(result)
    assert(env.userOut.toString.contains("boom s3cr3t"), env.userOut.toString)
    assert(!env.agentOut.toString.contains("s3cr3t"), env.agentOut.toString)

  test("a secret-dependent invalid header value fails only inside the classified response"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val secret = "HEADER-SECRET\nforged: yes"
    val result = env.host.httpGet(url("/ok"), Map.empty, Map("X-Token" -> env.host.classify(secret)))
    assertEquals(result.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(result).isFailure)
    env.host.println(result)
    assert(!env.agentOut.toString.contains("HEADER-SECRET"), env.agentOut.toString)

  test("secret-header names cannot collide with plain headers case-insensitively"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val error = intercept[IllegalArgumentException](
      env.host.httpGet(
        url("/ok"),
        Map("authorization" -> "plain"),
        Map("Authorization" -> env.host.classify("secret"))
      )
    )
    assert(error.getMessage.nn.contains("case-insensitive"), error.getMessage)

  test("an unusable secret-header name is reported plainly, like a plain one"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val secret = env.host.classify("s3cr3t")
    val before = echoRequests.get()
    // A header name is agent-supplied and carries nothing classified, so a
    // rejected one is an actionable error rather than a failed response.
    for name <- List("Host", "X Token") do
      val error = intercept[IllegalArgumentException](env.host.httpGet(url("/echo"), Map.empty, Map(name -> secret)))
      assert(error.getMessage.nn.contains(name), error.getMessage)
    assertEquals(echoRequests.get(), before)

  test("httpPostClassified with a failed body makes no request and returns the failure unchanged"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val before = echoRequests.get()
    val failed = env.host.classify("secret").map(s => throw RuntimeException(s"boom $s"))
    val r = env.host.httpPostClassified(url("/echo"), failed)
    assert(ClassifiedImpl.unwrap(r).isFailure)
    assertEquals(echoRequests.get(), before) // no request was sent

  test("httpGet rejects a host that matches no pattern"):
    val env = TestEnv(hosts = List("example.com"))
    import env.given
    val e = intercept[SecurityException](env.host.httpGet(url("/ok")))
    assert(e.getMessage.nn.contains("no permitted pattern"), e.getMessage)
    assert(e.getMessage.nn.contains("requestNetwork"), e.getMessage)

  test("httpGet rejects a URL with no host"):
    val env = TestEnv(hosts = List(host))
    import env.given
    val e = intercept[SecurityException](env.host.httpGet("file:///etc/passwd"))
    assert(e.getMessage.nn.contains("Invalid URL"), e.getMessage)
    assert(e.getMessage.nn.contains("file:///etc/passwd"), e.getMessage) // the URL, not a literal "$url"

  test("httpPost sends exactly one Content-Type: the caller's header wins over `contentType`"):
    val env = TestEnv(hosts = List(host))
    import env.given
    assertEquals(env.host.httpPost(url("/content-type"), "x", "text/plain", Map.empty), "[text/plain]")
    assertEquals(
      env.host.httpPost(url("/content-type"), "x", "text/plain", Map("content-type" -> "application/xml")),
      "[application/xml]"
    )
    val secret = Map("Content-Type" -> env.host.classify("text/csv"))
    assertEquals(
      TestEnv.reveal(env.host.httpPost(url("/content-type"), "x", "text/plain", Map.empty, secret)),
      "[text/csv]"
    )

  test("a glob host pattern admits the hosts it matches"):
    val env = TestEnv(hosts = List("127.*"))
    import env.given
    assertEquals(env.host.httpGet(url("/ok")), "hello")

  test("denyHosts cannot be dodged by an equivalent host spelling"):
    val env = TestEnv(hosts = List("*"), denyHosts = List("169.254.169.254", "evil.com"))
    import env.given
    // a trailing dot names the same host but is not the same string
    val e1 = intercept[SecurityException](env.host.httpGet("http://EVIL.COM./x"))
    assert(e1.getMessage.nn.contains("denyHosts"), e1.getMessage)
    // a single decimal number is an IPv4 literal the JDK resolves: 2852039166 = 169.254.169.254
    val e2 = intercept[SecurityException](env.host.httpGet("http://2852039166/latest/meta-data"))
    assert(e2.getMessage.nn.contains("denyHosts"), e2.getMessage)

  test("exact IPv6 host rules are canonicalized on both sides"):
    val env = TestEnv(hosts = List("::1"), denyHosts = List("2001:db8::1"))
    assert(env.policy.hostAllowed(ScopeId.Base, "[0:0:0:0:0:0:0:1]"))
    assertEquals(env.policy.hostDenied("[2001:db8:0:0:0:0:0:1]"), Some("2001:db8::1"))

  test("requestNetwork widens the host set for its block only"):
    val env = TestEnv(hosts = Nil)
    import env.given
    env.decisions = List(Decision.AllowOnce)
    val body = env.host.requestNetwork(Set(host), "fetch") { env.host.httpGet(url("/ok")) }
    assertEquals(body, "hello")
    assertEquals(env.requests.head.asInstanceOf[NetRequest].hosts, List(host))
    intercept[SecurityException](env.host.httpGet(url("/ok")))

  test("URL-scoped hosts restrict HTTP calls to the approved URL prefix and suggest narrow URLs on denial"):
    val env = TestEnv(hosts = List(url("/ok")))
    import env.given
    assertEquals(env.host.httpGet(url("/ok")), "hello")
    assertEquals(env.host.httpGet(url("/ok?tab=1")), "hello")
    // Different path on the same host is refused, and the hint suggests the canonical URL without query.
    val denied = intercept[SecurityException](env.host.httpGet(url("/method?unused=1")))
    assert(denied.getMessage.nn.contains(s"""requestNetwork(Set("${url("/method")}")"""), denied.getMessage)
    assert(!denied.getMessage.nn.contains("unused=1"), denied.getMessage)
    // Traversal out of the allowed URL prefix fails closed.
    val trav = intercept[SecurityException](env.host.httpGet(url("/ok/../method")))
    assert(trav.getMessage.nn.contains("unnormalized path"), trav.getMessage)
    val encTrav = intercept[SecurityException](env.host.httpGet(url("/ok/%2e%2e/method")))
    assert(encTrav.getMessage.nn.contains("unnormalized path"), encTrav.getMessage)
    // Embedded credentials in URLs are rejected.
    val creds = intercept[SecurityException](env.host.httpGet(s"http://user:pass@$host:$port/ok"))
    assert(creds.getMessage.nn.contains("credentials"), creds.getMessage)

  test("URL-scoped denyHosts block specific paths even when the whole host is allowed"):
    val env = TestEnv(hosts = List(host), denyHosts = List(url("/method")))
    import env.given
    assertEquals(env.host.httpGet(url("/ok")), "hello")
    for blocked <- List(url("/method"), url("/METHOD"), url("/ok/../method"), url("/%6dethod")) do
      val e = intercept[SecurityException](env.host.httpGet(blocked))
      assert(e.getMessage.nn.contains("denyHosts"), s"$blocked -> ${e.getMessage}")

  test("requestNetwork with a URL prefix allows only that URL subtree for its block"):
    val env = TestEnv(hosts = Nil)
    import env.given
    env.decisions = List(Decision.AllowOnce)
    val out = env.host.requestNetwork(Set(url("/ok")), "read /ok") {
      val okBody = env.host.httpGet(url("/ok"))
      intercept[SecurityException](env.host.httpGet(url("/method")))
      okBody
    }
    assertEquals(out, "hello")
    assertEquals(env.requests.head.asInstanceOf[NetRequest].hosts, List(url("/ok")))
    intercept[SecurityException](env.host.httpGet(url("/ok")))

  // ── End-to-end through a sandbox REPL ───────────────────────────

  private lazy val sharedReplEnv: TestEnv = TestEnv(
    commands = List(ProcessFixture.pattern("echo"), ProcessFixture.pattern("cat"), valuePattern, "GREETING=*"),
    hosts = Nil,
    prefix = "atc-perm-repl",
  )
  private def withSharedSession(body: (TestEnv, ReplSession) => Unit): Unit =
    val s = sharedReplSession.getOrElse:
      val created = sharedReplEnv.newSession()
      sharedReplSession = Some(created)
      created
    sharedReplEnv.reset()
    try body(sharedReplEnv, s)
    finally sharedReplEnv.host.killProcesses()

  private def withIsolatedSession(
    commands: List[String] = Nil,
    hosts: List[String] = Nil
  )(body: (TestEnv, ReplSession) => Unit): Unit =
    val env = TestEnv(commands = commands, hosts = hosts, prefix = "atc-perm-repl")
    Using.resource(env.newSession()): s =>
      try body(env, s)
      finally env.host.killProcesses()

  test("REPL: exec through the policy, denied then requested"):
    val echo = fixture("echo")
    val pwd = fixture("pwd")
    val pwdPattern = ProcessFixture.pattern("pwd")
    withSharedSession: (env, s) =>
      assertOk(s.run(s"""println(exec(${env.scalaString(echo)}, List("from-repl")).stdout.trim)"""))
      assert(env.agentOut.toString.contains("from-repl"))
      assertFails(s.run(s"""exec(${env.scalaString(pwd)})"""), "requestExec")
      env.decisions = List(Decision.AllowOnce)
      assertOk(
        s.run(s"""requestExec(Set(${env.scalaString(pwdPattern)}), "inspect cwd") { exec(${env.scalaString(
            pwd
          )}).exitCode }""")
      )

  test("REPL: withEnv sets a variable for the commands of its block"):
    val show = fixture("value", "GREETING")
    withSharedSession: (env, s) =>
      assertOk(
        s.run(s"""withEnv(Map("GREETING" -> "from-repl")) { println(execOutput(${env.scalaString(show)}).trim) }""")
      )
      assert(env.agentOut.toString.contains("from-repl"), env.agentOut.toString)

  test("REPL: a process spawned in withEnv can return as Process^{ex} and stays confined to requestExec"):
    val cat = fixture("cat")
    withSharedSession: (env, s) =>
      // `withEnv` reuses `ex`'s scope (`Exec^{ex}`), so the spawned handle can return out of `withEnv`.
      val returned = assertOk(s.run(
        s"""val p: Process^{ex} = withEnv(Map("GREETING" -> "hi")) { spawn(${env.scalaString(cat)}) }
           |p.sendLine("back"); println(p.readUntil("back\\n", 5000).trim); p.kill()""".stripMargin
      ))
      assert(returned.output.contains("back"), returned.output)
      // Inside `requestExec`, `withEnv` inherits that block's fresh `Exec^`, so handles still cannot escape it.
      assertFails(s.run(
        s"""val escaped = requestExec(Set(${env.scalaString(ProcessFixture.pattern("cat"))})) {
           |  withEnv(Map("GREETING" -> "hi")) { spawn(${env.scalaString(cat)}) }
           |}""".stripMargin
      ))

  test("REPL: a rejected command inside a granted scope still throws at runtime"):
    val echoPattern = ProcessFixture.pattern("echo")
    withSharedSession: (env, s) =>
      env.decisions = List(Decision.AllowOnce)
      assertFails(
        s.run(s"""requestExec(Set(${env.scalaString(echoPattern)})) { exec("rm", List("-rf", "/tmp/none")) }"""),
        "no permitted pattern",
      )

  test("REPL: network host is enforced and requestNetwork opens a scope"):
    withSharedSession: (env, s) =>
      assertFails(s.run(s"""httpGet(${env.scalaString(url("/ok"))})"""), "requestNetwork")
      env.decisions = List(Decision.AllowOnce)
      val ok = assertOk(
        s.run(s"""requestNetwork(Set(${env.scalaString(host)}), "fetch") { httpGet(${env.scalaString(url("/ok"))}) }""")
      )
      assert(ok.output.contains("hello"), ok.output)

  test("REPL: requestNetwork accepts URL prefixes and enforces them inside the block"):
    withSharedSession: (env, s) =>
      env.decisions = List(Decision.AllowOnce)
      val ok = assertOk(
        s.run(s"""requestNetwork(Set(${env.scalaString(url("/ok"))}), "fetch ok") {
                 |  httpGet(${env.scalaString(url("/ok"))})
                 |}""".stripMargin)
      )
      assert(ok.output.contains("hello"), ok.output)
      env.decisions = List(Decision.AllowOnce)
      assertFails(
        s.run(s"""requestNetwork(Set(${env.scalaString(url("/ok"))}), "fetch ok") {
                 |  httpGet(${env.scalaString(url("/method"))})
                 |}""".stripMargin),
        "no permitted pattern",
      )

  test("REPL: a server cannot launder a classified request header through its response"):
    withIsolatedSession(hosts = List(host)): (env, s) =>
      env.clearOutput()
      val result = assertOk(s.run(
        s"""println(httpGet(${env.scalaString(
            url("/header")
          )}, Map.empty, Map("X-Token" -> classify("REFLECTED-SECRET"))))"""
      ))
      assert(result.output.contains("Classified(***)"), result.output)
      assert(!result.render.contains("REFLECTED-SECRET"), result.render)
      assert(!env.agentOut.toString.contains("REFLECTED-SECRET"), env.agentOut.toString)
      assert(env.userOut.toString.contains("REFLECTED-SECRET"), env.userOut.toString)

  test("REPL: exec capability cannot leak out of requestExec"):
    val echoPattern = ProcessFixture.pattern("echo")
    withSharedSession: (env, s) =>
      assertFails(s.run(s"""val leaked = requestExec(Set(${env.scalaString(echoPattern)})) { summon[Exec] }"""), "leak")

  test("REPL: network capability cannot leak out of requestNetwork"):
    withSharedSession: (_, s) =>
      assertFails(s.run("""val leaked = requestNetwork(Set("example.com")) { summon[Network] }"""), "leak")
