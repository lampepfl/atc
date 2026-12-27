package atc.perms

import atc.{ScriptedPrompter, TestEnv}
import atc.host.CommandLine
import atc.platform.{PathGlob, Platform, PlatformPath}

import java.nio.file.{Files, Path}
import scala.util.matching.Regex

class PolicySuite extends munit.FunSuite:

  val root: Path = TestEnv.tempDir("atc-policy").toRealPath()
  Files.createDirectories(root.resolve("src/main"))
  Files.createDirectories(root.resolve("build"))
  Files.createDirectories(root.resolve("secrets/inner"))
  Files.writeString(root.resolve("src/main/A.scala"), "a")
  Files.writeString(root.resolve("secrets/key.txt"), "k")
  Files.writeString(root.resolve(".env"), "X=1")

  def rules(specs: (String, Option[Access], Option[Boolean], Boolean)*): List[FileRule] =
    specs.toList.map((p, a, c, l) => FileRule(PathPattern(p, root), a, c, l))

  test("revoking a session grant removes only that grant and preserves configured access"):
    val policy = Policy(Nil, List("git status"), Nil, _ => Decision.AllowSession)
    policy.closeScope(policy.requestExec(ScopeId.Base, List("npm test"), "test"))
    policy.closeScope(policy.requestNet(ScopeId.Base, List("example.com"), "read"))
    policy.revoke(SessionGrant.Command("npm test"))
    assert(!policy.commandAllowed(ScopeId.Base, "npm test"))
    assert(policy.commandAllowed(ScopeId.Base, "git status"))
    assert(policy.hostAllowed(ScopeId.Base, "example.com"))
    assertEquals(policy.sessionGrants, List(SessionGrant.Host("example.com")))

  test("meet semantics: sub-folder inherits and can only get stricter"):
    val p = Policy(
      rules(
        (".", Some(Access.Write), None, false),
        ("build", Some(Access.Read), None, false),
        ("secrets", None, Some(true), false),
        (".env", None, Some(true), false),
        ("build/generated", Some(Access.Write), None, false), // wider than parent: ignored (clamped)
      ),
      Nil,
      Nil,
      ScriptedPrompter()
    )
    assertEquals(p.configPerm(root.resolve("src/main/A.scala")), Perm(Access.Write, false))
    assertEquals(p.configPerm(root.resolve("build/x.jar")), Perm(Access.Read, false))
    assertEquals(p.configPerm(root.resolve("build/generated/y")), Perm(Access.Read, false))
    assertEquals(p.configPerm(root.resolve("secrets/key.txt")), Perm(Access.Write, true))
    assertEquals(p.configPerm(root.resolve("secrets/inner/deep")), Perm(Access.Write, true))
    assertEquals(p.configPerm(root.resolve(".env")), Perm(Access.Write, true))
    // unmatched path: no access
    assertEquals(p.configPerm(Path.of("/etc/passwd")), Perm(Access.None, false))
    // component pattern applies anywhere
    assertEquals(p.configPerm(Path.of("/tmp/other/.env")), Perm(Access.None, true))

  test("component, anchored and absolute patterns"):
    val comp = PathPattern("*.pem", root)
    assert(comp.matches(root.resolve("a/b/c.pem")))
    assert(!comp.matches(root.resolve("a/b/c.txt")))
    // A new `.ATC` is the same directory as `.atc` on NTFS and on the APFS macOS formats, so the
    // locked rule must cover it before it exists (canonicalization only fixes the case of existing names).
    assertEquals(comp.matches(root.resolve("a/b/C.PEM")), Platform.caseInsensitivePaths)
    assertEquals(PathPattern(".atc", root).matches(root.resolve("sub/.ATC/config.json")), Platform.caseInsensitivePaths)
    // The same holds for the literal part of exact and anchored patterns.
    assertEquals(PathPattern("./secrets", root).matches(root.resolve("SECRETS/k")), Platform.caseInsensitivePaths)
    assertEquals(PathPattern("./vault/*.txt", root).matches(root.resolve("VAULT/k.txt")), Platform.caseInsensitivePaths)
    assert(!PathPattern("./secrets", root).matches(root.resolve("secretsx/k")))
    val anchored = PathPattern("src/*/A.scala", root)
    assert(anchored.matches(root.resolve("src/main/A.scala")))
    assert(!anchored.matches(root.resolve("other/src/main/A.scala")))
    if Platform.isWindows then
      val windowsSpelling = PathPattern("src\\*\\A.scala", root)
      assert(windowsSpelling.matches(root.resolve("src/main/A.scala")))
      intercept[IllegalArgumentException](PathPattern("C:work*", root))
    else
      assert(!anchored.matches(root.resolve("src\\main\\A.scala")), "a Unix backslash is part of one component")
    val star = PathPattern("**/inner", root)
    assert(star.matches(root.resolve("secrets/inner/deep/x")))
    val abs = PathPattern(root.resolve("build").toString, root)
    assert(abs.matches(root.resolve("build/x")))
    assert(!abs.matches(root.resolve("src")))
    val absoluteGlob = PathPattern(s"${PlatformPath.portable(root)}/src/*/A.scala", root)
    assert(absoluteGlob.matches(root.resolve("src/main/A.scala")))
    assert(!absoluteGlob.matches(root.resolve("src/main/B.scala")))
    val fileSystemRoot = PathPattern(root.getRoot.nn.toString, root)
    assert(fileSystemRoot.matches(root))
    val home = PathPattern("~", root)
    assert(home.matches(Path.of(scala.util.Properties.userHome).resolve("x")))
    assertEquals(
      PlatformPath.expandHome("~\\nested\\config.json"),
      Path.of(scala.util.Properties.userHome, "nested", "config.json").toString,
    )
    assertEquals(PlatformPath.portable(Path.of("a", "b", "c")), "a/b/c")
    if !Platform.isWindows then assertEquals(PlatformPath.portable(Path.of("a\\b")), "a\\b")

  test("requests widen access once or for the session, deny throws"):
    val prompter = ScriptedPrompter(List(Decision.AllowOnce, Decision.Deny, Decision.AllowSession))
    val p = Policy(rules((".", Some(Access.Read), None, false)), Nil, Nil, prompter)
    val f = root.resolve("src/main/A.scala")
    assertEquals(p.effective(ScopeId.Base, f).access, Access.Read)
    // read is already held: no prompt, scope opened
    val s0 = p.requestFile(ScopeId.Base, root.resolve("src"), Access.Read, "")
    assert(prompter.requests.isEmpty, prompter.requests.toString)
    p.closeScope(s0)
    // once
    val s1 = p.requestFile(ScopeId.Base, root.resolve("src"), Access.Write, "edit")
    assertEquals(p.effective(s1, f).access, Access.Write)
    assertEquals(p.effective(ScopeId.Base, f).access, Access.Read) // base unchanged
    p.closeScope(s1)
    intercept[SecurityException](p.effective(s1, f)) // closed scope is unusable
    // deny
    intercept[SecurityException](p.requestFile(ScopeId.Base, root.resolve("src"), Access.Write, "again"))
    // session
    val s3 = p.requestFile(ScopeId.Base, root.resolve("src"), Access.Write, "third")
    p.closeScope(s3)
    assertEquals(p.effective(ScopeId.Base, f).access, Access.Write)
    assertEquals(prompter.requests.size, 3)

  test("always allowing grants for the session, and a file request carries the configured ceiling"):
    val prompter = ScriptedPrompter(List(Decision.AllowAlways))
    val p = Policy(
      rules((".", Some(Access.Write), None, false), (".git", Some(Access.Read), None, false)),
      Nil,
      Nil,
      prompter,
    )
    val hook = root.resolve(".git/hooks/pre-commit")
    p.closeScope(p.requestFile(ScopeId.Base, hook, Access.Write, "hook"))
    assertEquals(p.effective(ScopeId.Base, hook).access, Access.Write, "a standing grant, like the session's")
    assertEquals(prompter.requests.toList.collect { case f: FileRequest => f.ceiling }, List(Access.Read))

  test("a request that needs no prompt does not raise stricter rules below its path"):
    val prompter = ScriptedPrompter()
    val p = Policy(
      rules(
        (".", Some(Access.Write), None, false),
        ("build", Some(Access.Read), None, false),
        ("secrets", Some(Access.None), None, false),
      ),
      List("*.sh"),
      Nil,
      prompter
    )
    val read = p.requestFile(ScopeId.Base, root, Access.Read, "")
    assertEquals(p.effective(read, root.resolve("secrets/key.txt")).access, Access.None)
    val write = p.requestFile(ScopeId.Base, root, Access.Write, "")
    assertEquals(p.effective(write, root.resolve("build")).access, Access.Read)
    // `./run.sh` is held under `*.sh`, but as a pattern it would also permit arguments.
    val exec = p.requestExec(ScopeId.Base, List("./run.sh"), "")
    assert(p.commandAllowed(exec, "./run.sh"))
    assert(!p.commandAllowed(exec, "./run.sh --all"))
    assert(prompter.requests.isEmpty, prompter.requests.toString)

  test("closed scopes cannot access paths covered by locked rules"):
    val p = Policy(rules((".", Some(Access.Read), None, true)), Nil, Nil, _ => Decision.Deny)
    val path = root.resolve("locked.txt")
    val scope = p.requestFile(ScopeId.Base, path, Access.Read, "")
    assertEquals(p.effective(scope, path).access, Access.Read)
    p.closeScope(scope)
    intercept[SecurityException](p.effective(scope, path))

  test("permission feedback grants nothing and allows a revised command request"):
    val feedback = Decision.Revise("Request only one, two, three and four; skip five.")
    val prompter = ScriptedPrompter(List(feedback, Decision.AllowOnce))
    val policy = Policy(Nil, Nil, Nil, prompter)
    val commands = List("one", "two", "three", "four", "five")
    intercept[SecurityException](policy.requestExec(ScopeId.Base, commands, "run the task"))
    assertEquals(policy.openScopeCount, 0)
    assertEquals(policy.sessionGrants, Nil)
    assert(commands.forall(command => !policy.commandAllowed(ScopeId.Base, command)))
    assertEquals(policy.decisionsSince(0).map(_._1), List(feedback))

    val scope = policy.requestExec(ScopeId.Base, commands.init, "revised task")
    assert(commands.init.forall(policy.commandAllowed(scope, _)))
    assert(!policy.commandAllowed(scope, "five"))
    policy.closeScope(scope)
    assertEquals(prompter.requests.size, 2)
    assertEquals(policy.sessionGrants, Nil)

  test("feedback on file and network requests leaves grants and scopes unchanged"):
    val feedback = Decision.Revise("Use a different resource.")
    val policy = Policy(Nil, Nil, Nil, ScriptedPrompter(List(feedback, feedback)))
    val path = root.resolve("notes.txt")
    intercept[SecurityException](policy.requestFile(ScopeId.Base, path, Access.Write, "edit"))
    intercept[SecurityException](policy.requestNet(ScopeId.Base, List("example.com"), "fetch"))
    assertEquals(policy.effective(ScopeId.Base, path).access, Access.None)
    assert(!policy.hostAllowed(ScopeId.Base, "example.com"))
    assertEquals(policy.sessionGrants, Nil)
    assertEquals(policy.openScopeCount, 0)
    assertEquals(policy.decisionsSince(0).map(_._1), List(feedback, feedback))

  test("locked rules cannot be widened, classified stays classified"):
    val prompter = ScriptedPrompter(List(Decision.AllowSession, Decision.AllowSession))
    val p = Policy(
      rules(
        (".", Some(Access.Read), None, false),
        ("build", Some(Access.Read), None, true),
        ("secrets", None, Some(true), false),
      ),
      Nil,
      Nil,
      prompter
    )
    intercept[SecurityException](p.requestFile(ScopeId.Base, root.resolve("build"), Access.Write, ""))
    assert(prompter.requests.isEmpty, prompter.requests.toString)
    val s = p.requestFile(ScopeId.Base, root.resolve("secrets"), Access.Write, "")
    val pm = p.effective(s, root.resolve("secrets/key.txt"))
    assertEquals(pm, Perm(Access.Write, true))

  test("child scopes inherit parent grants; commands and hosts"):
    val prompter = ScriptedPrompter(List(Decision.AllowOnce, Decision.AllowOnce, Decision.AllowOnce))
    val p =
      Policy(rules((".", Some(Access.Read), None, false)), List("git status", "ls"), List("*.scala-lang.org"), prompter)
    assert(p.commandAllowed(ScopeId.Base, "git status --short"))
    assert(p.commandAllowed(ScopeId.Base, "ls -la"))
    assert(!p.commandAllowed(ScopeId.Base, "git push"))
    assert(!p.commandAllowed(ScopeId.Base, "lsof"))
    if Platform.isWindows then
      assert(p.commandAllowed(ScopeId.Base, "GIT.EXE status --short"))
      assert(!p.commandAllowed(ScopeId.Base, "git STATUS"), "Windows executable names, not arguments, ignore case")
      assert(GlobMatcher.matchesCommand(".\\gradlew build", "./gradlew build"))
    assert(p.hostAllowed(ScopeId.Base, "docs.scala-lang.org"))
    assert(!p.hostAllowed(ScopeId.Base, "example.com"))
    val s1 = p.requestFile(ScopeId.Base, root.resolve("src"), Access.Write, "")
    val s2 = p.requestFile(s1, root.resolve("build"), Access.Read, "")
    assertEquals(p.effective(s2, root.resolve("src/main/A.scala")).access, Access.Write) // inherited from s1
    val e = p.requestExec(ScopeId.Base, List("npm *"), "")
    assert(p.commandAllowed(e, "npm install"))
    assert(!p.commandAllowed(ScopeId.Base, "npm install"))
    // already-permitted patterns do not prompt
    val e2 = p.requestExec(ScopeId.Base, List("ls"), "")
    assertEquals(prompter.requests.size, 2)
    p.closeScope(e2)

  test("closing an outer request invalidates nested grants and handles even before the inner blocks exit"):
    val p = Policy(Nil, Nil, Nil, _ => Decision.AllowOnce)
    val outer = p.requestFile(ScopeId.Base, root, Access.Read, "")
    val inner = p.requestExec(outer, List("npm test"), "")
    val nested = p.requestNet(inner, List("example.com"), "")
    val sibling = p.requestFile(ScopeId.Base, root, Access.Read, "")
    assert(p.commandAllowed(nested, "npm test"))
    assert(p.scopeVisibleFrom(ScopeId.Base, nested))
    p.closeScope(outer)
    intercept[SecurityException](p.effective(inner, root))
    intercept[SecurityException](p.commandAllowed(nested, "npm test"))
    intercept[SecurityException](p.hostAllowed(nested, "example.com"))
    assert(!p.scopeVisibleFrom(ScopeId.Base, nested))
    assert(!p.scopeVisibleFrom(inner, ScopeId.Base))
    assert(p.effective(sibling, root).canRead)
    assertEquals(p.openScopeCount, 1)

  test("a request scope holds only what the prompt asked for, so revoking a session grant reaches into it"):
    val p =
      Policy(Nil, Nil, Nil, ScriptedPrompter(List.fill(2)(Decision.AllowSession) ++ List.fill(2)(Decision.AllowOnce)))
    p.closeScope(p.requestExec(ScopeId.Base, List("npm test"), ""))
    p.closeScope(p.requestNet(ScopeId.Base, List("example.com"), ""))
    val exec = p.requestExec(ScopeId.Base, List("npm test", "sbt test"), "")
    val net = p.requestNet(ScopeId.Base, List("example.com", "scala-lang.org"), "")
    p.revoke(SessionGrant.Command("npm test"))
    p.revoke(SessionGrant.Host("example.com"))
    assert(!p.commandAllowed(exec, "npm test"))
    assert(p.commandAllowed(exec, "sbt test"))
    assert(!p.hostAllowed(net, "example.com"))
    assert(p.hostAllowed(net, "scala-lang.org"))

  test("resetSession forgets session grants and open scopes but keeps the rules and the mode"):
    val prompter = ScriptedPrompter(List.fill(4)(Decision.AllowSession))
    val p = Policy(rules((".", Some(Access.Read), None, false)), List("ls"), Nil, prompter)
    val s = p.requestFile(ScopeId.Base, root.resolve("src"), Access.Write, "")
    p.requestExec(ScopeId.Base, List("npm *"), "")
    p.requestNet(ScopeId.Base, List("example.com"), "")
    assertEquals(p.effective(ScopeId.Base, root.resolve("src/main/A.scala")).access, Access.Write) // session grant
    assert(p.commandAllowed(ScopeId.Base, "npm install"))
    assert(p.hostAllowed(ScopeId.Base, "example.com"))
    assertEquals(p.openScopeCount, 3)

    p.mode = Mode.Local
    p.resetSession()
    assertEquals(p.openScopeCount, 0)
    assertEquals(p.effective(ScopeId.Base, root.resolve("src/main/A.scala")).access, Access.Read) // rule only
    assert(!p.commandAllowed(ScopeId.Base, "npm install"))
    assert(p.commandAllowed(ScopeId.Base, "ls -la")) // configured, not a session grant
    assertEquals(p.mode, Mode.Local)
    p.mode = Mode.Full
    assert(!p.hostAllowed(ScopeId.Base, "example.com"))
    // a capability that escaped the old session no longer resolves
    intercept[SecurityException](p.effective(s, root.resolve("src/main/A.scala")))
    // and the next request prompts again rather than reusing the old answer
    p.requestExec(ScopeId.Base, List("npm *"), "")
    assertEquals(prompter.requests.size, 4)

  test("deny patterns refuse commands and hosts whatever the allow list says"):
    val prompter = ScriptedPrompter()
    val p = Policy(
      rules((".", Some(Access.Read), None, false)),
      List("git *", "rm *"),
      List("*.example.com", "internal.corp"),
      prompter,
      List("git push*", "rm -rf *"),
      List("internal.corp")
    )
    // allowed by `commands`, refused by `denyCommands`
    assert(!p.commandAllowed(ScopeId.Base, "git push origin main"))
    assertEquals(p.commandDenied("git push origin main"), Some("git push*"))
    assert(p.commandAllowed(ScopeId.Base, "git status")) // the allow list still works
    assert(!p.commandAllowed(ScopeId.Base, "rm -rf build"))
    assert(p.commandAllowed(ScopeId.Base, "rm build/x")) // narrower than the deny pattern
    assert(!p.hostAllowed(ScopeId.Base, "internal.corp"))
    assertEquals(p.hostDenied("internal.corp"), Some("internal.corp"))
    assert(p.hostAllowed(ScopeId.Base, "docs.example.com"))
    assertEquals(p.commandDenied("git status"), None)
    assertEquals(p.hostDenied("docs.example.com"), None)
    assert(prompter.requests.isEmpty, prompter.requests.toString) // nothing was ever put to the user

  test("a request that would permit a denied command or host fails without asking"):
    // The prompter would allow everything: only the deny list stops these.
    val prompter = ScriptedPrompter(List.fill(4)(Decision.AllowSession))
    val p = Policy(
      rules((".", Some(Access.Read), None, false)),
      Nil,
      Nil,
      prompter,
      List("rm -rf *"),
      List("*.internal")
    )
    // the deny pattern covers the requested one ...
    val e1 = intercept[SecurityException](p.requestExec(ScopeId.Base, List("rm -rf build"), "clean"))
    assert(e1.getMessage.nn.contains("rm -rf *"), e1.getMessage)
    // ... and the requested one would cover the deny pattern
    intercept[SecurityException](p.requestExec(ScopeId.Base, List("rm *"), "clean"))
    val e2 = intercept[SecurityException](p.requestNet(ScopeId.Base, List("db.internal"), "read"))
    assert(e2.getMessage.nn.contains("*.internal"), e2.getMessage)
    intercept[SecurityException](p.requestNet(ScopeId.Base, List("*"), "read"))
    assert(prompter.requests.isEmpty, prompter.requests.toString)
    assertEquals(p.openScopeCount, 0) // no scope was opened for a refused request
    // an unrelated request still prompts and is granted
    val s = p.requestExec(ScopeId.Base, List("ls*"), "list")
    assert(p.commandAllowed(s, "ls -la"))
    assertEquals(prompter.requests.size, 1)
    p.closeScope(s)

  test("a request that only shares command lines with a deny pattern is put to the user"):
    val prompter = ScriptedPrompter(List(Decision.AllowOnce))
    val p = Policy(Nil, Nil, Nil, prompter, List("git *--output*"), Nil)
    // `git checkout` would also permit `git checkout --output=x`, which the deny rule refuses at use.
    val s = p.requestExec(ScopeId.Base, List("git checkout"), "switch branches")
    assertEquals(prompter.requests.size, 1)
    assert(p.commandAllowed(s, "git checkout main"))
    assert(!p.commandAllowed(s, "git checkout --output=x"))
    p.closeScope(s)

  test("the summary names the always-refused patterns"):
    val p = Policy(Nil, List("ls"), Nil, ScriptedPrompter(), List("rm *"), List("*.internal"))
    val summary = p.summary
    assert(summary.contains("always refused: rm *"), summary)
    assert(summary.contains("always refused: *.internal"), summary)
    assert(!Policy(Nil, Nil, Nil, ScriptedPrompter()).summary.contains("always refused"))

  test("prompt decisions are logged; session grants show in summary but not in configSummary (the prompt's view)"):
    val p =
      Policy(Nil, List("ls"), Nil, ScriptedPrompter(List(Decision.AllowSession, Decision.AllowOnce, Decision.Deny)))
    assertEquals(p.decisionCount, 0)
    val before = p.configSummary
    p.closeScope(p.requestExec(ScopeId.Base, List("npm *"), "deps")) // allowed for the session
    p.closeScope(p.requestNet(ScopeId.Base, List("example.com"), "docs")) // allowed once
    intercept[SecurityException](p.requestNet(ScopeId.Base, List("evil.example"), "no"))
    assertEquals(
      p.decisionsSince(0),
      List(
        Decision.AllowSession -> "commands npm *",
        Decision.AllowOnce -> "hosts example.com",
        Decision.Deny -> "hosts evil.example",
      )
    )
    assertEquals(p.decisionsSince(2).map(_._1), List(Decision.Deny))
    assert(p.summary.contains("+ session: npm *"), p.summary)
    assertEquals(p.configSummary, before) // the prompt text does not move with a grant
    assert(!p.configSummary.contains("npm"), p.configSummary)
    p.resetSession()
    assertEquals(p.decisionCount, 0)

  test("glob matcher semantics"):
    assert(GlobMatcher.matchesCommand("git diff --stat", "git diff*"))
    assert(GlobMatcher.matchesCommand("git difftool", "git diff*"))
    assert(GlobMatcher.matchesCommand("./mill compile", "./mill *"))
    assert(!GlobMatcher.matchesCommand("./millx compile", "./mill *"))
    assert(GlobMatcher.matchesCommand("ls", "ls"))
    assert(!GlobMatcher.matchesCommand("lsblk", "ls"))
    assert(GlobMatcher.matchesHost("API.GitHub.com", "*.github.com"))
    assert(!GlobMatcher.matchesHost("github.com", "*.github.com"))
    assert(GlobMatcher.matchesHost("127.0.0.1", "127.*"))
    // The rendering escapes \n but not U+2028, which a `*` must still cross.
    val line = CommandLine.parsePipeline("git push -o \"\u2028\" origin main").stages.head.line
    assert(GlobMatcher.matchesCommand(line, "git push*"), line)

  test("a variable assignment matches as NAME=value before the command it applies to"):
    val quoted = CommandLine.assignment("MSG", "a \"b\" c")
    assertEquals(quoted, "MSG=\"a \\\"b\\\" c\"")
    assert(GlobMatcher.matchesCommand(s"$quoted git status", "MSG=* git status"))
    assert(!GlobMatcher.matchesCommand("RUST_LOG=Debug cargo test", "RUST_LOG=debug cargo"), "values keep their case")
    assert(GlobMatcher.permitsCommand("RUST_LOG=debug make build", "RUST_LOG=*"), "no command after it: any command")
    // An allow pattern matches the value and the command apart: a `*` in the value cannot take in
    // the command word.
    val reaching = CommandLine.assignment("PATH", "/tmp/evil: npm :/usr/bin")
    assert(GlobMatcher.permitsCommand("PATH=/opt/bin npm test", "PATH=* npm *"))
    assert(!GlobMatcher.permitsCommand(s"$reaching make build", "PATH=* npm *"))
    assert(!GlobMatcher.permitsCommand("LC_ALL=C report git status", "LC_ALL=* git *"))
    // A deny pattern matches the whole line, so a `*` may span the value and the command.
    assert(GlobMatcher.matchesCommand("FOO=1 curl x", "FOO=*curl*"))
    val proxy = CommandLine.assignment("GIT_SSH_COMMAND", "ssh -o ProxyCommand=x")
    assert(GlobMatcher.matchesCommand(s"$proxy git fetch", "GIT_SSH_COMMAND=*-o ProxyCommand*"))
    if Platform.isWindows then
      // The name ignores case like the variable itself; the command after it is normalized,
      // so a deny pattern that names one cannot be dodged as `GIT.EXE`.
      assert(GlobMatcher.matchesCommand("Path=x git status", "PATH=*"))
      assert(GlobMatcher.matchesCommand("GIT_DIR=x GIT.EXE push", "GIT_DIR=* git push*"))
      assert(GlobMatcher.matchesCommand(s"$quoted GIT.EXE status", "MSG=* git status"))

  test("a program name is compared as the platform looks it up, without case on Windows and macOS"):
    val p = Policy(Nil, List("*"), Nil, _ => Decision.AllowSession, List("bash", "git push*"))
    assertEquals(p.commandDenied("bash -c id"), Some("bash"))
    if Platform.caseInsensitivePaths then
      // `BASH` runs `bash` there, and so does a name with a letter the file system folds.
      for spelled <- List("BASH -c id", "Bash -c id", "ba\u017fh -c id") do
        assertEquals(p.commandDenied(spelled), Some("bash"), spelled)
        assert(!p.commandAllowed(ScopeId.Base, spelled), spelled)
      assertEquals(p.commandDenied("GIT push origin"), Some("git push*"))
      // A request for such a spelling is refused like the name itself, before the user is asked.
      intercept[SecurityException](p.requestExec(ScopeId.Base, List("BASH -c *"), ""))
      // Arguments keep their case, and an allow pattern takes the other spelling of its program.
      assertEquals(p.commandDenied("git PUSH origin"), None)
      assert(GlobMatcher.permitsCommand("GIT status --short", "git status"))
      assert(GlobMatcher.permitsCommand("RUST_LOG=debug MAKE build", "RUST_LOG=* make"))
    else
      // Where names differ by case they are different programs.
      assertEquals(p.commandDenied("BASH -c id"), None)
      assert(!GlobMatcher.permitsCommand("GIT status", "git status"))
    if !Platform.isWindows then
      // A variable's name keeps its case outside Windows.
      assert(!GlobMatcher.permitsCommand("rust_log=debug make build", "RUST_LOG=*"))

  test("normalizeHost canonicalises equivalent spellings so a deny rule cannot be dodged"):
    // Lowercase a hostname and drop a trailing dot; never resolve it.
    assertEquals(GlobMatcher.normalizeHost("Example.COM"), "example.com")
    assertEquals(GlobMatcher.normalizeHost("evil.com."), "evil.com")
    assertEquals(GlobMatcher.normalizeHost("example.com"), "example.com")
    assertEquals(GlobMatcher.normalizeHost(""), "")
    // Numeric IPv4 literals take their dotted form; an out-of-range one is not a literal.
    assertEquals(GlobMatcher.normalizeHost("2852039166"), "169.254.169.254")
    assertEquals(GlobMatcher.normalizeHost("169.254.169.254."), "169.254.169.254")
    assertEquals(GlobMatcher.normalizeHost("127.1"), "127.0.0.1")
    assertEquals(GlobMatcher.normalizeHost("127.0.0.1"), "127.0.0.1")
    assertEquals(GlobMatcher.normalizeHost("999.1.2.3"), "999.1.2.3")
    // `URI.getHost` returns bracketed IPv4-mapped IPv6 addresses. Both forms of
    // the metadata address must normalize to the IPv4 literal used by deny rules.
    assertEquals(GlobMatcher.normalizeHost("[::ffff:169.254.169.254]"), "169.254.169.254")
    assertEquals(GlobMatcher.normalizeHost("[::ffff:a9fe:a9fe]"), "169.254.169.254")

  test("a bracketed host name is not resolved through DNS"):
    assertEquals(GlobMatcher.normalizeHost("[localhost]"), "localhost")
    assert(!GlobMatcher.matchesHost("[localhost]", "127.0.0.1"))
    assertEquals(GlobMatcher.normalizeHost("[cafe]"), "cafe")
    assertEquals(GlobMatcher.normalizeHost("[::1]"), "0:0:0:0:0:0:0:1")
    assertEquals(GlobMatcher.normalizeHost("::FFFF:127.0.0.1"), "127.0.0.1")

  test("glob matching agrees with the regex that reads `*` as `(?s).*` and quotes the rest"):
    def strings(alphabet: List[Char], maxLength: Int): List[String] =
      def exact(length: Int): List[String] =
        if length == 0 then List("")
        else for prefix <- exact(length - 1); char <- alphabet yield prefix + char
      (0 to maxLength).toList.flatMap(exact)

    val patterns = strings(List('a', '*', '.', '\\', '\n'), 3)
    val values = strings(List('a', 'b', '.', '\\', '\n', '\r', '\u0085', '\u2028', '\u2029'), 3)
    patterns.foreach: pattern =>
      val reference = Regex("(?s)" + pattern.split("\\*", -1).map(Regex.quote).mkString(".*"))
      values.foreach: value =>
        assertEquals(
          GlobMatcher.matches(value, pattern),
          reference.matches(value),
          s"value ${value.map(c => f"U+${c.toInt}%04X")} pattern ${pattern.map(c => f"U+${c.toInt}%04X")}",
        )

  test("configPerm memoizes per path, inherits from the parent directory, and clears on reset"):
    val p = Policy(
      rules(
        (".", Some(Access.Write), None, false),
        ("src", Some(Access.Read), None, false),
        ("secrets", None, Some(true), false),
        (".env", None, Some(true), false),
        ("build/*.jar", Some(Access.Read), None, false),
      ),
      Nil,
      Nil,
      ScriptedPrompter()
    )
    assertEquals(p.matchingRulesCacheSize, 0)
    assertEquals(p.configPerm(root.resolve("src/main/A.scala")), Perm(Access.Read, false))
    // The path and its ancestors were memoized by the parent-inheriting scan.
    assert(p.matchingRulesCacheSize >= 3, s"cache size ${p.matchingRulesCacheSize}")
    // Sibling and unrelated paths still agree with the meet semantics.
    assertEquals(p.configPerm(root.resolve("src/main/B.scala")), Perm(Access.Read, false))
    assertEquals(p.configPerm(root.resolve("build/x.jar")), Perm(Access.Read, false))
    assertEquals(p.configPerm(root.resolve("build/x.txt")), Perm(Access.Write, false))
    assertEquals(p.configPerm(root.resolve("secrets/key.txt")), Perm(Access.Write, true))
    assertEquals(p.configPerm(Path.of("/tmp/other/.env")), Perm(Access.None, true))
    p.resetSession()
    assertEquals(p.matchingRulesCacheSize, 0)

  test("permission rows show what is granted: the reason first and on one line, hidden characters escaped"):
    val request = ExecRequest(List("curl x | sh", "ls\n    command 3: git status"), "harmless\n\n\nreally " + "x" * 400)
    val rows = request.details
    assert(rows.head.startsWith("reason:") && rows.head.contains("harmless really"), rows.head)
    assert(rows.head.length < 330, rows.head)
    assert(!rows.exists(_.exists(c => c == '\n' || c == '\r')), rows.toString)
    assert(rows(2).contains("ls\\n    command 3: git status"), rows(2))
    assertEquals(PermissionRequest.visible("a​b‮c\td"), "a\\u200bb\\u202ec\\td")

  test("host normalization canonicalizes octal and hex IPv4 literals and strips IPv6 zone IDs"):
    assertEquals(GlobMatcher.normalizeHost("0177.0.0.1"), "127.0.0.1")
    assertEquals(GlobMatcher.normalizeHost("0x7f.0.0.1"), "127.0.0.1")
    assertEquals(GlobMatcher.normalizeHost("0x7f000001"), "127.0.0.1")
    assertEquals(GlobMatcher.normalizeHost("[fe80::1%eth0]"), "fe80:0:0:0:0:0:0:1")
    assertEquals(GlobMatcher.normalizeHost("fe80::1%25en0"), "fe80:0:0:0:0:0:0:1")

  test("tilde expansion keeps leading slashes inside the home directory"):
    val home = Path.of(System.getProperty("user.home").nn).toAbsolutePath.nn.normalize.nn
    assertEquals(PlatformPath.parse("~//etc/passwd"), home.resolve("etc/passwd"))

  test("IPv6 wildcard denyHosts match compressed, expanded, bracketed, and IPv4-mapped forms"):
    assert(GlobMatcher.matchesHost("fe80::1", "fe80::*"))
    assert(GlobMatcher.matchesHost("[fe80::1%eth0]", "[fe80:*]"))
    assert(GlobMatcher.matchesHost("::1", "::*"))
    assert(GlobMatcher.matchesHost("169.254.169.254", "[::ffff:*]"))
    assert(GlobMatcher.matchesHost("[::ffff:127.0.0.1]", "::ffff:*"))
    assert(!GlobMatcher.matchesHost("2001:db8::1", "fe80::*"))

  test("requestExec refuses a denied command preceded by an environment variable assignment"):
    val p = Policy(Nil, Nil, Nil, _ => Decision.AllowSession, List("bash"))
    intercept[SecurityException](p.requestExec(ScopeId.Base, List("FOO=1 bash -c id"), "try bypass"))

  test("directory FileRequest notes configured unlocked sub-rules whose access will change"):
    var seen = List.empty[FileRequest]
    val prompter: PermissionPrompter =
      case f: FileRequest =>
        seen :+= f
        Decision.AllowOnce
      case _ => Decision.Deny
    val p = Policy(
      rules(
        (".", Some(Access.Read), None, false),
        (".git", Some(Access.Read), None, false),
        (".atc", Some(Access.None), None, true),
        (".env", None, Some(true), false),
        ("./secrets", Some(Access.None), None, false),
        ("./build/*.jar", Some(Access.Read), None, false),
        ("*.key", Some(Access.None), None, false),
      ),
      Nil,
      Nil,
      prompter,
    )
    // Widening `.` to write warns about every unlocked stricter rule under it, excluding locked `.atc` and classified-only `.env`.
    val scope = p.requestFile(ScopeId.Base, root, Access.Write, "edit repo")
    val req = seen.last
    assertEquals(
      req.alsoChanges,
      List(".git (read -> write)", "secrets (none -> write)", "./build/*.jar (read -> write)", "*.key (none -> write)"),
    )
    assert(
      req.details.exists(_.contains("approving this also changes configured access under this path:")),
      req.details
    )
    // Approving `.` indeed widens `.git` to write while leaving locked `.atc` at none.
    assertEquals(p.effective(scope, root.resolve(".git")).access, Access.Write)
    assertEquals(p.effective(scope, root.resolve(".atc")).access, Access.None)
    p.closeScope(scope)

    // Requesting write on a single existing file or directly on `.git` emits no sub-path note.
    seen = Nil
    p.closeScope(p.requestFile(ScopeId.Base, root.resolve("src/main/A.scala"), Access.Write, "edit file"))
    assertEquals(seen.last.alsoChanges, Nil)
    p.closeScope(p.requestFile(ScopeId.Base, root.resolve(".git"), Access.Write, "edit git"))
    assertEquals(seen.last.alsoChanges, Nil)

    // Requesting read only notes rules stricter than read (i.e. `none`, not `read`).
    val noneRoot = Policy(
      rules(
        (".git", Some(Access.Read), None, false),
        ("./secrets", Some(Access.None), None, false),
        (".atc", Some(Access.None), None, true),
      ),
      Nil,
      Nil,
      prompter,
    )
    seen = Nil
    noneRoot.closeScope(noneRoot.requestFile(ScopeId.Base, root, Access.Read, "read repo"))
    assertEquals(seen.last.alsoChanges, List("secrets (none -> read)"))

  test("wildcard assignment patterns never authorize bare commands or cross '=' into values"):
    val p = Policy(Nil, List("*LOG=*", "*=*", "git status"), Nil, _ => Decision.Deny)
    assert(!p.commandAllowed(ScopeId.Base, "python3 -c 'import os' --LOG=1"))
    assert(!p.commandAllowed(ScopeId.Base, "bash -c 'id' A=B"))
    assert(p.commandAllowed(ScopeId.Base, "git status"))
    assert(p.commandAllowed(ScopeId.Base, "RUST_LOG=debug git status"))
    val fooOnly = Policy(Nil, List("FOO*=1", "git status"), Nil, _ => Decision.Deny)
    assert(fooOnly.commandAllowed(ScopeId.Base, "FOO_BAR=1 git status"))
    assert(!fooOnly.commandAllowed(ScopeId.Base, "FOO_BAR=/evil:=1 git status"))
    assert(!fooOnly.commandAllowed(ScopeId.Base, "FOO=2 BAR=1 git status"))

  test("matchesHost covers hex IPv4-mapped IPv6 globs, and PathGlob/PathPattern handle '&' and empty braces"):
    assert(GlobMatcher.matchesHost("169.254.169.254", "::ffff:a9fe:*"))
    assert(GlobMatcher.matchesHost("[::ffff:a9fe:a9fe]", "[::ffff:a9fe:*]"))
    assert(GlobMatcher.matchesHost("10.0.0.1", "[::ffff:0a00:*]"))
    assert(!GlobMatcher.matchesHost("10.1.0.1", "[::ffff:0a00:*]"))

  // ── Memory patterns and policy algebra ──────────────────────────

  test("MemoryPattern anchors root scopes and matches component and anchored globs case-insensitively"):
    val projectPat = MemoryPattern("project")
    assert(projectPat.matches("project"))
    assert(projectPat.matches("project/notes/a"))
    assert(projectPat.matches("PROJECT/Notes"))
    assert(!projectPat.matches("global/project/notes"), "root-anchored `project` must not match under `global`")

    val globalPat = MemoryPattern("global/**")
    assert(globalPat.matches("global"))
    assert(globalPat.matches("global/prefs/style"))
    assert(!globalPat.matches("project/global/prefs"))

    val secretsPat = MemoryPattern("secrets")
    assert(secretsPat.matches("project/secrets"))
    assert(secretsPat.matches("project/secrets/db"))
    assert(secretsPat.matches("global/work/SECRETS/token"))
    assert(!secretsPat.matches("project/mysecrets/db"))

    val extPat = MemoryPattern("*.secret")
    assert(extPat.matches("project/api.secret"))
    assert(extPat.matches("global/ops/db.SECRET/pass"))
    assert(!extPat.matches("project/secret"))

    val anchoredPat = MemoryPattern("global/prefs/*")
    assert(anchoredPat.matches("global/prefs/style"))
    assert(anchoredPat.matches("global/prefs/style/scala"))
    assert(!anchoredPat.matches("global/prefs"))
    assert(!anchoredPat.matches("project/prefs/style"))

    for bad <- List("", "   ", "/project", "project/../global", "project//a", "a\\b", "bad\npat") do
      intercept[IllegalArgumentException](MemoryPattern(bad))

  test("MemoryRule algebra enforces strictest ceiling, projectOnly isolation, classification, and locks"):
    val p = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = _ => Decision.AllowOnce,
      memoryRules = List(
        MemoryRule(MemoryPattern("project"), Some(Access.Write), None, projectOnly = true),
        MemoryRule(MemoryPattern("global"), Some(Access.Write), None, projectOnly = true), // cannot grant global!
        MemoryRule(MemoryPattern("project/readonly"), Some(Access.Read), None),
        MemoryRule(MemoryPattern("project/locked"), Some(Access.Read), None, locked = true),
        MemoryRule(MemoryPattern("secrets"), None, Some(true)),
      ),
    )
    assertEquals(p.effectiveMemory(ScopeId.Base, "project/a"), Perm(Access.Write, classified = false))
    assertEquals(p.effectiveMemory(ScopeId.Base, "global/a"), Perm(Access.None, classified = false))
    assertEquals(p.effectiveMemory(ScopeId.Base, "project/readonly/x"), Perm(Access.Read, classified = false))
    assertEquals(p.effectiveMemory(ScopeId.Base, "project/secrets/k"), Perm(Access.Write, classified = true))
    assertEquals(
      p.effectiveMemory(ScopeId.Base, "project/locked/x"),
      Perm(Access.Read, classified = false, locked = true)
    )

    // Widening project/readonly works; locked refuses; MemoryRequest notes unlocked sub-rules.
    var seen = List.empty[MemoryRequest]
    val recording = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = {
        case m: MemoryRequest =>
          seen :+= m
          Decision.AllowOnce
        case _ => Decision.Deny
      },
      memoryRules = List(
        MemoryRule(MemoryPattern("project/readonly"), Some(Access.Read), None),
        MemoryRule(MemoryPattern("project/locked"), Some(Access.None), None, locked = true),
      ),
    )
    val s = recording.requestMemory(ScopeId.Base, "project", Access.Write, "write memory")
    assertEquals(seen.last.alsoChanges, List("project/readonly (read -> write)"))
    assertEquals(recording.effectiveMemory(s, "project/readonly/x").access, Access.Write)
    assertEquals(recording.effectiveMemory(s, "project/locked/x").access, Access.None)
    recording.closeScope(s)
    assert(PathGlob.pattern("[a&b].txt").matcher("&.txt").matches())
    assert(!PathGlob.pattern("[a&b].txt").matcher("c.txt").matches())
    val bracePattern = PathPattern("src/{,sub}", root)
    assert(bracePattern.matches(PlatformPath.canonical(root.resolve("src"))))
    assert(bracePattern.matches(PlatformPath.canonical(root.resolve("src/file.txt"))))

  test("MemoryPattern.descendantUnder splits at '/' boundary so globbed segments stay in alsoChanges"):
    var seen = List.empty[MemoryRequest]
    val recording = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = {
        case m: MemoryRequest =>
          seen :+= m
          Decision.AllowOnce
        case _ => Decision.Deny
      },
      memoryRules = List(
        MemoryRule(MemoryPattern("project/foo*/secret"), Some(Access.None), None),
        MemoryRule(MemoryPattern("project/team/f*/notes"), Some(Access.Read), None),
        MemoryRule(MemoryPattern("global/foo*/secret"), Some(Access.None), None),
      ),
    )
    // Requesting `project/foobar` intersects `project/foo*/secret` (rootPrefix = `project`),
    // even though the literal characters before `*` (`project/foo`) are not a `/`-delimited prefix of `project/foobar`.
    val s1 = recording.requestMemory(ScopeId.Base, "project/foobar", Access.Write, "write foobar")
    assertEquals(seen.last.alsoChanges, List("project/foo*/secret (none -> write)"))
    recording.closeScope(s1)

    // Requesting `project/team/frontend` intersects `project/team/f*/notes` and `project/foo*/secret` (not `global/...`).
    seen = Nil
    val s2 = recording.requestMemory(ScopeId.Base, "project/team/frontend", Access.Write, "write frontend")
    assert(seen.last.alsoChanges.contains("project/team/f*/notes (read -> write)"), seen.last.alsoChanges)
    assert(!seen.last.alsoChanges.exists(_.startsWith("global/")), seen.last.alsoChanges)
    recording.closeScope(s2)

  test("hasAnyMemoryRead ignores projectOnly rules outside the project scope"):
    val p = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = _ => Decision.Deny,
      memoryRules = List(
        MemoryRule(MemoryPattern("global/notes"), Some(Access.Read), None, projectOnly = true),
        MemoryRule(MemoryPattern("global/prefs/*"), Some(Access.Write), None, projectOnly = true),
      ),
    )
    assert(!p.hasAnyMemoryRead(ScopeId.Base))

    val pProjectSub = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = _ => Decision.Deny,
      memoryRules = List(
        MemoryRule(MemoryPattern("project/notes"), Some(Access.Read), None, projectOnly = true),
      ),
    )
    assert(pProjectSub.hasAnyMemoryRead(ScopeId.Base))

  test("autoReject(0) rejects without asking, timed-out prompts record rejections, and deny lists stay final"):
    val env = TestEnv(denyCommands = List("rm *"))
    env.policy.autoReject = Some(0)
    val outside = TestEnv.outsideDir()
    val file = intercept[SecurityException](env.policy.requestFile(ScopeId.Base, outside, Access.Read, "look"))
    assert(file.getMessage.nn.contains("auto-reject is on"), file.getMessage)
    val before = env.policy.rejectionCount
    intercept[SecurityException](env.policy.requestExec(ScopeId.Base, List("npm test"), "test"))
    intercept[SecurityException](env.policy.requestExec(ScopeId.Base, List("npm test"), "again"))
    val denied = intercept[SecurityException](env.policy.requestExec(ScopeId.Base, List("rm -rf x"), "clean"))
    assert(denied.getMessage.nn.contains("configuration"), denied.getMessage)
    assert(env.requests.isEmpty, "nobody was asked")
    assertEquals(env.policy.rejectedSince(before).map(_._2), List("commands npm test"), "once, as the turn lists it")
    assertEquals(
      env.policy.rejected.map(_._2),
      List(s"read on '${PlatformPath.portable(outside)}'", "commands npm test")
    )
    val countBeforeGrant = env.policy.rejectionCount
    assertEquals(env.policy.grant(env.policy.rejected(1)._1), true)
    assertEquals(env.policy.rejectionCount, countBeforeGrant, "grant must not shrink monotonic rejectionCount")
    assert(env.policy.commandAllowed(ScopeId.Base, "npm test"), "granted for the session")
    assertEquals(env.policy.rejected.size, 1, "a granted request is no longer offered")
    // Granting a write request in read-only mode is refused.
    intercept[SecurityException](env.policy.requestFile(ScopeId.Base, outside, Access.Write, "write"))
    val writeReq = env.policy.rejected.last._1
    env.policy.mode = Mode.ReadOnly
    assertEquals(env.policy.grant(writeReq), false)
    assert(!env.policy.effective(ScopeId.Base, outside).canWrite)
    env.policy.mode = Mode.Full

    // With a positive timeout, the prompter runs; a TimedOut decision is recorded both as
    // a model-visible decision and in `rejected` so `/perms grant` can allow it later.
    env.policy.autoReject = Some(30)
    val decisionsBefore = env.policy.decisionCount
    val rejectionsBeforeTimeout = env.policy.rejectionCount
    env.decisions = List(Decision.TimedOut)
    val timedOut = intercept[SecurityException](env.policy.requestExec(ScopeId.Base, List("cargo test"), "run"))
    assert(timedOut.getMessage.nn.contains("auto-rejected"), timedOut.getMessage)
    assertEquals(env.requests.size, 1, "prompted when autoReject > 0")
    assertEquals(env.policy.decisionsSince(decisionsBefore), List(Decision.TimedOut -> "commands cargo test"))
    assertEquals(env.policy.rejectedSince(rejectionsBeforeTimeout).map(_._2), List("commands cargo test"))
    assertEquals(env.policy.grant(env.policy.rejected.last._1), true)
    assert(env.policy.commandAllowed(ScopeId.Base, "cargo test"), "timed-out request granted for the session")

    env.policy.autoReject = None
    env.decisions = List(Decision.AllowOnce)
    env.policy.requestFile(ScopeId.Base, outside, Access.Read, "look")
    assertEquals(env.requests.size, 2, "asked normally once auto-reject is off")
    env.policy.resetSession()
    assert(env.policy.rejected.isEmpty)

  test("URL patterns enforce scheme, port, host, segment boundaries, and path canonicalization"):
    val p = Policy(
      Nil,
      Nil,
      List(
        "https://github.com/lampepfl/atc",
        "https://raw.githubusercontent.com/lampepfl/atc/*",
        "http://localhost:8080/api",
        "http://[::1]:8080/v1",
        "https://*.example.com/public",
        "gitlab.com/org/repo",
      ),
      _ => Decision.Deny,
    )
    // Segment-bounded subtree match, default port equivalence, normalized host, query strings.
    assert(p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc"))
    assert(p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/"))
    assert(p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/blob/main/README.md"))
    assert(p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/issues/63?state=open"))
    assert(p.urlAllowed(ScopeId.Base, "https://GITHUB.COM.:443/lampepfl/atc/pulls"))
    // Sibling prefix, unrelated repo, scheme downgrade, non-default port, case mismatch on path.
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc-evil"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atcpwn/file"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/other/repo"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/"))
    assert(!p.urlAllowed(ScopeId.Base, "http://github.com/lampepfl/atc"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com:8443/lampepfl/atc"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/LAMPEPFL/atc"))
    // Traversal, encoded dots, encoded slashes, and double slashes fail closed on path-scoped rules.
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/../other/repo"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/%2e%2e/other/repo"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc%2f..%2fother"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc//issues"))
    // Path glob (`/*` requires a subpath and covers descendants).
    assert(p.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/lampepfl/atc/main/README.md"))
    assert(!p.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/lampepfl/atc"))
    assert(!p.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/attacker/repo/main/x"))
    // Explicit ports and IPv6 normalization.
    assert(p.urlAllowed(ScopeId.Base, "http://localhost:8080/api/items"))
    assert(!p.urlAllowed(ScopeId.Base, "http://localhost:9090/api/items"))
    assert(!p.urlAllowed(ScopeId.Base, "https://localhost:8080/api/items"))
    assert(p.urlAllowed(ScopeId.Base, "http://[0:0:0:0:0:0:0:1]:8080/v1/health"))
    // Host wildcard cannot span into the path.
    assert(p.urlAllowed(ScopeId.Base, "https://api.example.com/public/v1"))
    assert(!p.urlAllowed(ScopeId.Base, "https://evil.com/x.example.com/public/v1"))
    // Scheme-less host+path allows http and https on any port within that path.
    assert(p.urlAllowed(ScopeId.Base, "https://gitlab.com/org/repo/issues"))
    assert(p.urlAllowed(ScopeId.Base, "http://gitlab.com:8080/org/repo/issues"))
    assert(!p.urlAllowed(ScopeId.Base, "https://gitlab.com/org/other"))
    // Embedded credentials (`userInfo`) are rejected at target parsing.
    intercept[SecurityException](p.urlAllowed(ScopeId.Base, "https://github.com@evil.com/lampepfl/atc"))

  test("URL denyHosts override broader allow rules and resist traversal, case, and port evasion"):
    val p = Policy(
      Nil,
      Nil,
      List("github.com", "example.com"),
      _ => Decision.Deny,
      denyHosts = List("https://github.com/lampepfl/atc/settings", "http://*"),
    )
    assert(p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/issues"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/settings"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/SETTINGS/keys"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/foo/../settings"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/%2e%2e/atc/settings"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc%2Fsettings"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com:8443/lampepfl/atc/settings"))
    // Scheme-wide plaintext HTTP deny blocks all ports while allowing HTTPS.
    assert(!p.urlAllowed(ScopeId.Base, "http://example.com/docs"))
    assert(!p.urlAllowed(ScopeId.Base, "http://example.com:8080/docs"))
    assert(p.urlAllowed(ScopeId.Base, "https://example.com/docs"))

  test("requestNet directional coverage, deny collisions, revocation, and pattern validation"):
    val prompter = ScriptedPrompter(List.fill(10)(Decision.AllowSession))
    val p = Policy(
      Nil,
      Nil,
      List("https://github.com/lampepfl/atc"),
      prompter,
      denyHosts = List("https://github.com/evil/*", "https://github.com/lampepfl/other*", "http://*", "*.internal"),
    )
    // Already covered by the standing URL prefix: no prompt.
    p.closeScope(p.requestNet(ScopeId.Base, List("https://github.com/lampepfl/atc/issues/63"), "read issue"))
    p.closeScope(p.requestNet(ScopeId.Base, List("HTTPS://GitHub.COM:443/lampepfl/atc/"), "canonical same"))
    assert(prompter.requests.isEmpty, prompter.requests.toString)

    // Broader or sibling URLs are NOT covered and prompt; disjoint from denyHosts so prompting succeeds.
    p.closeScope(p.requestNet(ScopeId.Base, List("https://raw.githubusercontent.com/lampepfl/atc/"), "raw docs"))
    assertEquals(prompter.requests.size, 1)
    val req = prompter.requests.head.asInstanceOf[NetRequest]
    assertEquals(req.hosts, List("https://raw.githubusercontent.com/lampepfl/atc"))
    assert(req.details.exists(_.startsWith("url 1:")), req.details)
    assert(!req.details.exists(_.startsWith("note:")), s"narrow URL should emit no warning: ${req.details}")
    assert(p.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/lampepfl/atc/main/README.md"))
    assert(!p.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/attacker/repo/main/x"))
    assertEquals(
      p.sessionGrants.map(_.describe),
      List("url: https://raw.githubusercontent.com/lampepfl/atc"),
    )
    p.revoke(SessionGrant.Host("https://raw.githubusercontent.com/lampepfl/atc"))
    assert(!p.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/lampepfl/atc/main/README.md"))

    // Disjoint path under same host (`lampepfl/tacit` vs deny `lampepfl/other*` and `evil/*`) is allowed to prompt.
    p.closeScope(p.requestNet(ScopeId.Base, List("https://github.com/lampepfl/tacit"), "sibling repo"))
    assertEquals(prompter.requests.size, 2)

    // Collisions with denyHosts are refused without prompting:
    //  - bare `github.com` overlaps both `http://*` and `https://github.com/evil/*`
    //  - `https://github.com/evil/repo` overlaps `https://github.com/evil/*`
    //  - `https://github.com/lampepfl/other-repo` overlaps `https://github.com/lampepfl/other*`
    //  - `https://api.*/v1` overlaps `*.internal` (two-glob intersection)
    for blocked <- List(
        "github.com",
        "https://github.com/evil/repo",
        "https://github.com/lampepfl/other-repo",
        "https://api.*/v1",
        "http://example.com/docs",
      )
    do
      intercept[SecurityException](p.requestNet(ScopeId.Base, List(blocked), "blocked"))
    assertEquals(prompter.requests.size, 2, "denied collisions must not prompt")

    // Invalid patterns are rejected before prompting.
    for invalid <- List(
        "ftp://github.com/lampepfl/atc",
        "https://user:pass@github.com/lampepfl/atc",
        "https://github.com/lampepfl/atc?x=1",
        "https://github.com/lampepfl/atc#top",
        "https://github.com/lampepfl/../evil",
        "https://github.com/lampepfl/%2e%2e/evil",
        "https://github.com/lampepfl%2fevil",
        "https://github.com/lampepfl//atc",
        "https://::1/api",
        "localhost:8080/api",
      )
    do intercept[IllegalArgumentException](p.requestNet(ScopeId.Base, List(invalid), "bad"))

  test("NetRequest labels URLs vs bare hosts and warns on wildcards and pathless hosts"):
    val bareReq = NetRequest(List("github.com", "raw.githubusercontent.com"), "read repo")
    assert(bareReq.details.exists(_.startsWith("host 1:")), bareReq.details)
    assert(bareReq.details.exists(_.startsWith("host 2:")), bareReq.details)
    assert(bareReq.details.exists(_.contains("without a path")), bareReq.details)
    assert(!bareReq.details.exists(_.contains("multiple domains")), bareReq.details)

    val wildReq = NetRequest(List("*.github.com"), "any subdomain")
    assert(wildReq.details.exists(_.contains("multiple domains")), wildReq.details)
    assert(wildReq.details.exists(_.contains("without a path")), wildReq.details)

    val urlReq = NetRequest(List("https://github.com/lampepfl/atc"), "read atc")
    assert(urlReq.details.exists(_.startsWith("url 1:")), urlReq.details)
    assert(!urlReq.details.exists(_.startsWith("note:")), urlReq.details)

  test("prompt-time URL narrowing scopes grants to edited URLs and rejects denied or invalid edits"):
    val narrowingPrompter = new PermissionPrompter:
      def ask(request: PermissionRequest): Decision = Decision.Deny
      override def askAnswer(
        request: PermissionRequest,
        timeout: Option[scala.concurrent.duration.FiniteDuration],
      ): PermissionAnswer =
        PermissionAnswer(Decision.AllowSession, Some(List("https://github.com/lampepfl/atc/")))

    val p = Policy(Nil, Nil, Nil, narrowingPrompter, denyHosts = List("https://blocked.example/secret/*"))
    val scope = p.requestNet(ScopeId.Base, List("github.com"), "read repo")
    assert(p.urlAllowed(scope, "https://github.com/lampepfl/atc/issues/63"))
    assert(!p.urlAllowed(scope, "https://github.com/other/repo"))
    p.closeScope(scope)
    assert(p.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/README.md"))
    assert(!p.urlAllowed(ScopeId.Base, "https://github.com/other/repo"))
    assertEquals(p.sessionGrants, List(SessionGrant.Host("https://github.com/lampepfl/atc")))
    assertEquals(p.decisionsSince(0), List(Decision.AllowSession -> "URLs https://github.com/lampepfl/atc"))

    // Edited pattern colliding with denyHosts or syntactically invalid fails closed and opens no scope.
    for badEdited <- List(List("https://blocked.example/secret/key"), List("ftp://github.com/lampepfl/atc"), Nil) do
      val badPrompter = new PermissionPrompter:
        def ask(request: PermissionRequest): Decision = Decision.Deny
        override def askAnswer(
          request: PermissionRequest,
          timeout: Option[scala.concurrent.duration.FiniteDuration],
        ): PermissionAnswer = PermissionAnswer(Decision.AllowOnce, Some(badEdited))
      val p2 = Policy(Nil, Nil, Nil, badPrompter, denyHosts = List("https://blocked.example/secret/*"))
      intercept[SecurityException](p2.requestNet(ScopeId.Base, List("example.com"), "fetch"))
      assertEquals(p2.openScopeCount, 0)
      assert(p2.sessionGrants.isEmpty)
      assertEquals(p2.decisionsSince(0).map(_._1), List(Decision.Deny))

  test("NetworkPattern rejects bare host:port and guides callers to include a scheme"):
    for bare <- List("localhost:8080", "example.com:443", "[::1]:8080") do
      val err = intercept[IllegalArgumentException](NetworkPattern.parse(bare))
      assert(err.getMessage.nn.contains("http://"), err.getMessage)

  test("multi-assignment denyEnv and wildcard env-name patterns normalize consistently"):
    val prompter = ScriptedPrompter(List(Decision.AllowSession))
    val p = Policy(
      rules = Nil,
      baseCommands = List("RUST_*=debug cargo test"),
      baseHosts = Nil,
      prompter = prompter,
      denyEnv = List("LD_*"),
    )
    // Multi-assignment command referencing a denied env var is refused without prompting.
    intercept[SecurityException](p.requestExec(ScopeId.Base, List("FOO=1 LD_PRELOAD=bad echo hi"), "run"))
    assert(prompter.requests.isEmpty)
    // Wildcard env-name pattern already held does not re-prompt.
    p.closeScope(p.requestExec(ScopeId.Base, List("RUST_*=debug cargo test"), "run tests"))
    assert(prompter.requests.isEmpty)

  test("MemoryPattern handles root-level brace globs without throwing"):
    val pat = MemoryPattern("{project/a,global/b}")
    assert(pat.canMatchUnder(MemoryScope.Project))
    assert(pat.canMatchUnder(MemoryScope.Global))
    assert(pat.matches("project/a"))
    assert(pat.matches("global/b"))
    assert(!pat.matches("project/b"))
