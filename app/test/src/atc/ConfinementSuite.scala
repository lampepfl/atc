package atc

import atc.confine.{Bubblewrap, CommandSandbox, SandboxPlan, Seatbelt}
import atc.confine.SandboxPlan.{Level, Restriction, Target}
import atc.lib.{Exec, FileSystem}
import atc.perms.*
import atc.platform.{Platform, PlatformPath}

import com.sun.net.httpserver.HttpServer

import java.net.{InetAddress, InetSocketAddress}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class ConfinementSuite extends munit.FunSuite:
  private val home = PlatformPath.canonical(PlatformPath.userHome)
  private def cache = TestEnv.tempDir("atc-sandbox-cache").toRealPath().nn

  private def plan(env: TestEnv, network: Boolean = false, scope: ScopeId = ScopeId.Base, mayWrite: Boolean = true)
    : SandboxPlan =
    SandboxPlan(env.policy, scope, env.root, home, network, mayWrite, Option.when(mayWrite)(cache))

  private val secretsAndGit: Path => List[FileRule] = root =>
    TestEnv.withSecrets(root) ++ List(
      FileRule(PathPattern(".git", root), Some(Access.Read), None),
      FileRule(PathPattern("./private", root), Some(Access.None), None, locked = true),
    )

  // ── the plan ─────────────────────────────────────────────────────

  test("the plan turns granting rules into roots and narrowing rules into restrictions"):
    val env = TestEnv(mkRules = secretsAndGit)
    val p = plan(env)
    assertEquals(p.writable, List(env.root))
    val restrictions = p.restrictions.toSet
    assert(restrictions.contains(Restriction(Level.Secret, Target.Component("secrets"))))
    assert(restrictions.contains(Restriction(Level.Secret, Target.Component(".env"))))
    assert(restrictions.contains(Restriction(Level.ReadOnly, Target.Exact(env.root.resolve(".git").nn))))
    assert(restrictions.contains(Restriction(Level.Hidden, Target.Exact(env.root.resolve("private").nn))))
    assert(restrictions.contains(Restriction(Level.ReadOnly, Target.Exact(env.root.resolve(".vscode").nn))))
    assert(restrictions.contains(Restriction(Level.Hidden, Target.Exact(home.resolve(".ssh").nn))))
    assert(!p.network)

  test("service data under system directories is hidden unless a policy root lies inside it"):
    assume(!Platform.isWindows, "Unix package managers' directories")
    val env = TestEnv()
    val homebrewVar = Path.of("/opt/homebrew/var").nn
    assert(plan(env).restrictions.contains(Restriction(Level.Hidden, Target.Exact(homebrewVar))))
    val inside = TestEnv(mkRules =
      root =>
        TestEnv.defaultRules(root) :+ FileRule(PathPattern("/opt/homebrew/var/db", root), Some(Access.Read), None)
    )
    assert(!plan(inside).restrictions.exists(_.target == Target.Exact(homebrewVar)))

  test("a writable .git keeps only its hooks and configuration read-only"):
    val env = TestEnv()
    val restrictions = plan(env).restrictions.toSet
    val git = env.root.resolve(".git").nn
    assert(restrictions.contains(Restriction(Level.ReadOnly, Target.Exact(git.resolve("hooks").nn))))
    assert(restrictions.contains(Restriction(Level.ReadOnly, Target.Exact(git.resolve("config").nn))))
    assert(!restrictions.contains(Restriction(Level.ReadOnly, Target.Exact(git))))

  test("bubblewrap finds the anchored glob protecting a submodule's git configuration"):
    val env = TestEnv()
    env.file(".git/modules/sub/config", "x")
    env.file(".git/modules/sub/hooks/pre-commit", "x")
    val masks = Bubblewrap.masks(plan(env)).toSet
    assert(masks.contains((Level.ReadOnly, env.root.resolve(".git/modules/sub/config").nn)), masks.toString)
    assert(masks.contains((Level.ReadOnly, env.root.resolve(".git/modules/sub/hooks").nn)), masks.toString)

  test("only a command that may write keeps a cache, and only outside isolate mode does it write tool locks"):
    val env = TestEnv()
    assert(plan(env).cache.isDefined && plan(env).locks.nonEmpty)
    assertEquals(plan(env, mayWrite = false).cache, None)
    assertEquals(plan(env, mayWrite = false).locks, Nil)
    env.policy.copyRoot = Some(env.root)
    assertEquals(plan(env).locks, Nil)
    val tmp = TestEnv.tempDir("atc-profile")
    assert(Seatbelt.profile(plan(env), tmp, None).contains("ipc-posix-shm"))
    assert(!Seatbelt.profile(plan(env, mayWrite = false), tmp, None).contains("ipc-posix-shm"))

  test("a grant of the command's scope adds a root, and the mode decides the network"):
    val env = TestEnv()
    val outside = TestEnv.outsideDir()
    env.decisions = List(Decision.AllowOnce)
    val scope = env.policy.requestFile(ScopeId.Base, outside, Access.Write, "test")
    assert(plan(env, scope = scope).writable.contains(outside))
    assert(!plan(env).writable.contains(outside), "the base scope does not see the block's grant")
    assert(plan(env, network = true).network)

  test("toolchain directories never include the home directory or a directory above it"):
    val bundle = SandboxPlan.toolchain(home, readOnly = false, Option(System.getenv("PATH")).getOrElse(""))
    assert(bundle.forall(p => !home.startsWith(p)), bundle.toString)

  // ── rendering ───────────────────────────────────────────────────

  test("globs become regular expressions that match whole names"):
    val pem = Seatbelt.globRegex("*.pem")
    val letters = if Platform.caseInsensitivePaths then "[pP][eE][mM]" else "pem"
    assertEquals(pem, s"[^/]*\\.$letters")
    assertEquals(
      Seatbelt.globRegex("{a,b}/**/x?"),
      if Platform.caseInsensitivePaths then "([aA]|[bB])/(.*/)?[xX][^/]" else "(a|b)/(.*/)?x[^/]"
    )
    assertEquals(Seatbelt.globRegex("[!a]"), "[^/a]")
    assertEquals(Seatbelt.globRegex("foo**/bar"), "foo.*/bar")

  test("seatbelt profile has no dependency-dir bypass, empty-roots allow, or unrestricted process/prefs access"):
    val env = TestEnv(mkRules = secretsAndGit)
    val tmp = TestEnv.tempDir("atc-seatbelt-sec")
    val p = plan(env)
    val profile = Seatbelt.profile(p, tmp, None)
    assert(!profile.contains("node_modules"), "no DependencyDirs bypass in Seatbelt profile")
    assert(!profile.contains("user-preference-read"), "no unrestricted user-preference-read")
    assert(!profile.contains("(allow process-info*)"), "process-info* must be scoped to same-sandbox")
    assert(profile.contains("(allow process-info* (target same-sandbox))"), profile)
    // Ancestors of Hidden, Secret, ReadOnly, and Anchored restrictions inside writable roots get unlink/rename guards.
    val writableGitEnv = TestEnv()
    val writableGitProfile = Seatbelt.profile(plan(writableGitEnv), tmp, None)
    val gitDir = writableGitEnv.root.resolve(".git").nn
    assert(writableGitProfile.contains(s"""(deny file-write-unlink (literal "$gitDir"))"""), writableGitProfile)
    val secretSub = env.root.resolve("nested/secret").nn
    val withNested = p.copy(restrictions = p.restrictions :+ Restriction(Level.Secret, Target.Exact(secretSub)))
    val nestedProfile = Seatbelt.profile(withNested, tmp, None)
    assert(nestedProfile.contains(s"""(deny file-write-unlink (literal "${secretSub.getParent}"))"""), nestedProfile)
    // Empty policyRoots must never emit a filterless allow or deny rule.
    val emptyRoots = p.copy(readable = Nil, writable = Nil)
    val emptyProfile = Seatbelt.profile(emptyRoots, tmp, None)
    assert(!emptyProfile.contains("(allow file-read-data )"), emptyProfile)
    assert(!emptyProfile.contains("(deny file-read-data file-write* )"), emptyProfile)

  test("bubblewrap masks symlinks safely and keeps writable toolchain subdirs writable"):
    assume(!Platform.isWindows, "Unix symlinks")
    val root = TestEnv.tempDir("atc-bwrap-mask").toRealPath().nn
    val realDir = Files.createDirectories(root.resolve("real-dir")).nn
    val realFile = Files.writeString(root.resolve("real-file"), "x").nn
    val dirLink = root.resolve("dir-link").nn
    val fileLink = root.resolve("file-link").nn
    val brokenLink = root.resolve("broken-link").nn
    assume(TestEnv.trySymbolicLink(dirLink, realDir), "symlinks unavailable")
    Files.createSymbolicLink(fileLink, realFile)
    Files.createSymbolicLink(brokenLink, root.resolve("does-not-exist"))
    assertEquals(
      Bubblewrap.mask(Level.Secret, dirLink, dirLink),
      List("--tmpfs", dirLink.toString, "--remount-ro", dirLink.toString)
    )
    assertEquals(Bubblewrap.mask(Level.Secret, fileLink, fileLink), List("--ro-bind", "/dev/null", fileLink.toString))
    assertEquals(Bubblewrap.mask(Level.Secret, brokenLink, brokenLink), Nil)
    val venvBin = Files.createDirectories(root.resolve(".venv/bin")).nn
    val env = TestEnv(at = Some(root))
    val p = plan(env).copy(toolchain = List(venvBin))
    val args = Bubblewrap.prefix(p, None)
    assert(!args.sliding(3).exists(_ == List("--ro-bind", venvBin.toString, venvBin.toString)), args.toString)

  test("worktree .git file stays read-only, home startup files stay protected, and read-only omits ~/.config/git"):
    val env = TestEnv()
    env.file(".git", "gitdir: ../main/.git/worktrees/wt\n")
    val worktreePlan = plan(env)
    assert(worktreePlan.restrictions.contains(Restriction(Level.ReadOnly, Target.Exact(env.root.resolve(".git").nn))))
    val fakeHome = TestEnv.tempDir("atc-plan-home").toRealPath().nn
    val gitConfigDir = Files.createDirectories(fakeHome.resolve(".config/git")).nn
    assert(SandboxPlan.toolchain(fakeHome, readOnly = false, "").contains(gitConfigDir))
    assert(!SandboxPlan.toolchain(fakeHome, readOnly = true, "").contains(gitConfigDir))
    // Quoted and invalid PATH entries do not crash toolchain discovery.
    val validTool = Files.createDirectories(fakeHome.resolve(".cargo/bin")).nn
    val weirdPath = List(s"\"$validTool\"", "\u0000invalid").mkString(Platform.pathListSeparator)
    assert(SandboxPlan.toolchain(fakeHome, readOnly = true, weirdPath).contains(fakeHome.resolve(".cargo").nn))
    // HomeStartup entries under a writable `~/.config` stay protected.
    val configDir = Files.createDirectories(fakeHome.resolve(".config")).nn
    val homeEnv = TestEnv(mkRules =
      root =>
        TestEnv.defaultRules(root) :+ FileRule(PathPattern(configDir.toString, root), Some(Access.Write), None)
    )
    val homePlan = SandboxPlan(homeEnv.policy, ScopeId.Base, homeEnv.root, fakeHome, false, true, None)
    assert(homePlan.restrictions.contains(Restriction(
      Level.ReadOnly,
      Target.Exact(fakeHome.resolve(".config/fish").nn)
    )))
    assert(homePlan.restrictions.contains(Restriction(
      Level.ReadOnly,
      Target.Exact(fakeHome.resolve(".config/git").nn)
    )))

  test("CommandSandbox.configure strips agent vars and offline proxy vars"):
    val stage = ProcessBuilder("true")
    stage.environment().nn.put("SSH_AUTH_SOCK", "/tmp/ssh.sock")
    stage.environment().nn.put("KUBECONFIG", "/tmp/kube")
    stage.environment().nn.put("HTTP_PROXY", "http://127.0.0.1:9999")
    stage.environment().nn.put("https_proxy", "http://127.0.0.1:9999")
    val spaceCache = TestEnv.tempDir("atc-cache with spaces")
    CommandSandbox.configure(stage, Nil, "/tmp", spaceCache, proxy = None, readOnly = false)
    val env = stage.environment().nn
    assert(!env.containsKey("SSH_AUTH_SOCK") && !env.containsKey("KUBECONFIG"))
    assert(!env.containsKey("HTTP_PROXY") && !env.containsKey("https_proxy"))
    assert(env.get("SBT_OPTS").nn.contains("\"-Dsbt.global.staging="), env.get("SBT_OPTS"))

  test("bubblewrap masks classified files in dependencies and in read-only subtrees"):
    val env = TestEnv(mkRules = secretsAndGit)
    env.file("a/.env", "x")
    env.file("node_modules/pkg/.env", "x")
    val masks = Bubblewrap.masks(plan(env)).map(_._2).toSet
    assert(masks.contains(env.root.resolve("a/.env").nn))
    assert(masks.contains(env.root.resolve("node_modules/pkg/.env").nn))

  test("a read-only bind cannot expose a more restricted path"):
    val env = TestEnv(mkRules = secretsAndGit)
    env.file("secrets/key", "private")
    env.file("same", "private")
    val p = plan(env)
    val key = env.root.resolve("secrets/key").nn
    val same = env.root.resolve("same").nn
    val masks = Bubblewrap.masks(p.copy(restrictions =
      p.restrictions ++ List(
        Restriction(Level.ReadOnly, Target.Exact(key)),
        Restriction(Level.Secret, Target.Exact(same)),
        Restriction(Level.ReadOnly, Target.Exact(same))
      )
    ))
    assert(!masks.exists(_._2 == key))
    assertEquals(masks.filter(_._2 == same), List(Level.Secret -> same))

  test("a required sandbox that is unavailable refuses commands"):
    val env = TestEnv(commands = List("sh"), commandSandbox = CommandSandbox.Refusing("it is not available"))
    import env.given
    val error = intercept[SecurityException](env.host.exec("sh", List("-c", "true")))
    assert(error.getMessage.nn.contains("required"))

  // ── running commands ────────────────────────────────────────────

  // These execution fixtures use Unix programs. Windows has native PowerShell
  // enforcement checks in WindowsMxcSuite, while the plan tests above are portable.
  private lazy val sandbox: CommandSandbox =
    if Platform.isWindows then CommandSandbox.Unconfined("Unix command fixtures") else CommandSandbox.detect("auto")

  /** A host whose commands run in the platform's sandbox; skips when there is none. */
  private def confined(mode: Mode = Mode.Local): TestEnv =
    assume(sandbox.confined, s"no command sandbox here: ${sandbox.describe}")
    val env = TestEnv(mkRules = secretsAndGit, commands = List("sh"), commandSandbox = sandbox)
    env.policy.mode = mode
    env

  private def sh(env: TestEnv, script: String): lib.ProcessResult =
    import env.given
    env.host.exec("sh", List("-c", script))

  /** `sh -c script` through `execReadOnly`. */
  private def shReadOnly(env: TestEnv, script: String): lib.ProcessResult =
    import env.given
    env.host.execReadOnly("sh", List("-c", script))

  /** `sh -c script` inside `withNetwork`. */
  private def shNetwork(env: TestEnv, script: String): lib.ProcessResult =
    import env.given
    env.host.withNetwork(env.host.exec("sh", List("-c", script)))

  test("a read-only plan keeps the policy's writable roots readable only"):
    val env = TestEnv()
    val p = plan(env, mayWrite = false)
    assertEquals(p.writable, Nil)
    assert(p.readable.contains(env.root))

  test("a read-only command reads the project, writes only its temporary directory, and works in read-only mode"):
    val env = confined(Mode.ReadOnly)
    env.file("open.txt", "open")
    assertEquals(shReadOnly(env, "cat open.txt").stdout, "open")
    assertEquals(shReadOnly(env, "echo t > \"$TMPDIR/t\" && cat \"$TMPDIR/t\"").stdout, "t\n")
    assertNotEquals(shReadOnly(env, "echo x > made.txt").exitCode, 0)
    assert(!env.existsOnDisk("made.txt"))
    import env.given
    intercept[IllegalArgumentException](env.host.execReadOnly("sh -c true > out.txt"))

  test("a read-only command runs any program without asking, and the deny list still refuses"):
    assume(sandbox.confined, s"no command sandbox here: ${sandbox.describe}")
    val env = TestEnv(mkRules = secretsAndGit, commands = Nil, denyCommands = List("rm *"), commandSandbox = sandbox)
    env.policy.mode = Mode.Full
    env.file("open.txt", "open")
    import env.given
    assertEquals(env.host.execReadOnly("cat open.txt").stdout, "open")
    val denied = intercept[SecurityException](env.host.execReadOnly("rm -rf open.txt"))
    assert(denied.getMessage.nn.contains("denyCommands"), denied.getMessage)
    val writing = intercept[SecurityException](env.host.exec("cat open.txt"))
    assert(writing.getMessage.nn.contains("no permitted pattern"), writing.getMessage)
    val networked = intercept[SecurityException](env.host.withNetwork(env.host.execReadOnly("cat open.txt")))
    assert(networked.getMessage.nn.contains("no permitted pattern"), networked.getMessage)
    assert(env.requests.isEmpty, "nobody was asked")

  test("a read-only command gets no git user configuration and no personal PATH directories"):
    val env = TestEnv()
    val hidden = (level: Level, name: String) => Restriction(level, Target.Exact(home.resolve(name).nn))
    val readOnly = plan(env, mayWrite = false).restrictions.toSet
    val writing = plan(env).restrictions.toSet
    for name <- SandboxPlan.GitConfig do
      assert(readOnly.contains(hidden(Level.Hidden, name)), name)
      assert(!writing.contains(hidden(Level.Hidden, name)), name)
    assert(writing.contains(hidden(Level.Hidden, ".config/git/credentials")))
    val fakeHome = TestEnv.tempDir("atc-home").toRealPath().nn
    val personal = Files.createDirectories(fakeHome.resolve("bin")).nn
    val lean = Files.createDirectories(fakeHome.resolve(".elan/bin")).nn
    val path = List(personal, lean).mkString(java.io.File.pathSeparator)
    val strict = SandboxPlan.toolchain(fakeHome, readOnly = true, path)
    assert(strict.contains(fakeHome.resolve(".elan").nn) && !strict.contains(personal), strict.toString)
    assert(SandboxPlan.toolchain(fakeHome, readOnly = false, path).contains(personal))
    val confinedEnv = confined(Mode.ReadOnly)
    assertEquals(shReadOnly(confinedEnv, "echo \"$GIT_CONFIG_GLOBAL\"").stdout.trim, "/dev/null")

  test("a command in a classified block reads classified files, writes nothing and asks for nothing"):
    assume(sandbox.confined, s"no command sandbox here: ${sandbox.describe}")
    val env = TestEnv(mkRules = secretsAndGit, commands = Nil, commandSandbox = sandbox)
    env.policy.mode = Mode.Full
    env.file("secrets/key", "the-secret")
    import env.given
    def block[T](op: (Exec, FileSystem) ?=> T) =
      env.host.classified(using summon[FileSystem], summon[Exec])((_: lib.Sealed, f: FileSystem, e: Exec) ?=>
        op(using e, f)
      )
    assertEquals(TestEnv.reveal(block(env.host.exec("cat secrets/key").stdout)), "the-secret")
    block(env.host.exec("sh -c 'echo x > made.txt'"))
    assert(!env.existsOnDisk("made.txt"), "a sealed command writes only its temporary directory")
    assert(host.ClassifiedImpl.unwrap(block(env.host.spawn("cat"))).isFailure, "no process may outlive the block")
    assert(host.ClassifiedImpl.unwrap(block(env.host.exec("cat secrets/key > out.txt"))).isFailure)
    assert(env.requests.isEmpty, "nobody was asked")

  test("on macOS a command in a classified block does not run beside a spawned process"):
    assume(Platform.isMac && sandbox.confined, s"Seatbelt: ${sandbox.describe}")
    val env = TestEnv(mkRules = secretsAndGit, commands = List("cat"), commandSandbox = sandbox)
    env.policy.mode = Mode.Full
    env.file("secrets/key", "the-secret")
    import env.given
    def block[T](op: (Exec, FileSystem) ?=> T) =
      env.host.classified(using summon[FileSystem], summon[Exec])((_: lib.Sealed, f: FileSystem, e: Exec) ?=>
        op(using e, f)
      )
    val watcher = env.host.spawn("cat")
    try assert(host.ClassifiedImpl.unwrap(block(env.host.execReadOnly("cat secrets/key"))).isFailure)
    finally watcher.kill()
    assertEquals(TestEnv.reveal(block(env.host.execReadOnly("cat secrets/key").stdout)), "the-secret")

  test("in isolate mode a Linux command starts at the project's path and sees the copy there"):
    assume(!Platform.isMac && sandbox.confined, s"bubblewrap: ${sandbox.describe}")
    val project = TestEnv.tempDir("atc-mirror-project").toRealPath().nn
    Files.writeString(project.resolve("f.txt"), "project")
    val copy = TestEnv.tempDir("atc-mirror-copy").toRealPath().nn
    val env = TestEnv(
      mkRules = secretsAndGit,
      commands = List("sh"),
      commandSandbox = CommandSandbox.detect("auto", Some((copy, project))),
      at = Some(copy),
    )
    env.file("f.txt", "copy\n")
    env.file("secrets/key", "the-secret")
    env.dir(".git/hooks")
    val result = sh(env, s"pwd; cat f.txt; cat ${project}/f.txt; echo made > ${project}/new.txt")
    assertEquals(result.stdout.linesIterator.toList, List(project.toString, "copy", "copy"), result.toString)
    assertEquals(env.contents("new.txt"), "made\n")
    assert(!Files.exists(project.resolve("new.txt")), "the project is untouched")
    val masked = sh(env, s"cat ${project}/secrets/key; echo x > ${project}/.git/hooks/pre-commit")
    assert(!masked.stdout.contains("the-secret"), masked.toString)
    assert(!env.existsOnDisk(".git/hooks/pre-commit"), "the copy's restrictions hold at the project's path")

  test("a subdirectory grant does not mount the rest of the isolated copy"):
    assume(!Platform.isMac && sandbox.confined, "requires bubblewrap")
    val project = TestEnv.tempDir("atc-mirror-project").toRealPath().nn
    val copy = TestEnv.tempDir("atc-mirror-copy").toRealPath().nn
    val env = TestEnv(
      mkRules = root => List(FileRule(PathPattern("./public", root), Some(Access.Read), None)),
      commandSandbox = CommandSandbox.detect("auto", Some((copy, project))),
      at = Some(copy),
    )
    env.file("public/visible", "ok")
    env.file("private", "private")
    import env.given
    val result = env.host.execReadOnly(
      "sh",
      List("-c", s"cat visible; cat $project/private"),
      lib.ExecOptions(workingDir = "public")
    )
    assertEquals(result.stdout, "ok")
    assertNotEquals(result.exitCode, 0)

  test("in isolate mode a confined command runs any program, writes the copy and its .git, and nothing outside"):
    assume(sandbox.confined, s"no command sandbox here: ${sandbox.describe}")
    val outside = TestEnv.outsideDir()
    val env = TestEnv(
      mkRules = root => secretsAndGit(root) :+ FileRule(PathPattern(outside.toString, root), Some(Access.Write), None),
      commands = Nil,
      commandSandbox = sandbox,
    )
    env.policy.mode = Mode.Isolate
    env.policy.copyRoot = Some(env.root)
    env.dir(".git/hooks")
    sh(
      env,
      s"echo made > made.txt; echo o > ${outside}/new.txt; echo head > .git/HEAD2; echo x > .git/hooks/pre-commit"
    )
    assertEquals(env.contents("made.txt"), "made\n")
    assertEquals(env.contents(".git/HEAD2"), "head\n", "the copy's .git is writable")
    assert(!env.existsOnDisk(".git/hooks/pre-commit"), "its hooks are not")
    assert(!Files.exists(outside.resolve("new.txt")), "nothing outside the copy is written")
    assert(env.requests.isEmpty, "nobody was asked")

  test("a command that may not write keeps its caches in its temporary directory, and in isolate mode beside the copy"):
    val readOnly = confined(Mode.ReadOnly)
    val lines = shReadOnly(readOnly, "echo \"$UV_CACHE_DIR\"; echo \"$TMPDIR\"").stdout.linesIterator.toList
    assert(lines.head.startsWith(lines(1)), lines.toString)
    val isolated = confined(Mode.Isolate)
    isolated.policy.copyRoot = Some(isolated.root)
    val uv = sh(isolated, "echo \"$UV_CACHE_DIR\"").stdout.trim
    assert(uv.startsWith(s"${isolated.root}.cache/"), uv)

  test("a command's background children end with it"):
    val env = confined()
    val result = sh(env, "(sleep 1; echo late > late.txt) & echo started")
    assertEquals(result.stdout, "started\n")
    assertEquals(result.stderr, "", "the wrapper's own messages stay out of the output")
    Thread.sleep(2000)
    assert(!env.existsOnDisk("late.txt"))
    assertEquals(sh(env, "exit 3").exitCode, 3)

  test("isolate mode refuses unconfined commands even with an allowed pattern"):
    val env = TestEnv(commands = List("*"))
    env.policy.mode = Mode.Isolate
    env.policy.copyRoot = Some(env.root)
    val refused = intercept[SecurityException](sh(env, "true"))
    assert(refused.getMessage.nn.contains("requires a confined project copy"), refused.getMessage)

  test("a confined command writes in the project and nowhere else"):
    val env = confined()
    val outside = TestEnv.outsideDir()
    assertEquals(sh(env, "echo inside > made.txt").exitCode, 0)
    assertEquals(env.contents("made.txt"), "inside\n")
    assertNotEquals(sh(env, s"echo x > '${outside.resolve("o.txt")}'").exitCode, 0)
    assertEquals(Files.readString(outside.resolve("o.txt")), "outside")

  test("a confined command reads neither classified nor hidden files"):
    val env = confined()
    env.file("secrets/key", "secret")
    env.file("sub/.env", "TOKEN=1")
    env.file("private/p.txt", "private")
    env.file("open.txt", "open")
    assertEquals(sh(env, "cat open.txt").stdout, "open")
    for path <- List("secrets/key", "sub/.env", "private/p.txt") do
      val result = sh(env, s"cat $path")
      assertNotEquals(result.exitCode, 0, path)
      assert(!result.stdout.contains("secret") && !result.stdout.contains("TOKEN"), path)

  test("a confined command uses the terminals it opens and no other terminal"):
    val env = confined()
    assume(Platform.isMac && Files.isExecutable(Path.of("/usr/bin/script")), "BSD script on macOS")
    // A terminal opened outside the sandbox, as another tab of the user would be.
    val ttyFile = TestEnv.tempDir("atc-tty").resolve("tty.txt").nn
    Files.writeString(ttyFile, "")
    val outside = ProcessBuilder("/usr/bin/script", "-q", "/dev/null", "/bin/sh", "-c", s"tty > '$ttyFile'; sleep 20")
      .redirectInput(ProcessBuilder.Redirect.from(java.io.File("/dev/null"))).start().nn
    try
      var tty = ""
      val deadline = System.nanoTime() + 10_000_000_000L
      while tty.isEmpty && System.nanoTime() < deadline do
        tty = Files.readString(ttyFile).nn.trim
        if tty.isEmpty then Thread.sleep(50)
      assert(tty.startsWith("/dev/ttys"), s"no terminal from script: '$tty'")
      assertEquals(sh(env, s"exec 3<> $tty && echo opened || echo refused").stdout.trim, "refused")
      assertEquals(sh(env, "exec 3<> /dev/tty && echo opened || echo refused").stdout.trim, "refused")
      assert(sh(env, "/usr/bin/script -q /dev/null /bin/echo on-its-own-terminal < /dev/null").stdout
        .contains("on-its-own-terminal"))
    finally outside.destroyForcibly()

  test("a confined command on Linux sees the system directories and none of the rest of /"):
    val env = confined()
    assume(!Platform.isMac, "bubblewrap")
    assertEquals(sh(env, "cat /etc/hostname > /dev/null && echo readable").stdout.trim, "readable")
    for path <- List("/var", "/srv", "/mnt", "/run") do
      assertEquals(sh(env, s"test -e $path && echo visible || echo absent").stdout.trim, "absent", path)

  test("a confined command cannot change protected paths"):
    val env = confined()
    env.dir(".git/hooks")
    env.dir(".vscode")
    assertNotEquals(sh(env, "echo x > .git/hooks/pre-commit").exitCode, 0)
    assertNotEquals(sh(env, "echo x > .vscode/tasks.json").exitCode, 0)
    assert(!env.existsOnDisk(".git/hooks/pre-commit") && !env.existsOnDisk(".vscode/tasks.json"))

  test("without network permission a confined command has no network"):
    val env = confined()
    assume(Files.isExecutable(Path.of("/usr/bin/curl")), "no curl")
    assertNotEquals(sh(env, "/usr/bin/curl -s -m 5 -o /dev/null http://example.com").exitCode, 0)

  test("both network profiles are accepted by sandbox-exec"):
    assume(Platform.isMac && sandbox.confined, "macOS only")
    val env = TestEnv(mkRules = secretsAndGit)
    for network <- List(false, true) do
      val tmp = TestEnv.tempDir("atc-profile").toRealPath().nn
      val process = ProcessBuilder(Seatbelt.prefix(plan(env, network), tmp, Some(40000)) :+ "/usr/bin/true"*)
        .redirectErrorStream(true).start().nn
      val output = String(process.getInputStream.nn.readAllBytes().nn)
      assertEquals(process.waitFor(), 0, output)

  test("bubblewrap refuses networked commands without the proxy bridge"):
    assume(sandbox.confined && sandbox.notice.exists(_.contains("socat")), "requires bubblewrap without socat")
    val env = TestEnv(commands = List("sh"), commandSandbox = sandbox)
    env.policy.mode = Mode.Full
    val denied = intercept[SecurityException](shNetwork(env, "true"))
    assert(denied.getMessage.nn.contains("socat"))

  test("a confined command with network permission gets out only through the proxy"):
    assume(
      sandbox.confined && !sandbox.notice.exists(_.contains("socat")),
      s"no filtered network here: ${sandbox.describe}"
    )
    assume(Files.isExecutable(Path.of("/usr/bin/curl")), "no curl")
    val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0).nn
    server.createContext(
      "/",
      exchange =>
        val body = "hello".getBytes(UTF_8)
        exchange.sendResponseHeaders(200, body.length.toLong)
        exchange.getResponseBody.nn.write(body)
        exchange.close()
    )
    server.start()
    try
      val env = TestEnv(commands = List("sh"), hosts = List("127.0.0.1"), commandSandbox = sandbox)
      env.policy.mode = Mode.Full
      val url = s"http://127.0.0.1:${server.getAddress.nn.getPort}/"
      assertEquals(shNetwork(env, s"/usr/bin/curl -s -m 10 --noproxy '' $url").stdout, "hello")
      assertNotEquals(shNetwork(env, s"/usr/bin/curl -s -m 5 --noproxy '*' $url").exitCode, 0, "a direct connection")
      assertNotEquals(
        sh(env, s"/usr/bin/curl -s -m 5 $url").exitCode,
        0,
        "a plain Exec has no network, even in full mode"
      )
    finally server.stop(0)
