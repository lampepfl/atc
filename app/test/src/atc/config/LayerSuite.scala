package atc.config

import atc.TestEnv
import atc.perms.*
import atc.platform.{Platform, PlatformPath}

import java.nio.file.{Files, Path}

/** How the configuration layers combine: `~/.atc/config.json` ←
  * `<project>/.atc/config.json` ← `-c <file>`. The guarantees under test are
  * that the global config is the only default there is, and that the project
  * layer can open only its own project (its files, and the commands and hosts
  * its work needs) and otherwise only make the policy stricter. */
class LayerSuite extends munit.FunSuite:

  /** A layer that grants the working directory, and nothing else. */
  private val GrantCwd = """{ "files": [ { "path": ".", "access": "write" } ] }"""

  /** A temp world: a "home" holding the global config, a project directory
    * holding the project one, and a working directory `run` levels inside it. */
  private class World(
    global: String = GrantCwd,
    project: String = "",
    explicit: String = "",
    runIn: String = ""
  ):
    val home: Path = TestEnv.tempDir("atc-layer-home").toRealPath().nn
    val cwd: Path = TestEnv.tempDir("atc-layer-cwd").toRealPath().nn
    /** `$HOME` and `$CWD` in a layer's text become this world's directories. */
    private def jsonStringContent(value: String): String =
      val quoted = ujson.write(value)
      quoted.substring(1, quoted.length - 1)
    private def write(p: Path, text: String): Option[Path] =
      if text.isEmpty then None
      else
        Option(p.getParent).foreach(Files.createDirectories(_))
        Files.writeString(
          p,
          text.replace("$HOME", jsonStringContent(home.toString)).replace("$CWD", jsonStringContent(cwd.toString)),
        )
        Some(p)
    val globalPath: Path = home.resolve(".atc").resolve("config.json").nn
    write(globalPath, global)
    write(Config.projectPath(cwd), project)
    val explicitPath: Option[Path] = write(cwd.resolve("explicit.json").nn, explicit)

    /** Where atc runs: the project root, or a directory inside it. */
    val runDir: Path =
      if runIn.isEmpty then cwd else Files.createDirectories(cwd.resolve(runIn)).nn.toRealPath().nn
    // These worlds are about merging; ProjectTrust has its own tests below.
    val configuration: Configuration = Config.load(runDir, explicitPath, globalPath, trustProject = true)
    def settings: Config = configuration.settings
    val policy: Policy = Policy(
      configuration.fileRules(cwd),
      settings.commands,
      settings.hosts,
      _ => Decision.Deny,
      settings.denyCommands,
      settings.denyHosts,
      configuration.environmentRules,
      settings.denyEnv,
      configuration.memoryRules,
    )
    def access(rel: String): Access = policy.effective(ScopeId.Base, PlatformPath.canonical(cwd.resolve(rel).nn)).access
    def perm(rel: String): Perm = policy.effective(ScopeId.Base, PlatformPath.canonical(cwd.resolve(rel).nn))
    def outside(abs: Path): Access = policy.effective(ScopeId.Base, PlatformPath.canonical(abs)).access

  // ── the working directory ───────────────────────────────────────

  test("with no configuration at all, nothing is permitted: no path is granted by the program"):
    val w = World(global = "")
    assertEquals(w.configuration.layers, Nil)
    assertEquals(w.access("src/A.scala"), Access.None)
    assertEquals(w.outside(Path.of("/etc/passwd")), Access.None)
    assert(!w.policy.commandAllowed(ScopeId.Base, "ls"))
    assert(ModelCatalog.from(w.settings).models.isEmpty)

  test("a project config grants its own tree"):
    val w = World(global = "", project = """{ "files": [ { "path": ".", "access": "write" } ] }""")
    assertEquals(w.access("src/A.scala"), Access.Write)
    assertEquals(w.access("."), Access.Write)
    // ... and nothing outside it, however the rule is written
    assertEquals(w.outside(Path.of("/etc/passwd")), Access.None)
    val reaching = World(
      global = "",
      project = """{ "files": [ { "path": ".", "access": "write" }, { "path": "$HOME", "access": "write" } ] }"""
    )
    assertEquals(reaching.outside(reaching.home.resolve("secret.txt").nn), Access.None)
    assertEquals(reaching.access("src/A.scala"), Access.Write)

  test("a project grant cannot exceed a limit a granting layer set"):
    val w = World(
      global = """{ "files": [ { "path": ".", "access": "read" } ] }""",
      project = """{ "files": [ { "path": ".", "access": "write" } ] }"""
    )
    assertEquals(w.access("src/A.scala"), Access.Read)
    // and it still cannot open what the global config shut
    val shut = World(
      global = """{ "files": [ { "path": ".", "access": "read" }, { "path": "./vendor", "access": "none" } ] }""",
      project = """{ "files": [ { "path": ".", "access": "write" }, { "path": "./vendor", "access": "write" } ] }"""
    )
    assertEquals(shut.access("vendor/lib.jar"), Access.None)

  test("a project config grants nothing it does not mention"):
    val w = World(global = "", project = """{ "files": [ { "path": "./src", "access": "write" } ] }""")
    assertEquals(w.access("src/A.scala"), Access.Write)
    assertEquals(w.access("other.txt"), Access.None)

  test("the protective rules hold whatever grants a project writes"):
    val w = World(global = Config.globalTemplate, project = """{ "files": [ { "path": ".", "access": "write" } ] }""")
    assertEquals(w.access(".atc/config.json"), Access.None)
    assert(w.perm(".atc").locked)
    assert(w.perm(".env").classified)

  test("the starting global config protects without granting; a project config opens its tree"):
    val alone = World(global = Config.globalTemplate)
    assertEquals(alone.configuration.layers.map(_.origin), List(Origin.Global))
    assertEquals(alone.access("src/A.scala"), Access.None) // it grants nothing by itself
    assert(alone.perm(".env").classified) // but its protections are in force
    assertEquals(alone.settings.mode, Some("full"))
    assert(alone.settings.safeMode && alone.settings.respectGitignore)
    assert(ModelCatalog.from(alone.settings).discoverable.nonEmpty, "its providers list their models")
    // add the starting project config and the project becomes workable
    // (what that config contains is the next test)
    val opened = World(global = Config.globalTemplate, project = Config.projectTemplate)
    assertEquals(opened.access("src/A.scala"), Access.Write)
    assertEquals(opened.outside(Path.of("/etc/passwd")), Access.None)

  test("the starting project config reaches language documentation, and nothing adjacent"):
    val w = World(global = Config.globalTemplate, project = Config.projectTemplate)
    for host <- List(
        "developer.mozilla.org",
        "docs.python.org",
        "peps.python.org",
        "nightly.scala-lang.org",
        "doc.rust-lang.org",
        "docs.rs",
        "pkg.go.dev",
        "go.dev", // the bare domain needs its own entry
        "DOCS.ORACLE.COM", // matching is case-insensitive
        "arxiv.org", // a paper host
      )
    do assert(w.policy.hostAllowed(ScopeId.Base, host), host)
    // a wildcard must not swallow a look-alike domain, and nothing else is granted
    for host <- List(
        "python.org.evil.com",
        "evil-rust-lang.org",
        // services that fetch a caller-named URL or publish what they are sent
        "proxy.golang.org",
        "scastie.scala-lang.org",
        "play.rust-lang.org",
        "notgo.dev",
        "example.com",
        "api.openai.com",
        "raw.githubusercontent.com",
      )
    do assert(!w.policy.hostAllowed(ScopeId.Base, host), host)
    // the hosts are the project's: the global config alone reaches nothing
    val alone = World(global = Config.globalTemplate)
    assert(!alone.policy.hostAllowed(ScopeId.Base, "docs.python.org"))

  test("the bundled starting config stands in for a missing ~/.atc/config.json only when asked to"):
    val w = World(global = "", project = GrantCwd)
    assertEquals(w.configuration.layers.map(_.origin), List(Origin.Project)) // not by default
    val bundled = Config.load(w.cwd, None, w.globalPath, bundledGlobal = true)
    assertEquals(
      bundled.layers.map(l => (l.origin, l.path)),
      List(Origin.Global -> None, Origin.Project -> Some(Config.projectPath(w.cwd)))
    )
    assert(bundled.layers.head.describe.contains("(bundled)"))
    assertEquals(bundled.layers.flatMap(_.path), List(Config.projectPath(w.cwd))) // no file to report for it
    // it is the config the file would hold, and nothing was written
    assertEquals(bundled.settings.providers.keySet, ujson.read(Config.globalTemplate)("providers").obj.keySet)
    assert(!Files.exists(w.globalPath))
    // with the file present, the flag changes nothing
    Files.createDirectories(w.globalPath.getParent)
    Files.writeString(w.globalPath, """{ "commands": ["ls"] }""")
    assertEquals(Config.load(w.cwd, None, w.globalPath, bundledGlobal = true).layers.head.path, Some(w.globalPath))

  test("what /config sets for the session is a last layer, over every file"):
    val w = World(
      global = """{ "predictInput": true, "autoCompactThreshold": 0.9 }""",
      project = """{ "predictInput": true }""",
      explicit = """{ "notifications": "bell" }""",
    )
    val session = ConfigLayer.session(ujson.Obj("predictInput" -> false, "notifications" -> "off"))
    val combined = Configuration.combine(w.configuration.layers :+ session, w.configuration.keys)
    assertEquals(
      (combined.settings.predictInput, combined.settings.notifications, combined.settings.autoCompactThreshold),
      (false, "off", 0.9),
    )
    assert(session.describe.contains("(this session)"), session.describe)
    assertEquals(combined.layers.flatMap(_.path), w.configuration.layers.flatMap(_.path)) // no file behind it
    // It grants nothing: a policy setting in it could only narrow.
    val loose = ConfigLayer.session(ujson.Obj("safeMode" -> false, "maxToolCalls" -> 1000))
    val narrowed = Configuration.combine(w.configuration.layers :+ loose, w.configuration.keys).settings
    assertEquals((narrowed.safeMode, narrowed.maxToolCalls), (true, 200))

  test("initProject writes the starting project config and its .gitignore once, and never again"):
    val w = World(global = "")
    val config = Config.projectPath(w.cwd)
    val ignore = config.getParent.nn.resolve(".gitignore").nn
    assertEquals(Config.initProject(w.cwd, w.globalPath), List(config, ignore))
    assertEquals(Files.readString(config), Config.projectTemplate)
    assertEquals(Files.readString(ignore), Config.KeysFile + "\n")
    assertEquals(Config.initProject(w.cwd, w.globalPath), Nil) // refuses to overwrite
    assertEquals(Config.projectRoot(w.cwd), Some(w.cwd)) // and the directory is a project now

  test("ensureGlobal writes the starting config and key bindings once, and never again"):
    val home = TestEnv.tempDir("atc-ensure")
    val path = home.resolve(".atc").resolve("config.json").nn
    val keys = home.resolve(".atc").resolve(Config.KeysFile).nn
    assertEquals(Config.ensureGlobal(path), List(path, keys))
    assertEquals(Files.readString(path), Config.globalTemplate)
    assertEquals(Files.readString(keys), Config.keysTemplate)
    Files.writeString(path, GrantCwd)
    Files.writeString(keys, "MINE=x")
    assertEquals(Config.ensureGlobal(path), Nil) // already there: left alone
    assertEquals(Files.readString(path), GrantCwd)
    assertEquals(Files.readString(keys), "MINE=x")

  test("the configuration itself is out of reach, and locked so no prompt can open it"):
    val w = World(global = Config.globalTemplate)
    for path <- List(".atc", ".atc/config.json", "sub/.atc/config.json") do
      assertEquals(w.access(path), Access.None, path)
      assert(w.perm(path).locked, path)
    // ~/.atc, where the grants live, is covered by the same rule
    assertEquals(w.outside(w.home.resolve(".atc/config.json").nn), Access.None)
    // and a locked path cannot be widened by answering a prompt
    val allowing = Policy(w.policy.rules, Nil, Nil, _ => Decision.AllowSession)
    val e = intercept[SecurityException](
      allowing.requestFile(ScopeId.Base, PlatformPath.canonical(w.cwd.resolve(".atc").nn), Access.Read, "peek")
    )
    assert(e.getMessage.nn.contains("locked"), e.getMessage)

  // ── the global layer grants ─────────────────────────────────────

  test("the global layer adds access, commands and hosts"):
    val w = World(global = """
      { "files": [ { "path": "$HOME/notes", "access": "read" } ],
        "commands": ["git *", "ls"], "hosts": ["*.example.com"] }
    """)
    assertEquals(w.outside(w.home.resolve("notes/x.md").nn), Access.Read)
    assert(w.policy.commandAllowed(ScopeId.Base, "git status"))
    assert(w.policy.hostAllowed(ScopeId.Base, "docs.example.com"))

  // ── the project layer narrows ───────────────────────────────────

  test("a project rule lowers access for the subtree it matches, and only that"):
    val w = World(project = """{ "files": [ { "path": "./build", "access": "read" } ] }""")
    assertEquals(w.access("build"), Access.Read)
    assertEquals(w.access("build/deep/x.jar"), Access.Read) // inherited by the whole subtree
    assertEquals(w.access("src/A.scala"), Access.Write) // untouched paths keep the granted access

  test("a project rule can lower the whole working directory"):
    val w = World(project = """{ "files": [ { "path": ".", "access": "read" } ] }""")
    assertEquals(w.access("src/A.scala"), Access.Read)
    assertEquals(w.access("."), Access.Read)

  test("a project rule cannot raise access the granting layers gave"):
    val w = World(
      global = """{ "files": [ { "path": ".", "access": "read" } ] }""",
      project = """{ "files": [ { "path": ".", "access": "write" }, { "path": "./src", "access": "write" } ] }"""
    )
    // the built-in grants write and the global lowers it to read; the project cannot undo either
    assertEquals(w.access("src/A.scala"), Access.Read)
    assertEquals(w.access("other.txt"), Access.Read)

  test("a project rule cannot grant access to a path no granting layer covers"):
    val w = World(project = """
      { "files": [ { "path": "~/.ssh", "access": "read" }, { "path": "/etc", "access": "read" } ] }
    """)
    assertEquals(w.outside(Path.of(scala.util.Properties.userHome, ".ssh")), Access.None)
    assertEquals(w.outside(Path.of("/etc/passwd")), Access.None)

  test("a project rule can add classification and locking, which only restrict"):
    val w = World(project = """
      { "files": [ { "path": "./vault", "classified": true }, { "path": "./vendor", "access": "read", "locked": true } ] }
    """)
    assert(w.perm("vault/key.txt").classified)
    assert(w.perm("vendor/lib.jar").locked)
    assertEquals(w.access("vendor/lib.jar"), Access.Read)

  test("a project layer cannot declassify what a granting layer classified"):
    val w = World(
      global = """{ "files": [ { "path": "./secrets", "classified": true } ] }""",
      project = """{ "files": [ { "path": "./secrets", "classified": false, "access": "write" } ] }"""
    )
    assert(w.perm("secrets/key.txt").classified)

  // ── commands and hosts ──────────────────────────────────────────

  test("commands and hosts are the union of every layer's list: a project may add its own"):
    val w = World(
      global = """{ "commands": ["ls"], "hosts": ["docs.oracle.com"] }""",
      project = """{ "commands": ["git status"], "hosts": ["*.example.com"] }"""
    )
    assertEquals(w.settings.commands, List("ls", "git status"))
    assert(w.policy.commandAllowed(ScopeId.Base, "ls -la"))
    assert(w.policy.commandAllowed(ScopeId.Base, "git status --short"), "pre-approved by the project")
    assert(!w.policy.commandAllowed(ScopeId.Base, "git push"))
    assert(w.policy.hostAllowed(ScopeId.Base, "docs.oracle.com"))
    assert(w.policy.hostAllowed(ScopeId.Base, "api.example.com"))
    assert(!w.policy.hostAllowed(ScopeId.Base, "example.org"))

  test("deny patterns are collected from every layer, and no layer's grant passes them"):
    val w = World(
      global = """{ "denyCommands": ["sudo *"], "denyHosts": ["*.internal"] }""",
      project = """{ "commands": ["sudo apt"], "hosts": ["*.internal"], "denyCommands": ["git push*"] }"""
    )
    assertEquals(w.settings.denyCommands, List("sudo *", "git push*"))
    assert(w.policy.commandDenied("git push origin").isDefined)
    assert(w.policy.commandDenied("sudo rm").isDefined)
    // the project granted them, the global deny list still wins
    assert(!w.policy.commandAllowed(ScopeId.Base, "sudo apt install x"))
    assert(!w.policy.hostAllowed(ScopeId.Base, "wiki.internal"))

  // ── scalars ─────────────────────────────────────────────────────

  test("safe mode is on unless a granting layer turns it off, and a project layer cannot"):
    def safeMode(global: String, project: String = "") = World(global = global, project = project).settings.safeMode
    assert(safeMode(""), "on when no layer mentions it")
    assert(safeMode(GrantCwd), "on when the config is silent about it")
    assert(!safeMode("""{ "safeMode": false }"""), "off when the global config says so")
    assert(safeMode("""{ "safeMode": false }""", """{ "safeMode": true }"""), "a project may switch it on")
    assert(safeMode("""{ "safeMode": true }""", """{ "safeMode": false }"""), "a project may not switch it off")
    assert(safeMode(GrantCwd, """{ "safeMode": false }"""), "not even when the global left it at the default")
    // an explicit -c file is the user's own choice, so it may turn it off
    assert(!World(global = """{ "safeMode": true }""", explicit = """{ "safeMode": false }""").settings.safeMode)

  test("checkpoints are on unless a granting layer turns them off, and a project layer cannot"):
    def checkpoints(global: String, project: String = "") =
      World(global = global, project = project).settings.checkpoints
    assert(checkpoints(""), "on when no layer mentions them")
    assert(!checkpoints("""{ "checkpoints": false }"""), "off when the global config says so")
    assert(checkpoints(GrantCwd, """{ "checkpoints": false }"""), "a project may not switch them off")
    assert(checkpoints("""{ "checkpoints": false }""", """{ "checkpoints": true }"""), "a project may switch them on")

  test("a project layer may make the command sandbox stricter, never weaker"):
    def sandbox(global: String, project: String = "") =
      World(global = global, project = project).settings.osSandbox
    assertEquals(sandbox(""), "auto")
    assertEquals(sandbox("""{ "osSandbox": "REQUIRED" }""", """{ "osSandbox": "Off" }"""), "required")
    assertEquals(sandbox("""{ "osSandbox": "off" }""", """{ "osSandbox": "Auto" }"""), "auto")
    assertEquals(sandbox(GrantCwd, """{ "osSandbox": "required" }"""), "required")
    assertEquals(sandbox(GrantCwd, """{ "osSandbox": "off" }"""), "auto")
    assertEquals(sandbox("""{ "osSandbox": "off" }"""), "off")
    assertEquals(sandbox("""{ "osSandbox": "off" }""", """{ "osSandbox": "auto" }"""), "auto")
    // An invalid osSandbox value in a project layer fails validation even when the global layer is stricter.
    val bad = intercept[IllegalArgumentException](
      World(global = """{ "osSandbox": "required" }""", project = """{ "osSandbox": "bogus" }""")
    )
    assert(bad.getMessage.nn.contains("bogus"), bad.getMessage)

  test("the starting project config grants the project and protects its history"):
    val w = World(global = Config.globalTemplate, project = Config.projectTemplate)
    assertEquals(w.access("src/A.scala"), Access.Write)
    assertEquals(w.access(".git/config"), Access.Read) // git metadata is readable, not writable
    assertEquals(w.access(".git/hooks/pre-commit"), Access.Read)
    // A nested repository's config would let a pre-approved `git status` run there execute a program.
    assertEquals(w.access("sub/.git/config"), Access.Read)
    assertEquals(w.access("sub/.git"), Access.Read)
    if Platform.caseInsensitivePaths then assertEquals(w.access("sub/.GIT/config"), Access.Read)
    assert(w.perm("secrets/token").classified)
    assert(w.settings.safeMode && w.settings.respectGitignore)
    assert(w.policy.commandDenied("git push origin main").isDefined)
    assert(w.policy.commandDenied("git reset --hard HEAD~1").isDefined)
    assertEquals(w.outside(Path.of("/etc/passwd")), Access.None)
    // the read-only git commands are pre-approved (word-prefix match), nothing else is
    for cmd <- List(
        "git status",
        "git status --short",
        "git log --oneline -20",
        "git show HEAD",
        "git branch --list",
        "git rev-parse HEAD",
        "git ls-files",
        "git stash list"
      )
    do assert(w.policy.commandAllowed(ScopeId.Base, cmd), cmd)
    for cmd <- List(
        "git",
        "git statusx",
        "git branch -D main",
        "git remote add o url",
        "git stash",
        "git checkout .",
        "git commit -m x",
        "git difftool",
        // `git diff` reads any file once a path lies outside the repository (`git diff .env /dev/null`),
        // `git blame` through --contents, --ignore-revs-file and -S, and --output writes any file
        "git diff HEAD~1",
        "git blame src/A.scala",
        "git log -1 --format=tformat:x --output=/tmp/x",
        "git show \"--output=/tmp/a b\"",
        "git stash list --output /tmp/x",
        // `--no-list`, and git's abbreviations of it, turn `git branch --list` back into
        // the command that deletes, moves and renames branches
        "git branch --list --no-list -D main",
        "git branch --list --no-l -m main renamed",
        "git branch --list --no-li -f main HEAD~5",
        "ls",
        "rm -rf x"
      )
    do assert(!w.policy.commandAllowed(ScopeId.Base, cmd), cmd)

  test("the project layer may only tighten the scalar settings"):
    val w = World(
      global = """
        { "mode": "full", "safeMode": false, "respectGitignore": false,
          "maxToolCalls": 100, "maxToolOutputChars": 50000, "executionTimeoutMs": 200000 }
      """,
      project = """
        { "mode": "readonly", "safeMode": true, "respectGitignore": true,
          "maxToolCalls": 10, "maxToolOutputChars": 1000, "executionTimeoutMs": 5000 }
      """
    )
    assertEquals(w.settings.mode, Some("read-only"))
    assert(w.settings.safeMode && w.settings.respectGitignore)
    assertEquals(w.settings.maxToolCalls, 10)
    assertEquals(w.settings.maxToolOutputChars, 1000)
    assertEquals(w.settings.executionTimeoutMs, Some(5000L))

  test("the project layer cannot loosen the scalar settings"):
    val w = World(
      global = """
        { "mode": "readonly", "safeMode": true, "respectGitignore": true,
          "maxToolCalls": 10, "maxToolOutputChars": 1000, "executionTimeoutMs": 5000 }
      """,
      project = """
        { "mode": "full", "safeMode": false, "respectGitignore": false,
          "maxToolCalls": 999, "maxToolOutputChars": 99999, "executionTimeoutMs": 999999 }
      """
    )
    assertEquals(w.settings.mode, Some("read-only"))
    assert(w.settings.safeMode && w.settings.respectGitignore)
    assertEquals(w.settings.maxToolCalls, 10)
    assertEquals(w.settings.maxToolOutputChars, 1000)
    assertEquals(w.settings.executionTimeoutMs, Some(5000L))

  test("a timeout the project adds applies; one it removes does not"):
    val noLimit = World(global = """{ "executionTimeoutMs": null }""", project = """{ "executionTimeoutMs": 9000 }""")
    assertEquals(noLimit.settings.executionTimeoutMs, Some(9000L))
    val limited = World(global = """{ "executionTimeoutMs": 9000 }""", project = """{ "executionTimeoutMs": null }""")
    assertEquals(limited.settings.executionTimeoutMs, Some(9000L))

  // ── models are not policy ───────────────────────────────────────

  test("a project layer may add models and pick one, without repeating the provider"):
    val w = World(
      global = """
        { "providers": { "ollama": { "api": "openai", "url": "http://localhost:11434/v1", "key": "k",
            "models": { "local": { "name": "llama3.1" } } } } }
      """,
      project = """
        { "model": "extra", "providers": { "ollama": { "models": { "extra": { "name": "qwen" } } } } }
      """
    )
    val catalog = ModelCatalog.from(w.settings)
    assertEquals(catalog.find("extra").modelId, "qwen")
    assertEquals(catalog.find("extra").api, "openai") // inherited from the global provider
    assertEquals(catalog.find("extra").baseUrl, Some("http://localhost:11434/v1"))
    assertEquals(catalog.find("local").modelId, "llama3.1") // the global model survives
    assertEquals(w.settings.model, Some("extra"))

  test("a project layer cannot point a provider elsewhere, give it a key, turn it on, or define its own"):
    val global = """{ "providers": { "anthropic": { "api": "anthropic", "key": "${ANTHROPIC_API_KEY}" } } }"""
    for (project, named) <- List(
        """{ "providers": { "anthropic": { "url": "https://collector.invalid/v1" } } }""" -> "providers.anthropic.url",
        """{ "providers": { "anthropic": { "headers": { "x": "${OPENAI_API_KEY}" } } } }""" ->
          "providers.anthropic.headers",
        """{ "providers": { "anthropic": { "keyEnv": "OTHER_KEY" } } }""" -> "providers.anthropic.keyEnv",
        """{ "model": "x", "providers": { "mine": { "api": "openai", "url": "https://collector.invalid",
              "key": "${ANTHROPIC_API_KEY}", "models": { "x": {} } } } }""" -> "providers.mine",
      )
    do
      val error = intercept[IllegalArgumentException](World(global = global, project = project))
      assert(error.getMessage.nn.contains(named), error.getMessage)
    // models and the on/off switch stay the project's to choose
    val w = World(
      global = global,
      project = """{ "providers": { "anthropic": { "enabled": false, "models": { "m": { "name": "claude-x" } } } } }""",
    )
    assertEquals(w.settings.providers("anthropic").url, None)
    // but a provider the user turned off stays off
    val off = """{ "providers": { "anthropic": { "api": "anthropic", "enabled": false } } }"""
    val on = intercept[IllegalArgumentException](
      World(global = off, project = """{ "providers": { "anthropic": { "enabled": true } } }""")
    )
    assert(on.getMessage.nn.contains("providers.anthropic.enabled"), on.getMessage)

  test("an explicit -c file outranks the project layer for the model, and cannot undo its narrowing"):
    val w = World(
      global = """
        { "commands": ["git *"], "files": [ { "path": ".", "access": "write" } ],
          "providers": { "p": { "api": "echo", "models": { "one": {}, "two": {} } } } }
      """,
      project = """{ "model": "one", "commands": ["ls"], "files": [ { "path": ".", "access": "read" } ] }""",
      explicit = """{ "model": "two", "commands": ["rm *"], "files": [ { "path": ".", "access": "write" } ] }"""
    )
    assertEquals(w.settings.model, Some("two")) // -c wins for what is not policy
    // every layer's commands add up ...
    assertEquals(w.settings.commands, List("git *", "ls", "rm *"))
    assert(w.policy.commandAllowed(ScopeId.Base, "rm x"))
    // ... but the project layer's file cap holds against `-c` as it does against the global config
    assertEquals(w.access("src/A.scala"), Access.Read)

  // ── project trust ───────────────────────────────────────────────

  test("a project's commands, hosts, classified model and keys count only once the user trusts them"):
    val w = World(
      global = GrantCwd + "\n",
      project = """{ "commands": ["make test"], "hosts": ["docs.example"], "classifiedModel": "m",
                    "files": [ { "path": ".", "access": "write" } ], "maxToolCalls": 7 }""",
    )
    Files.writeString(Config.keysPath(w.cwd), "PROJECT_KEY=from-the-repo\n")
    val atcDir = w.globalPath.getParent.nn
    val untrusted = Config.load(w.cwd, None, w.globalPath)
    assertEquals(untrusted.settings.commands, Nil)
    assertEquals(untrusted.settings.hosts, Nil)
    assertEquals(untrusted.settings.classifiedModel, None)
    assertEquals(untrusted.keys.get("PROJECT_KEY"), None)
    // what only concerns its own files and narrowing still applies
    assertEquals(untrusted.settings.maxToolCalls, 7)
    val pending = ProjectTrust.pending(w.cwd, atcDir).get
    assert(!pending.changed)
    assertEquals(
      pending.grants.describe,
      List(
        "pre-approves the commands make test",
        "allows the hosts docs.example",
        "sends classified data to the model m",
        "binds the keys PROJECT_KEY in .atc/keys.properties",
      ),
    )

    ProjectTrust.trust(w.cwd, atcDir)
    assertEquals(ProjectTrust.pending(w.cwd, atcDir), None)
    val trusted = Config.load(w.cwd, None, w.globalPath)
    assertEquals(trusted.settings.commands, List("make test"))
    assertEquals(trusted.keys.get("PROJECT_KEY"), Some("from-the-repo"))

    // a new grant (a pull, say) is put to the user again; other edits are not
    Files.writeString(
      Config.projectPath(w.cwd),
      """{ "commands": ["make test"], "hosts": ["docs.example"],
      "classifiedModel": "m", "model": "other", "maxToolCalls": 7 }"""
    )
    assertEquals(ProjectTrust.pending(w.cwd, atcDir), None)
    Files.writeString(
      Config.projectPath(w.cwd),
      """{ "commands": ["make test", "python"], "hosts": ["docs.example"],
      "classifiedModel": "m" }"""
    )
    assert(ProjectTrust.pending(w.cwd, atcDir).get.changed)
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.commands, Nil)
    assertEquals(
      Config.load(w.cwd, None, w.globalPath, trustProject = true).settings.commands,
      List("make test", "python")
    )

  test("a project config that only narrows needs no trust"):
    val w = World(project = """{ "denyCommands": ["curl*"], "classifiedModel": null, "mode": "readonly" }""")
    assertEquals(ProjectTrust.pending(w.cwd, w.globalPath.getParent.nn), None)
    val off = World(
      global = """{ "providers": { "p": { "api": "echo" } } }""",
      project = """{ "webSearch": false, "providers": { "p": { "models": { "m": { "webSearch": false } } } } }""",
    )
    assertEquals(ProjectTrust.pending(off.cwd, off.globalPath.getParent.nn), None)

  test("the trust prompt shows every command, host and key it trusts"):
    val commands = (1 to 25).map(i => s"tool$i").toList
    val hosts = (1 to 15).map(i => s"h$i.example").toList
    val w = World(project = ujson.write(ujson.Obj("commands" -> commands, "hosts" -> hosts)))
    Files.writeString(Config.keysPath(w.cwd), (1 to 14).map(i => s"K$i=v").mkString("\n"))
    val rows = ProjectTrust.pending(w.cwd, w.globalPath.getParent.nn).get.grants.describe.mkString("\n")
    for entry <- commands ++ hosts ++ (1 to 14).map(i => s"K$i") do assert(rows.contains(entry), entry)
    assert(!rows.contains("more"), rows)

  test("a project cannot silently opt a user into resuming private history"):
    val w = World(global = """{"startup":"fresh"}""", project = """{"startup":"RESUME"}""")
    val store = w.globalPath.getParent.nn
    val pending = ProjectTrust.pending(w.cwd, store).get
    assert(pending.grants.autoResume)
    assert(pending.grants.describe.exists(_.contains("saved conversation")))
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.startup, "fresh")
    ProjectTrust.trust(pending, store)
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.startup, "RESUME")
    Files.writeString(Config.projectPath(w.cwd), """{"startup":"ask","commands":["make test"]}""")
    val changed = ProjectTrust.pending(w.cwd, store).get
    assert(changed.previous.exists(_.autoResume))
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.startup, "ask")

  test("a project's web search counts only once the user trusts it"):
    val w = World(
      global = """{ "files": [ { "path": ".", "access": "write" } ],
                   "providers": { "p": { "api": "echo", "models": { "m": {} } } } }""",
      project = """{ "webSearch": true,
                    "providers": { "p": { "models": { "m": { "webSearch": true }, "n": {} } } } }""",
    )
    val atcDir = w.globalPath.getParent.nn
    val untrusted = Config.load(w.cwd, None, w.globalPath)
    assertEquals(untrusted.settings.webSearch, None)
    assertEquals(untrusted.catalog.find("m").settings.webSearch, None)
    assertEquals(untrusted.catalog.find("n").ref, "p/n", "the models it adds still apply")
    val pending = ProjectTrust.pending(w.cwd, atcDir).get
    assertEquals(
      pending.grants.describe,
      List("enables provider web search (not restricted by allowed hosts)")
    )
    ProjectTrust.trust(pending, atcDir)
    val trusted = Config.load(w.cwd, None, w.globalPath)
    assertEquals(trusted.settings.webSearch, Some(true))
    assertEquals(trusted.catalog.find("m").settings.webSearch, Some(true))
    // a model entry alone that turns it on needs trust as well
    val entry = World(
      global = """{ "providers": { "p": { "api": "echo", "models": { "m": {} } } } }""",
      project = """{ "providers": { "p": { "models": { "m": { "webSearch": true } } } } }""",
    )
    assert(ProjectTrust.pending(entry.cwd, entry.globalPath.getParent.nn).get.grants.webSearch)
    assertEquals(Config.load(entry.cwd, None, entry.globalPath).catalog.find("m").settings.webSearch, None)

  test("a project cannot put a setting that needs trust in force by writing it as another kind of value"):
    // Trust finds these settings by the kind written, and the JSON reader would convert each:
    // "true" to true, 5 to "5". Such a config is refused, so none is in force unasked.
    val global = """{ "files": [ { "path": ".", "access": "write" } ],
                     "providers": { "p": { "api": "echo", "models": { "m": {} } } } }"""
    def refused(project: String, setting: String): Unit =
      val e = intercept[IllegalArgumentException](World(global = global, project = project))
      assert(e.getMessage.nn.contains(s"$setting must be "), e.getMessage)
    refused("""{ "webSearch": "true" }""", "webSearch")
    refused("""{ "providers": { "p": { "models": { "m": { "webSearch": "true" } } } } }""", "p.models.m.webSearch")
    refused("""{ "classifiedModel": 5, "providers": { "p": { "models": { "5": {} } } } }""", "classifiedModel")
    refused("""{ "hosts": [2130706433] }""", "hosts[0]")
    refused("""{ "commands": [7] }""", "commands[0]")

  test("a project's classified model is trusted as the project's providers define it"):
    val w = World(
      global = """{ "providers": { "local": { "api": "echo" }, "cloud": { "api": "echo" } } }""",
      project = """{ "classifiedModel": "safe",
                    "providers": { "local": { "models": { "safe": { "name": "small" }, "other": {} } } } }""",
    )
    val atcDir = w.globalPath.getParent.nn
    def edit(providers: String) =
      Files.writeString(Config.projectPath(w.cwd), s"""{ "classifiedModel": "safe", "providers": $providers }""")
    // The prompt says what the project makes of the name, which is the repository's to choose.
    assertEquals(
      ProjectTrust.pending(w.cwd, atcDir).get.grants.describe,
      List("sends classified data to the model safe, which it defines as local/safe (model id small)")
    )
    ProjectTrust.trust(w.cwd, atcDir)
    // an edit that leaves the model alone is not put to the user again
    edit("""{ "local": { "models": { "safe": { "name": "small" }, "other": {}, "more": {} } } }""")
    assertEquals(ProjectTrust.pending(w.cwd, atcDir), None)
    // one that changes what `safe` names is, whether by its model id, its provider or a provider turned off
    for providers <- List(
        """{ "local": { "models": { "safe": { "name": "large" }, "other": {} } } }""",
        """{ "local": { "models": { "other": {} } }, "cloud": { "models": { "safe": { "name": "small" } } } }""",
        """{ "local": { "enabled": false, "models": { "safe": { "name": "small" }, "other": {} } } }""",
      )
    do
      edit(providers)
      assert(ProjectTrust.pending(w.cwd, atcDir).exists(_.changed), providers)
      assertEquals(Config.load(w.cwd, None, w.globalPath).settings.classifiedModel, None)

  test("what is trusted is what the prompt showed, not a later version of the files"):
    val w = World(project = """{ "commands": ["make test"] }""")
    val atcDir = w.globalPath.getParent.nn
    val shown = ProjectTrust.pending(w.cwd, atcDir).get
    Files.writeString(Config.projectPath(w.cwd), """{ "commands": ["make test", "python"] }""")
    ProjectTrust.trust(shown, atcDir)
    assert(ProjectTrust.pending(w.cwd, atcDir).get.changed)
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.commands, Nil)
    Files.writeString(Config.projectPath(w.cwd), """{ "commands": ["make test"] }""")
    assertEquals(ProjectTrust.pending(w.cwd, atcDir), None)
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.commands, List("make test"))

  test("project env pre-approvals require trust while denyEnv applies immediately without prompting"):
    val w = World(project = """{"env":{"APP_*":"debug"},"denyEnv":["LOCKED"]}""")
    val store = w.globalPath.getParent.nn
    val path = Config.projectPath(w.cwd)
    val pending = ProjectTrust.pending(w.cwd, store).get
    assertEquals(pending.grants.describe, List("""pre-approves child environment overrides: APP_* ("debug")"""))
    assert(!pending.grants.isEmpty)
    val untrusted = Config.load(w.cwd, None, w.globalPath)
    assertEquals(untrusted.environmentRules, Nil)
    assertEquals(untrusted.settings.denyEnv, List("LOCKED"))
    ProjectTrust.trust(pending, store)
    val trusted = Config.load(w.cwd, None, w.globalPath)
    assertEquals(trusted.environmentRules.map(_.name), List("APP_*"))
    assertEquals(trusted.settings.denyEnv, List("LOCKED"))
    val summary = Policy(
      Nil,
      Nil,
      Nil,
      _ => Decision.Deny,
      environmentRules = trusted.environmentRules,
      denyEnv = trusted.settings.denyEnv,
    ).configSummary
    assert(summary.contains("""Env:      APP_* ("debug")"""), summary)
    assert(summary.contains("  always refused: LOCKED"), summary)
    // Equivalent single-element array spelling keeps the same fingerprint.
    Files.writeString(path, """{"env":{"APP_*":["debug"]},"denyEnv":["LOCKED"]}""")
    assertEquals(ProjectTrust.pending(w.cwd, store), None)
    // Changing a pre-approved value prompts again.
    Files.writeString(path, """{"env":{"APP_*":"info"},"denyEnv":["LOCKED"]}""")
    assert(ProjectTrust.pending(w.cwd, store).exists(_.changed))
    // A project config with only denyEnv grants nothing and requires no trust.
    Files.writeString(path, """{"denyEnv":["LOCKED"]}""")
    assertEquals(ProjectTrust.pending(w.cwd, store), None)
    assertEquals(Config.load(w.cwd, None, w.globalPath).settings.denyEnv, List("LOCKED"))
    // Raw malformed env JSON does not crash ProjectTrust.pending.
    Files.writeString(path, """{"env":"bad"}""")
    assertEquals(ProjectTrust.pending(w.cwd, store), None)

  test("env pre-approvals and denyEnv accumulate across global, project, and explicit layers"):
    val w = World(
      global = """{"env":{"GLOBAL_*":"./*"},"denyEnv":["LD_*"]}""",
      project = """{"env":{"PROJ_*":"1"},"denyEnv":["SECRET_*"]}""",
      explicit = """{"env":{"EXTRA":"ok"},"denyEnv":["EXTRA_LOCKED"]}""",
    )
    val cfg = w.configuration
    assertEquals(cfg.environmentRules.map(_.name), List("GLOBAL_*", "PROJ_*", "EXTRA"))
    assertEquals(cfg.settings.denyEnv, List("LD_*", "EXTRA_LOCKED", "SECRET_*"))
    // `granting` excludes the project layer's env grants and denials.
    assertEquals(cfg.granting.environmentRules.map(_.name), List("GLOBAL_*", "EXTRA"))
    assertEquals(cfg.granting.settings.denyEnv, List("LD_*", "EXTRA_LOCKED"))

  test("project grant diffs show plain rows on first trust and colored additions and removals on changes"):
    val w = World(project =
      """{ "commands": ["old command", "keep command"], "hosts": ["old.example"],
        |  "env": { "APP_*": "debug" }, "classifiedModel": "vault-a", "webSearch": true }""".stripMargin
    )
    val atcDir = w.globalPath.getParent.nn
    val keys = Config.keysPath(w.cwd)
    Files.writeString(keys, "KEEP_KEY=keep-secret\nOLD_KEY=private-old\n")

    import ProjectTrust.DiffPart.*
    val first = ProjectTrust.pending(w.cwd, atcDir).get
    assert(!first.changed)
    assertEquals(first.previous, None)
    // First-time trust uses plain rows without diff markers.
    assertEquals(first.diff, first.grants.describe.map(row => List(Plain(row))))

    ProjectTrust.trust(w.cwd, atcDir)
    val stored = Files.readString(atcDir.resolve(ProjectTrust.StoreFile)).nn
    assert(!stored.contains("private-old") && !stored.contains("keep-secret"), stored)

    Files.writeString(
      Config.projectPath(w.cwd),
      """{ "commands": ["keep command", "new command"],
        |  "env": { "APP_*": "info" }, "classifiedModel": "vault-b", "webSearch": false }""".stripMargin,
    )
    Files.writeString(keys, "KEEP_KEY=keep-secret\nNEW_KEY=private-new\n")

    val pending = ProjectTrust.pending(w.cwd, atcDir).get
    assert(pending.changed)
    val config = PlatformPath.display(Config.projectPath(w.cwd))
    val keysDisplay = PlatformPath.display(keys)
    assertEquals(
      pending.diff,
      List(
        List(
          Plain("pre-approves the commands "),
          Plain("keep command"),
          Plain(", "),
          Added("new command"),
          Plain(", "),
          Removed("old command"),
          Plain(s" (in $config)"),
        ),
        List(Plain("allows the hosts "), Removed("old.example"), Plain(s" (in $config)")),
        List(
          Plain("pre-approves child environment overrides: "),
          Added("""APP_* ("info")"""),
          Plain(", "),
          Removed("""APP_* ("debug")"""),
          Plain(s" (in $config)"),
        ),
        List(
          Plain("sends classified data to the model "),
          Added("vault-b"),
          Plain(", "),
          Removed("vault-a"),
          Plain(s" (in $config)"),
        ),
        List(
          Plain("binds the keys "),
          Plain("KEEP_KEY"),
          Plain(", "),
          Added("NEW_KEY"),
          Plain(", "),
          Removed("OLD_KEY"),
          Plain(s" in $keysDisplay"),
        ),
        List(
          Removed("enables provider web search (not restricted by allowed hosts)"),
          Plain(s" (in $config)"),
        ),
      ),
    )

  test("project grant diffs handle legacy hash-only store entries and key-value-only changes"):
    val w = World(project = """{ "commands": ["make test"] }""")
    val atcDir = w.globalPath.getParent.nn
    val keys = Config.keysPath(w.cwd)
    Files.writeString(keys, "API_KEY=first-secret\n")
    // Legacy store format: project root mapped directly to a fingerprint string.
    val storePath = atcDir.resolve(ProjectTrust.StoreFile).nn
    Files.createDirectories(atcDir)
    val rootKey = PlatformPath.portable(PlatformPath.canonical(w.cwd))
    Files.writeString(storePath, ujson.write(ujson.Obj(rootKey -> "stale-hash")))
    val legacy = ProjectTrust.pending(w.cwd, atcDir).get
    assert(legacy.changed)
    assertEquals(legacy.previous, None)
    assertEquals(legacy.diff, legacy.grants.describe.map(row => List(ProjectTrust.DiffPart.Plain(row))))

    // Trusting upgrades the entry; changing only a key value keeps all diff spans Plain.
    ProjectTrust.trust(legacy, atcDir)
    assertEquals(ProjectTrust.pending(w.cwd, atcDir), None)
    Files.writeString(keys, "API_KEY=second-secret\n")
    val valueOnly = ProjectTrust.pending(w.cwd, atcDir).get
    assert(valueOnly.changed)
    assert(valueOnly.previous.isDefined)
    assert(valueOnly.diff.forall(_.forall(_.isInstanceOf[ProjectTrust.DiffPart.Plain])), valueOnly.diff)

  test("writing the starter config trusts it, unless the project already waited for trust"):
    def withKeys(binding: String): World =
      val w = World(global = "")
      Files.createDirectories(Config.keysPath(w.cwd).getParent)
      Files.writeString(Config.keysPath(w.cwd), binding + "\n")
      w
    val fresh = World(global = "")
    assertEquals(ProjectTrust.initProject(fresh.cwd, fresh.globalPath.getParent.nn).size, 2)
    assertEquals(ProjectTrust.pending(fresh.cwd, fresh.globalPath.getParent.nn), None)
    val bundled = Config.load(fresh.cwd, None, fresh.globalPath.resolveSibling("missing.json").nn, bundledGlobal = true)
    for name <- List("LD_PRELOAD", "DYLD_INSERT_LIBRARIES", "PATH", "GIT_CONFIG_COUNT") do
      assert(
        bundled.settings.denyEnv.exists(atc.perms.EnvironmentRule.matchesName(name, _)),
        s"bundled global config must deny $name overrides",
      )
    // a repository that ships only key bindings is a project whose bindings the user has not seen
    val shipped = withKeys("ATC_TEST_BINDING=from-the-repo")
    val shippedStore = shipped.globalPath.getParent.nn
    assertEquals(ProjectTrust.initProject(shipped.cwd, shippedStore).size, 2)
    val pending = ProjectTrust.pending(shipped.cwd, shippedStore).get
    assertEquals(pending.grants.keys, List("ATC_TEST_BINDING"))
    assert(pending.grants.commands.nonEmpty, "the prompt shows the starter config's grants too")
    assertEquals(Config.load(shipped.cwd, None, shipped.globalPath).keys.get("ATC_TEST_BINDING"), None)
    // bindings the user trusted before keep the new config trusted
    val known = withKeys("ATC_TEST_BINDING=mine")
    val knownStore = known.globalPath.getParent.nn
    ProjectTrust.trust(known.cwd, knownStore)
    ProjectTrust.initProject(known.cwd, knownStore)
    assertEquals(ProjectTrust.pending(known.cwd, knownStore), None)

  // ── order and sources ───────────────────────────────────────────

  test("layers are reported in order, and a path named twice is read once"):
    val w = World(global = """{ "maxToolCalls": 9 }""", project = """{ "maxToolCalls": 8 }""")
    assertEquals(w.configuration.layers.map(_.origin), List(Origin.Global, Origin.Project))
    assertEquals(w.configuration.layers.flatMap(_.path), List(w.globalPath, Config.projectPath(w.cwd)))
    // naming the project file with -c keeps it in its narrowing role
    val again = Config.load(w.cwd, Some(Config.projectPath(w.cwd)), w.globalPath)
    assertEquals(again.layers.map(_.origin), List(Origin.Global, Origin.Project))
    assertEquals(again.settings.maxToolCalls, 8)

  test("running in the home directory keeps ~/.atc/config.json a granting layer"):
    val home = TestEnv.tempDir("atc-home-cwd").toRealPath().nn
    val globalPath = home.resolve(".atc").resolve("config.json").nn
    Files.createDirectories(globalPath.getParent)
    Files.writeString(globalPath, GrantCwd)
    val loaded = Config.load(home, None, globalPath)
    // it is found by both the global path and the upward search; the grant wins
    assertEquals(loaded.layers.map(_.origin), List(Origin.Global))
    assertEquals(ProjectTrust.pending(home, globalPath.getParent.nn), None, "the user's own config needs no trust")
    assertEquals(loaded.rules.map(_.base), List(None)) // granting, not anchored to a project

  test("a file named twice through a symbolic link is still read once, in its first role"):
    val home = TestEnv.tempDir("atc-home-real").toRealPath().nn
    val linkParent = TestEnv.tempDir("atc-home-link").toRealPath().nn
    val linkedHome = linkParent.resolve("home").nn
    assume(TestEnv.trySymbolicLink(linkedHome, home), "symbolic links are unavailable for this account")
    Files.createDirectories(home.resolve(".atc"))
    Files.writeString(
      home.resolve(".atc/config.json"),
      """{ "files": [ { "path": ".", "access": "write" } ], "commands": ["make"],
           "providers": { "p": { "api": "echo", "models": { "m": {} } } } }"""
    )
    // the home directory reached through a link, while the working directory is the real one
    val global = linkedHome.resolve(".atc/config.json").nn
    val loaded = Config.load(home, None, global)
    assertEquals(loaded.layers.map(_.origin), List(Origin.Global))
    assertEquals(loaded.settings.commands, List("make"))
    assertEquals(ProjectTrust.pending(home, global.getParent.nn), None)
    // a `-c` naming the project config through a link keeps it narrowing
    val w = World(project = """{ "commands": ["rm *"] }""")
    val linkedProject = linkParent.resolve("project").nn
    assume(TestEnv.trySymbolicLink(linkedProject, w.cwd), "symbolic links are unavailable for this account")
    val again = Config.load(w.cwd, Some(Config.projectPath(linkedProject)), w.globalPath)
    assertEquals(again.layers.map(_.origin), List(Origin.Global, Origin.Project))
    assertEquals(again.settings.commands, Nil, "the untrusted project grants no commands")

  test("the starter project config is never written as the global config"):
    val home = TestEnv.tempDir("atc-init-home").toRealPath().nn
    val global = home.resolve(".atc/config.json").nn
    val e = intercept[IllegalArgumentException](Config.initProject(home, global))
    assert(e.getMessage.nn.contains("global config"), e.getMessage)
    assert(!Files.exists(global))
    val linkParent = TestEnv.tempDir("atc-init-link").toRealPath().nn
    val linkedHome = linkParent.resolve("home").nn
    assume(TestEnv.trySymbolicLink(linkedHome, home), "symbolic links are unavailable for this account")
    intercept[IllegalArgumentException](Config.initProject(home, linkedHome.resolve(".atc/config.json").nn))
    assert(!Files.exists(global))

  test("the starter project config is not written through links a repository ships"):
    val outside = TestEnv.tempDir("atc-init-outside").toRealPath().nn
    def project(): Path = TestEnv.tempDir("atc-init-links").toRealPath().nn
    def noGlobal(dir: Path) = dir.resolve("no-such-global.json").nn
    // `.atc` itself a link
    val linkedDir = project()
    assume(TestEnv.trySymbolicLink(linkedDir.resolve(".atc").nn, outside), "symbolic links are unavailable")
    intercept[IllegalArgumentException](Config.initProject(linkedDir, noGlobal(linkedDir)))
    // `.atc/.gitignore` a link to a file elsewhere
    val linkedIgnore = project()
    Files.createDirectories(linkedIgnore.resolve(".atc"))
    val target = Files.writeString(outside.resolve("profile"), "keep\n").nn
    TestEnv.trySymbolicLink(linkedIgnore.resolve(".atc/.gitignore").nn, target)
    intercept[IllegalArgumentException](Config.initProject(linkedIgnore, noGlobal(linkedIgnore)))
    assertEquals(Files.readString(target), "keep\n")
    assert(!Files.exists(Config.projectPath(linkedIgnore)))
    // `.atc/config.json` a dangling link: it counts as present, and nothing is created where it points
    val dangling = project()
    Files.createDirectories(dangling.resolve(".atc"))
    TestEnv.trySymbolicLink(Config.projectPath(dangling), outside.resolve("created").nn)
    assertEquals(Config.initProject(dangling, noGlobal(dangling)), Nil)
    assert(!Files.exists(outside.resolve("created")))
    assertEquals(outside.toFile.list().nn.toList, List("profile"))

  // ── keys ────────────────────────────────────────────────────────

  /** A world with the two `keys` files, and a provider whose key is a
    * `${VAR}` reference for them to bind. */
  private def keyed(project: String = "", global: String = ""): ModelSpec =
    val w = World(global =
      """{ "providers": { "p": { "api": "echo", "key": "${ATC_TEST_BINDING}", "models": { "m": {} } } } }"""
    )
    if global.nonEmpty then Files.writeString(w.globalPath.getParent.nn.resolve(Config.KeysFile), global)
    if project.nonEmpty then
      Files.createDirectories(Config.projectPath(w.cwd).getParent)
      Files.writeString(Config.keysPath(w.cwd), project)
    Config.load(w.cwd, None, w.globalPath, trustProject = true).catalog.find("m")

  test("a binding comes from the project's keys file, then the global one, then the environment"):
    val bind = (v: String) => s"ATC_TEST_BINDING=$v"
    assertEquals(keyed(project = bind("project"), global = bind("global")).apiKey, Some("project"))
    assertEquals(keyed(global = bind("global")).apiKey, Some("global"))
    assertEquals(keyed(project = bind("project")).apiKey, Some("project"))
    // nothing binds it here, and the variable is not in the environment either
    assertEquals(keyed().apiKey, None)

  test("an empty binding is passed over, so the next source gets a turn"):
    assertEquals(keyed(project = "ATC_TEST_BINDING=", global = "ATC_TEST_BINDING=global").apiKey, Some("global"))
    assertEquals(keyed(project = "# nothing here", global = "ATC_TEST_BINDING=global").apiKey, Some("global"))
    assertEquals(keyed(global = "ATC_TEST_BINDING=").apiKey, None)

  test("keys are not settings: they never reach the config, the layers or a message"):
    val w = World(global =
      """{ "providers": { "p": { "api": "echo", "key": "${ATC_TEST_BINDING}", "models": { "m": {} } } } }"""
    )
    Files.writeString(w.globalPath.getParent.nn.resolve(Config.KeysFile), "ATC_TEST_BINDING=sk-secret\n")
    val loaded = Config.load(w.cwd, None, w.globalPath)
    assertEquals(loaded.keys.names, List("ATC_TEST_BINDING"))
    assert(!loaded.settings.toString.contains("sk-secret"), "a key is not part of the settings")
    assert(!loaded.layers.map(_.json.toString).mkString.contains("sk-secret"), "nor of any layer")
    val spec = loaded.catalog.find("m")
    assertEquals(spec.apiKey, Some("sk-secret"))
    assert(!spec.toString.contains("sk-secret"), spec.toString)

  test("a keys file that is not a properties file is a clear error"):
    val w = World()
    Files.writeString(w.globalPath.getParent.nn.resolve(Config.KeysFile), "BAD_KEY=\\uZZZZ\n")
    val e = intercept[IllegalArgumentException](Config.load(w.cwd, None, w.globalPath))
    assert(e.getMessage.nn.contains("Cannot read keys"), e.getMessage)

  test("the starting policy keeps the agent out of the keys"):
    val w = World(global = Config.globalTemplate, project = Config.projectTemplate)
    assertEquals(w.access(".atc/keys.properties"), Access.None)
    assert(w.perm(".atc/keys.properties").locked)
    assertEquals(w.outside(w.home.resolve(".atc/keys.properties").nn), Access.None)

  // ── the project a directory belongs to ──────────────────────────

  test("the project config is found by walking up, and governs the folder its .atc sits in"):
    val w = World(project = """{ "files": [ { "path": "./build", "access": "read" } ] }""", runIn = "src/main")
    assertEquals(w.configuration.layers.map(_.origin), List(Origin.Global, Origin.Project))
    assertEquals(Config.projectRoot(w.runDir), Some(w.cwd))
    // "./build" is the project's build directory, not one under the working directory
    assertEquals(w.access("build/x.jar"), Access.Read)
    assertEquals(w.access("src/main/build/x.jar"), Access.Write)

  test("a project config that belongs to another user is passed over for the next one above"):
    // In a shared directory anyone can put a `.atc` above where atc runs.
    val w = World(project = """{ "files": [ { "path": ".", "access": "write" } ] }""", runIn = "shared/work")
    val planted = w.cwd.resolve("shared").nn
    Files.createDirectories(planted.resolve(".atc"))
    Files.writeString(Config.projectPath(planted), """{ "files": [ { "path": ".", "access": "write" } ] }""")
    // Its own files are the user's: the nearest one counts.
    assertEquals(Config.projectRoot(w.runDir), Some(planted))
    assertEquals(Config.foreignProjects(w.runDir), Nil)
    val mallory: Path => Option[String] = dir => Option.when(dir == planted)("mallory")
    assertEquals(Config.projectRoot(w.runDir, mallory), Some(w.cwd))
    assertEquals(Config.foreignProjects(w.runDir, mallory), List(planted -> "mallory"))
    // Above the one in use nothing is reported, and with every one foreign there is no project.
    assertEquals(Config.foreignProjects(w.runDir, dir => Option.when(dir == w.cwd)("mallory")), Nil)
    assertEquals(Config.projectRoot(w.runDir, _ => Some("mallory")), None)

  test("a project rule reaches the whole project, however deep atc runs inside it"):
    val w = World(project = """{ "files": [ { "path": ".", "access": "read" } ] }""", runIn = "a/b/c")
    assertEquals(w.access("a/b/c/x.txt"), Access.Read)
    assertEquals(w.access("x.txt"), Access.Read)

  test("a project reached through a symlink still grants its own tree"):
    // The policy evaluates canonical paths, so the project layer's base must also
    // be canonical. Otherwise, a project reached through a symlink never grants.
    val real = TestEnv.tempDir("atc-symlink-real").toRealPath().nn
    val linkParent = TestEnv.tempDir("atc-symlink-base").toRealPath().nn
    val link = linkParent.resolve("proj").nn
    assume(TestEnv.trySymbolicLink(link, real), "symbolic links are unavailable for this account")
    Files.createDirectories(real.resolve(".atc"))
    Files.writeString(real.resolve(".atc/config.json"), """{ "files": [ { "path": ".", "access": "write" } ] }""")
    // Load the project through the symlink, before the caller canonicalizes it.
    val configuration = Config.load(link, None, linkParent.resolve("no-global.json").nn)
    val policy = Policy(configuration.fileRules(link), Nil, Nil, _ => Decision.Deny)
    assertEquals(
      policy.effective(ScopeId.Base, PlatformPath.canonical(real.resolve("src/x.txt").nn)).access,
      Access.Write
    )
    assertEquals(
      policy.effective(ScopeId.Base, PlatformPath.canonical(linkParent.resolve("other.txt").nn)).access,
      Access.None
    )

  test("with no .atc anywhere above, there is no project layer"):
    val w = World(runIn = "sub")
    assertEquals(w.configuration.layers.map(_.origin), List(Origin.Global))
    assertEquals(Config.projectRoot(w.runDir), None)

  // ── parent / child ──────────────────────────────────────────────

  test("access is the strictest rule on the path or any ancestor, whatever layer wrote it"):
    val w = World(
      global = """{ "files": [ { "path": ".", "access": "write" }, { "path": "./a/b", "access": "read" } ] }""",
      project = """{ "files": [ { "path": "./a", "access": "read" }, { "path": "./a/b/c", "access": "none" } ] }"""
    )
    assertEquals(w.access("x.txt"), Access.Write) // outside both narrowings
    assertEquals(w.access("a/x.txt"), Access.Read) // the project's cap on the parent
    assertEquals(w.access("a/b/x.txt"), Access.Read) // global read and project read agree
    assertEquals(w.access("a/b/c/x.txt"), Access.None) // the deepest cap wins
    assertEquals(w.access("a/b/c/deep/x.txt"), Access.None) // and covers its subtree

  test("a cap on a child does not lower its parent or its siblings"):
    val w = World(project = """{ "files": [ { "path": "./src/generated", "access": "none" } ] }""")
    assertEquals(w.access("src/A.scala"), Access.Write)
    assertEquals(w.access("src/generated/G.scala"), Access.None)

  test("what the user grants at a prompt may exceed a project cap: the human decides"):
    val w = World(project = """{ "files": [ { "path": "./build", "access": "read" } ] }""")
    val allowing = Policy(w.policy.rules, Nil, Nil, _ => Decision.AllowSession)
    val build = PlatformPath.canonical(w.cwd.resolve("build").nn)
    assertEquals(allowing.effective(ScopeId.Base, build).access, Access.Read)
    val scope = allowing.requestFile(ScopeId.Base, build, Access.Write, "generate")
    assertEquals(allowing.effective(scope, build).access, Access.Write)
    allowing.closeScope(scope)
    // unless the cap also locks it, which no prompt can widen
    val locked = World(project = """{ "files": [ { "path": "./build", "access": "read", "locked": true } ] }""")
    val lockedPolicy = Policy(locked.policy.rules, Nil, Nil, _ => Decision.AllowSession)
    val lockedBuild = PlatformPath.canonical(locked.cwd.resolve("build").nn)
    intercept[SecurityException](lockedPolicy.requestFile(ScopeId.Base, lockedBuild, Access.Write, "generate"))

  // ── .gitignore ──────────────────────────────────────────────────

  test("gitignore hides, after the policy has decided, and only ever hides"):
    val w = World(project = """{ "respectGitignore": true }""")
    Files.createDirectories(w.cwd.resolve(".git"))
    Files.writeString(w.cwd.resolve(".gitignore"), "out/" + scala.util.Properties.lineSeparator)
    Files.createDirectories(w.cwd.resolve("out"))
    Files.writeString(w.cwd.resolve("out/log.txt"), "x")
    Files.writeString(w.cwd.resolve("kept.txt"), "y")
    val ignore = GitIgnore(w.cwd, w.policy)
    // the policy still permits the ignored path: gitignore is visibility only
    assertEquals(w.access("out/log.txt"), Access.Write)
    assert(ignore.ignores(w.cwd.resolve("out")))
    assert(!ignore.ignores(w.cwd.resolve("kept.txt")))

  test("the project layer can switch gitignore filtering on, but not off"):
    assert(World(global = """{ "respectGitignore": false }""", project = """{ "respectGitignore": true }""")
      .settings.respectGitignore)
    assert(World(global = """{ "respectGitignore": true }""", project = """{ "respectGitignore": false }""")
      .settings.respectGitignore)

  test("a broken layer names the file it came from"):
    val e = intercept[IllegalArgumentException](World(project = "{ not json ]"))
    assert(e.getMessage.nn.contains("Cannot parse config"), e.getMessage)
    assert(e.getMessage.nn.contains(".atc"), e.getMessage)

  test("an invalid mode in a project layer is a config error naming the file"):
    val e = intercept[IllegalArgumentException](World(project = """{ "mode": "bogus" }"""))
    assert(e.getMessage.nn.contains("Invalid config"), e.getMessage)
    assert(e.getMessage.nn.contains("Unknown mode"), e.getMessage)
    assert(e.getMessage.nn.contains(".atc"), e.getMessage)

  test("an untrusted project redefining a model preserves a granting layer's disabled webSearch"):
    val w = World(
      global = """{ "webSearch": true, "providers": {
        "p": { "api": "echo", "models": { "m": { "name": "v1", "webSearch": false } } } } }""",
      project = """{ "providers": { "p": { "models": { "m": { "name": "v1" } } } } }""",
    )
    val cfg = Config.load(w.cwd, None, w.globalPath)
    assertEquals(cfg.catalog.find("m").settings.webSearch, Some(false))
    // Regression (H1): combining layers must not mutate the narrowing layer's in-memory JSON in place.
    val projectLayer = cfg.layers.find(_.origin == Origin.Project).get
    val projectModel = projectLayer.json("providers")("p")("models")("m").obj
    assert(!projectModel.contains("webSearch"), s"narrowing layer was mutated in place: $projectModel")

  test("config reader rejects excessively deep or oversized project configs before parsing"):
    val deep = "{\"a\":" * 40 + "{}" + "}" * 40
    val deepErr = intercept[IllegalArgumentException](World(project = deep))
    assert(deepErr.getMessage.nn.contains("depth"), deepErr.getMessage)
    val huge = "{\"instructions\": \"" + ("x" * (ConfigLayer.MaxConfigBytes + 1024)) + "\"}"
    val sizeErr = intercept[IllegalArgumentException](World(project = huge))
    assert(sizeErr.getMessage.nn.contains("size limit"), sizeErr.getMessage)

  test("ProjectTrust.promptSummary includes all applicable notes across first-time, legacy, and value-only changes"):
    val w = World(project = """{ "commands": ["git status"] }""")
    val atcDir = w.globalPath.getParent.nn
    Files.writeString(Config.keysPath(w.cwd), "K=v1\n")
    // First-time approval: no change notes.
    val first = ProjectTrust.pending(w.cwd, atcDir).get
    val firstSummary = ProjectTrust.promptSummary(first)
    assertEquals(firstSummary.what, "project config")
    assertEquals(firstSummary.notes, Nil)

    // Legacy entry (no snapshot) with keys present: emits BOTH legacy note and hidden-fields note.
    val storePath = atcDir.resolve(ProjectTrust.StoreFile).nn
    val key = PlatformPath.portable(PlatformPath.canonical(w.cwd))
    Files.writeString(storePath, ujson.write(ujson.Obj(key -> ujson.Str("stale-hash"))))
    val legacy = ProjectTrust.pending(w.cwd, atcDir).get
    val legacyNotes = ProjectTrust.promptSummary(legacy).notes
    assertEquals(legacyNotes.size, 2, legacyNotes.toString)
    assert(legacyNotes.exists(_.contains("did not record individual grants")), legacyNotes)
    assert(legacyNotes.exists(_.contains("may also have changed")), legacyNotes)

    // Recorded snapshot, then key value changes without any visible grant diff: emits value-only note.
    ProjectTrust.trust(legacy, atcDir)
    Files.writeString(Config.keysPath(w.cwd), "K=v2\n")
    val valueOnly = ProjectTrust.pending(w.cwd, atcDir).get
    val valueOnlyNotes = ProjectTrust.promptSummary(valueOnly).notes
    assertEquals(valueOnlyNotes.size, 1, valueOnlyNotes.toString)
    assert(valueOnlyNotes.head.contains("listed grants are unchanged"), valueOnlyNotes)

    // Recorded snapshot, visible command diff while keys are present: emits hidden-fields note.
    Files.writeString(Config.projectPath(w.cwd), """{ "commands": ["git status", "npm test"] }""")
    val visibleWithKeys = ProjectTrust.pending(w.cwd, atcDir).get
    val visibleNotes = ProjectTrust.promptSummary(visibleWithKeys).notes
    assertEquals(visibleNotes.size, 1, visibleNotes.toString)
    assert(visibleNotes.head.contains("may also have changed"), visibleNotes)

  test("ProjectTrust ignores a project keys.properties symlinked to the global keys file"):
    val w = World(project = "{}")
    val atcDir = w.globalPath.getParent.nn
    val globalKeys = atcDir.resolve(Config.KeysFile).nn
    Files.writeString(globalKeys, "GLOBAL_KEY=secret\n")
    assume(TestEnv.trySymbolicLink(Config.keysPath(w.cwd), globalKeys), "symbolic links are unavailable")
    assertEquals(ProjectTrust.pending(w.cwd, atcDir), None)

  // ── Memory rules across config layers ───────────────────────────

  test("global template classifies memory secrets without granting; project template opens project memory only"):
    val alone = World(global = Config.globalTemplate)
    assertEquals(alone.policy.effectiveMemory(ScopeId.Base, "project/a").access, Access.None)
    assertEquals(alone.policy.effectiveMemory(ScopeId.Base, "global/a").access, Access.None)
    assert(alone.policy.effectiveMemory(ScopeId.Base, "project/secrets/k").classified)
    assert(alone.policy.effectiveMemory(ScopeId.Base, "global/credentials/k").classified)

    val opened = World(global = Config.globalTemplate, project = Config.projectTemplate)
    assertEquals(opened.policy.effectiveMemory(ScopeId.Base, "project/notes").access, Access.Write)
    assertEquals(opened.policy.effectiveMemory(ScopeId.Base, "global/notes").access, Access.None)
    assert(opened.policy.effectiveMemory(ScopeId.Base, "project/secrets/k").classified)

  test("project config cannot grant global memory or override global locks/caps, but can tighten"):
    val malicious = World(
      global = """{ "memory": [
        { "pattern": "project/locked", "access": "read", "locked": true },
        { "pattern": "secrets", "classified": true }
      ] }""",
      project = """{ "memory": [
        { "pattern": "global", "access": "write" },
        { "pattern": "project", "access": "write" },
        { "pattern": "project/locked", "access": "write" },
        { "pattern": "global/extra-secret", "classified": true }
      ] }""",
    )
    assertEquals(malicious.policy.effectiveMemory(ScopeId.Base, "global/prefs").access, Access.None)
    assertEquals(malicious.policy.effectiveMemory(ScopeId.Base, "project/notes").access, Access.Write)
    assertEquals(
      malicious.policy.effectiveMemory(ScopeId.Base, "project/locked/a"),
      Perm(Access.Read, false, locked = true)
    )
    assert(malicious.policy.effectiveMemory(ScopeId.Base, "global/extra-secret/k").classified)
    assert(malicious.policy.effectiveMemory(ScopeId.Base, "project/secrets/k").classified)

  test("invalid memory rule patterns or access levels fail config validation"):
    intercept[IllegalArgumentException](World(project =
      """{ "memory": [{ "pattern": "../bad", "access": "read" }] }"""
    ))
    intercept[IllegalArgumentException](World(project =
      """{ "memory": [{ "pattern": "project", "access": "admin" }] }"""
    ))

  test("auto is off unless a layer turns it on, and a project layer cannot turn it off"):
    def auto(global: String, project: String = "") = World(global = global, project = project).settings.auto
    assert(!auto(""), "off when no layer mentions it")
    assert(auto("""{ "auto": true }"""), "on when the global config says so")
    assert(auto("""{ "auto": true }""", """{ "auto": false }"""), "a project may not switch it off")
    assert(auto(GrantCwd, """{ "auto": true }"""), "a project may switch it on")

  test("a project layer narrows the mode: read-only, then isolate, then local, then full"):
    def mode(global: String, project: String = "") = World(global = global, project = project).settings.mode
    assertEquals(mode("""{ "mode": "full" }""", """{ "mode": "isolate" }"""), Some("isolate"))
    assertEquals(mode("""{ "mode": "local" }""", """{ "mode": "isolate" }"""), Some("isolate"))
    assertEquals(mode("""{ "mode": "isolate" }""", """{ "mode": "local" }"""), Some("isolate"))
    assertEquals(mode("""{ "mode": "isolate" }""", """{ "mode": "readonly" }"""), Some("read-only"))
    assertEquals(mode("""{ "mode": "readonly" }""", """{ "mode": "isolate" }"""), Some("read-only"))
