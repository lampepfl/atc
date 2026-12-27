package atc.config

import atc.TestEnv
import atc.perms.*
import atc.platform.Platform

import java.nio.file.{Files, Path}

/** "Always allow in this project": what a saved grant writes to the project config, when
  * it cannot be saved, and how it interacts with project trust, symlinks and rollbacks.
  * The global directory is a temporary one, so trust records stay out of the real `~/.atc`. */
class ProjectRulesSuite extends munit.FunSuite:
  private def dirs(): (Path, Path) =
    val project = TestEnv.tempDir("atc-rules-project").toRealPath().nn
    val global = TestEnv.tempDir("atc-rules-global").toRealPath().nn
    (project, global)
  private def config(project: Path): String = Files.readString(project.resolve(".atc/config.json")).nn
  private def json(project: Path): ujson.Value = ujson.read(config(project))
  private val readPerm = Perm(Access.Read, classified = false)

  test("saving commands and hosts creates the project config if missing and keeps it trusted"):
    val (project, global) = dirs()
    val note = ProjectRules.save(project, ExecRequest(List("npm test", "sbt compile"), "run tests"), global)
    assert(note.contains("saved to "), note)
    assertEquals(json(project)("commands").arr.map(_.str).toList, List("npm test", "sbt compile"))
    assertEquals(ProjectTrust.pending(project, global), None, "the user just approved these commands")

    // Saving again from a subdirectory finds the enclosing project and keeps existing entries.
    val sub = Files.createDirectories(project.resolve("sub/dir")).nn
    ProjectRules.save(sub, ExecRequest(List("npm test", "NODE_ENV=test npm test"), "with env"), global)
    assertEquals(
      json(project)("commands").arr.map(_.str).toList,
      List("npm test", "sbt compile", "NODE_ENV=test npm test"),
    )
    assertEquals(ProjectTrust.pending(project, global), None)

    // Saving hosts appends a hosts list and reloads cleanly through Config.load.
    ProjectRules.save(project, NetRequest(List("api.github.com"), "check PRs"), global)
    assertEquals(json(project)("hosts").arr.map(_.str).toList, List("api.github.com"))
    assertEquals(ProjectTrust.pending(project, global), None)
    val loaded = Config.load(project, None, global.resolve("config.json").nn, bundledGlobal = true)
    assert(loaded.settings.commands.contains("NODE_ENV=test npm test"), loaded.settings.commands.toString)
    assert(loaded.settings.hosts.contains("api.github.com"), loaded.settings.hosts.toString)

  test("saving keeps a hand-formatted config's layout and blank lines intact"):
    val (project, global) = dirs()
    val original =
      "{\n  \"files\": [\n    { \"path\": \".\", \"access\": \"write\" }\n  ],\n\n  \"hosts\": [\n    \"docs.scala-lang.org\",\n\n    \"go.dev\"\n  ]\n}\n"
    Files.createDirectories(project.resolve(".atc"))
    Files.writeString(project.resolve(".atc/config.json"), original)
    ProjectTrust.trust(project, global)
    ProjectRules.save(project, NetRequest(List("pypi.org"), "fetch metadata"), global)
    assertEquals(config(project), original.replace("\"go.dev\"\n", "\"go.dev\", \"pypi.org\"\n"))
    assertEquals(ProjectTrust.pending(project, global), None)

  test("a file grant inside the project becomes a ./-anchored rule and reloads with Policy"):
    val (project, global) = dirs()
    val src = Files.createDirectories(project.resolve("src")).nn
    ProjectRules.save(project, FileRequest(src, Access.Write, readPerm, "edit"), global)
    assertEquals(json(project)("files").arr.toList, List(ujson.Obj("path" -> "./src", "access" -> "write")))

    // Appending a second file grant to a multi-line files array aligns it on a new line.
    val original = "{\n  \"files\": [\n    { \"path\": \"./src\", \"access\": \"write\" }\n  ]\n}\n"
    Files.writeString(project.resolve(".atc/config.json"), original)
    val docs = Files.createDirectories(project.resolve("docs")).nn
    ProjectRules.save(project, FileRequest(docs, Access.Read, Perm(Access.None, false), "read docs"), global)
    assertEquals(
      config(project),
      "{\n  \"files\": [\n    { \"path\": \"./src\", \"access\": \"write\" },\n    { \"path\": \"./docs\", \"access\": \"read\" }\n  ]\n}\n",
    )

    // Saving the project root itself writes `.`; stricter rules below it (./docs, .atc) remain capped.
    ProjectRules.save(project, FileRequest(project, Access.Write, Perm(Access.None, false), "write root"), global)
    assert(json(project)("files").arr.contains(ujson.Obj("path" -> ".", "access" -> "write")))
    val loaded = Config.load(project, None, global.resolve("config.json").nn, bundledGlobal = true)
    val policy = Policy(loaded.fileRules(project), Nil, Nil, _ => Decision.Deny)
    assertEquals(policy.effective(ScopeId.Base, src.resolve("Main.scala")).access, Access.Write)
    assertEquals(policy.effective(ScopeId.Base, docs.resolve("guide.md")).access, Access.Read)
    assertEquals(policy.effective(ScopeId.Base, project.resolve("README.md")).access, Access.Write)
    assertEquals(policy.effective(ScopeId.Base, project.resolve(".atc/config.json")).access, Access.None)

  test("ineligible file grants are not offered and are refused on save"):
    val (project, global) = dirs()
    val outside = TestEnv.tempDir("atc-rules-outside").toRealPath().nn
    val git = project.resolve(".git").nn
    val atcDir = project.resolve(".atc").nn
    val atcFile = project.resolve(".atc/config.json").nn
    val globby = project.resolve("a[1]").nn
    val braces = project.resolve("a{1,2}").nn
    // Windows refuses trailing spaces and control characters in `Path` itself before `ProjectRules` sees them.
    val unixOnly =
      if Platform.isWindows then Nil
      else
        List(
          FileRequest(project.resolve("dir ").nn, Access.Read, readPerm, "trailing space"),
          FileRequest(project.resolve("bad\tname").nn, Access.Read, readPerm, "control"),
        )
    val ineligible = List(
      FileRequest(outside, Access.Read, readPerm, "outside"),
      FileRequest(git, Access.Write, readPerm, "capped", ceiling = Access.Read),
      FileRequest(atcDir, Access.Write, readPerm, "atc dir"),
      FileRequest(atcFile, Access.Read, readPerm, "atc file"),
      FileRequest(globby, Access.Read, readPerm, "glob"),
      FileRequest(braces, Access.Read, readPerm, "braces"),
    ) ++ unixOnly
    ineligible.foreach: req =>
      assertEquals(ProjectRules.plan(project, req, global), None, req.reason)
      intercept[IllegalStateException](ProjectRules.save(project, req, global))

  test("saving to an untrusted project does not trust what it already grants"):
    val (project, global) = dirs()
    Files.createDirectories(project.resolve(".atc"))
    Files.writeString(project.resolve(".atc/config.json"), """{ "commands": ["make deploy"] }""")
    val note = ProjectRules.save(project, ExecRequest(List("make test"), "test"), global)
    assert(note.contains("once you trust the project"), note)
    assert(ProjectTrust.pending(project, global).isDefined, "still untrusted")
    assertEquals(json(project)("commands").arr.map(_.str).toList, List("make deploy", "make test"))

    // An untrusted keys.properties alone also stays untrusted when a config.json is created beside it.
    val (keyProject, keyGlobal) = dirs()
    Files.createDirectories(keyProject.resolve(".atc"))
    Files.writeString(keyProject.resolve(".atc/keys.properties"), "API_KEY=secret\n")
    val keyNote = ProjectRules.save(keyProject, ExecRequest(List("make test"), "test"), keyGlobal)
    assert(keyNote.contains("once you trust the project"), keyNote)
    assert(ProjectTrust.pending(keyProject, keyGlobal).isDefined, "keys.properties must remain untrusted")

    // Saving a file rule in an untrusted project still works without trusting commands, and needs no trust caveat.
    val src = Files.createDirectories(project.resolve("src")).nn
    val fileNote = ProjectRules.save(project, FileRequest(src, Access.Write, readPerm, "edit"), global)
    assert(!fileNote.contains("once you trust"), fileNote)
    assert(ProjectTrust.pending(project, global).isDefined, "commands remain untrusted")

  test("nothing is saved in the home directory or inside ~/.atc, but nested projects under ~ work"):
    val (home, _) = dirs()
    val globalDir = home.resolve(".atc").nn
    Files.createDirectories(globalDir)
    val globalCfg = """{ "commands": ["ls"] }"""
    Files.writeString(globalDir.resolve("config.json"), globalCfg)

    // In `~` itself and inside `~/.atc`, nothing is offered or written.
    assertEquals(ProjectRules.plan(home, ExecRequest(List("npm test"), "test"), globalDir), None)
    assertEquals(ProjectRules.plan(globalDir, ExecRequest(List("npm test"), "test"), globalDir), None)
    val skillsSub = Files.createDirectories(globalDir.resolve("skills")).nn
    assertEquals(ProjectRules.plan(skillsSub, ExecRequest(List("npm test"), "test"), globalDir), None)

    // A new project nested inside `~` creates its own `.atc/config.json` and never touches `~/.atc/config.json`.
    val nested = Files.createDirectories(home.resolve("work/app")).nn
    val planned = ProjectRules.plan(nested, ExecRequest(List("npm test"), "test"), globalDir)
    assertEquals(planned.map(_.config), Some(nested.resolve(".atc/config.json").nn))
    ProjectRules.save(nested, ExecRequest(List("npm test"), "test"), globalDir)
    assertEquals(json(nested)("commands").arr.map(_.str).toList, List("npm test"))
    assertEquals(Files.readString(globalDir.resolve("config.json")), globalCfg)
    assertEquals(ProjectTrust.pending(nested, globalDir), None)

  test("symlinked .atc or .atc/config.json (live or dangling) is neither offered nor written"):
    val (victimDir, global) = dirs()
    val victim = victimDir.resolve("victim.json").nn
    Files.writeString(victim, """{ "commands": ["kept"] }""")

    // Live symlink for .atc/config.json
    val linkedFileProject = TestEnv.tempDir("atc-rules-link-file").toRealPath().nn
    Files.createDirectories(linkedFileProject.resolve(".atc"))
    assume(TestEnv.trySymbolicLink(linkedFileProject.resolve(".atc/config.json"), victim), "symlinks unavailable")
    assertEquals(ProjectRules.plan(linkedFileProject, ExecRequest(List("npm test"), "t"), global), None)
    val errFile = intercept[IllegalArgumentException](
      ProjectRules.save(linkedFileProject, ExecRequest(List("npm test"), "t"), global)
    )
    assert(errFile.getMessage.nn.contains("symbolic link"), errFile.getMessage)
    assertEquals(Files.readString(victim), """{ "commands": ["kept"] }""")

    // Dangling symlink for .atc/config.json
    val danglingTarget = victimDir.resolve("does-not-exist.json").nn
    val danglingProject = TestEnv.tempDir("atc-rules-dangling").toRealPath().nn
    Files.createDirectories(danglingProject.resolve(".atc"))
    Files.createSymbolicLink(danglingProject.resolve(".atc/config.json"), danglingTarget)
    assertEquals(ProjectRules.plan(danglingProject, ExecRequest(List("npm test"), "t"), global), None)
    intercept[IllegalArgumentException](
      ProjectRules.save(danglingProject, ExecRequest(List("npm test"), "t"), global)
    )
    assert(!Files.exists(danglingTarget))

    // Symlinked .atc directory
    val linkedDirProject = TestEnv.tempDir("atc-rules-link-dir").toRealPath().nn
    Files.createSymbolicLink(linkedDirProject.resolve(".atc"), victimDir)
    assertEquals(ProjectRules.plan(linkedDirProject, ExecRequest(List("npm test"), "t"), global), None)
    intercept[IllegalArgumentException](
      ProjectRules.save(linkedDirProject, ExecRequest(List("npm test"), "t"), global)
    )
    assert(!Files.exists(victimDir.resolve("config.json")))

  test("a malformed config disables the save option without throwing and is not corrupted"):
    val (project, global) = dirs()
    Files.createDirectories(project.resolve(".atc"))
    Files.writeString(project.resolve(".atc/config.json"), "{ invalid json")
    assertEquals(ProjectRules.plan(project, ExecRequest(List("npm test"), "test"), global), None)

    Files.writeString(project.resolve(".atc/config.json"), """{ "commands": "not-a-list" }""")
    assertEquals(ProjectRules.plan(project, ExecRequest(List("npm test"), "test"), global), None)

  test("saving is idempotent if a grant is already present and works with narrowing provider layers"):
    val (project, global) = dirs()
    Files.createDirectories(project.resolve(".atc"))
    // Narrowing project config adding a model to a global provider without repeating `api`.
    Files.writeString(
      project.resolve(".atc/config.json"),
      """{ "providers": { "openai": { "models": { "fast": { "name": "gpt-5-mini" } } } } }""",
    )
    ProjectRules.save(project, ExecRequest(List("npm test"), "test"), global)
    assertEquals(json(project)("commands").arr.map(_.str).toList, List("npm test"))
    assertEquals(ProjectRules.plan(project, ExecRequest(List("npm test"), "test"), global), None)
    val second = ProjectRules.save(project, ExecRequest(List("npm test"), "test"), global)
    assert(second.contains("already in "), second)
    assertEquals(json(project)("commands").arr.map(_.str).toList, List("npm test"))

  test("a trust-store write failure rolls back the project config cleanly"):
    val (project, global) = dirs()
    // Make `trusted-projects.json` a directory so recording trust fails with an IOException.
    Files.createDirectories(global.resolve(ProjectTrust.StoreFile))

    // Roll back a brand-new .atc/config.json (and newly created .atc).
    intercept[Exception](ProjectRules.save(project, ExecRequest(List("npm test"), "test"), global))
    assert(!Files.exists(project.resolve(".atc/config.json")))
    assert(!Files.exists(project.resolve(".atc")))

    // Roll back an edit to an existing .atc/config.json.
    val original = """{ "files": [{ "path": ".", "access": "write" }] }"""
    Files.createDirectories(project.resolve(".atc"))
    Files.writeString(project.resolve(".atc/config.json"), original)
    intercept[Exception](ProjectRules.save(project, ExecRequest(List("npm test"), "test"), global))
    assertEquals(config(project), original)

  test("displayTarget shortens paths under cwd and keeps ancestor configs readable"):
    val (project, _) = dirs()
    val sub = Files.createDirectories(project.resolve("sub")).nn
    val cfg = project.resolve(".atc/config.json").nn
    assertEquals(ProjectRules.displayTarget(project, cfg), ".atc/config.json")
    assert(ProjectRules.displayTarget(sub, cfg).endsWith("/.atc/config.json"))

  test("MemoryRequest saves project memory rules and rejects global or capped-below requests"):
    val (project, global) = dirs()
    val noPerm = Perm(Access.None, classified = false)
    val projReq = MemoryRequest("project/notes", Access.Write, noPerm, "store project notes")
    val globalReq = MemoryRequest("global/prefs", Access.Read, noPerm, "read global prefs")
    val cappedReq = MemoryRequest("project/ro", Access.Write, Perm(Access.Read, false), "capped", ceiling = Access.Read)

    assert(ProjectRules.plan(project, projReq, global).isDefined)
    assertEquals(ProjectRules.plan(project, globalReq, global), None)
    assertEquals(ProjectRules.plan(project, cappedReq, global), None)

    val note = ProjectRules.save(project, projReq, global)
    assert(note.contains("saved to "), note)
    assertEquals(
      json(project)("memory").arr.toList,
      List(ujson.Obj("pattern" -> "project/notes", "access" -> "write")),
    )
    // Saving a project memory rule does not trigger ProjectTrust (stays project-scoped).
    assertEquals(ProjectTrust.pending(project, global), None)
    assertEquals(ProjectRules.plan(project, projReq, global), None)

  test("NetRequest saves canonical URL prefixes to hosts, deduplicates equivalents, and reloads into Policy"):
    val (project, global) = dirs()
    val urlReq = NetRequest(
      List("HTTPS://GitHub.COM:443/lampepfl/atc/", "https://raw.githubusercontent.com/lampepfl/atc/"),
      "read ATC repo",
    )
    val note = ProjectRules.save(project, urlReq, global)
    assert(note.contains("saved to "), note)
    assertEquals(
      json(project)("hosts").arr.map(_.str).toList,
      List("https://github.com/lampepfl/atc", "https://raw.githubusercontent.com/lampepfl/atc"),
    )
    assertEquals(ProjectTrust.pending(project, global), None)
    // Canonical equivalent is recognized as already present.
    assertEquals(
      ProjectRules.plan(project, NetRequest(List("https://github.com/lampepfl/atc/**"), "again"), global),
      None,
    )
    // Reloading via Config.load enforces the saved URL prefixes (and blocks other GitHub repos).
    val loaded = Config.load(project, None, global.resolve("config.json").nn, bundledGlobal = true)
    val policy = Policy(Nil, Nil, loaded.settings.hosts, _ => Decision.Deny)
    assert(policy.urlAllowed(ScopeId.Base, "https://github.com/lampepfl/atc/issues/63"))
    assert(policy.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/lampepfl/atc/main/README.md"))
    assert(!policy.urlAllowed(ScopeId.Base, "https://github.com/other/repo"))
    assert(!policy.urlAllowed(ScopeId.Base, "https://raw.githubusercontent.com/other/repo/main/README.md"))
    // Invalid network patterns are not offered and fail to save.
    val badReq = NetRequest(List("https://github.com/lampepfl/../evil"), "bad")
    assertEquals(ProjectRules.plan(project, badReq, global), None)
    intercept[IllegalStateException](ProjectRules.save(project, badReq, global))
