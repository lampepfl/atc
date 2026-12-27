package atc.skills

import atc.{Cli, ReplAssertions, SessionCore, TestEnv}
import atc.agent.ToolOutput
import atc.commands.SlashCommand
import atc.lib.Skill as LibSkill
import atc.perms.{Decision, Mode}
import atc.platform.Platform

import java.nio.file.Files
import scala.util.Using

class SkillsSuite extends munit.FunSuite, ReplAssertions:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")

  test("loads global and project skills from both <name>/SKILL.md and flat <name>.md, expanding $ARGUMENTS"):
    val globalDir = TestEnv.tempDir("atc-skill-global")
    val projectRoot = TestEnv.tempDir("atc-skill-project")
    val globalReviewDir = Files.createDirectories(globalDir.resolve("skills/review")).nn
    val projectSkills = Files.createDirectories(projectRoot.resolve(".atc/skills")).nn

    // Standard folder layout: ~/.atc/skills/<name>/SKILL.md
    Files.writeString(
      globalReviewDir.resolve("SKILL.md"),
      """---
        |name: review
        |description: Review staged git changes carefully
        |---
        |Review the current git diff focusing on $ARGUMENTS.
        |""".stripMargin,
    )
    // Flat file layout: .atc/skills/<name>.md
    Files.writeString(
      projectSkills.resolve("deploy-check.md"),
      """# Check deployment readiness
        |Verify migrations and release notes.
        |""".stripMargin,
    )

    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    assertEquals(loaded.map(_.name), List("deploy-check", "review"))

    val review = loaded.find(_.name == "review").get
    assertEquals(review.description, "Review staged git changes carefully")
    assertEquals(review.usage, "/review [args]")
    assertEquals(review.helpDescription, "Review staged git changes carefully")
    assertEquals(review.expand("security"), "Review the current git diff focusing on security.")
    assertEquals(review.expand(""), "Review the current git diff focusing on .")

    val deploy = loaded.find(_.name == "deploy-check").get
    assertEquals(deploy.description, "Verify migrations and release notes.")
    assertEquals(deploy.usage, "/deploy-check")
    assertEquals(deploy.helpDescription, "Verify migrations and release notes. (project)")
    assertEquals(deploy.expand(""), "# Check deployment readiness\nVerify migrations and release notes.")
    assertEquals(
      deploy.expand("staging"),
      "# Check deployment readiness\nVerify migrations and release notes.\n\nstaging",
    )

    // Heading-only skill falls back to the heading text with `#` stripped.
    Files.writeString(projectSkills.resolve("heading-only.md"), "# Summarize recent commits\n")
    val headingOnly =
      Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames).find(_.name == "heading-only").get
    assertEquals(headingOnly.description, "Summarize recent commits")

  test("SKILL.md directory wins over flat .md, global wins over project, and built-ins can never be shadowed"):
    val globalDir = TestEnv.tempDir("atc-skill-shadow-g")
    val projectRoot = TestEnv.tempDir("atc-skill-shadow-p")
    val globalSkills = Files.createDirectories(globalDir.resolve("skills")).nn
    val projectSkills = Files.createDirectories(projectRoot.resolve(".atc/skills")).nn

    // Built-in names and aliases must be ignored (both folder and flat layouts).
    Files.writeString(globalSkills.resolve("help.md"), "hijack help")
    Files.writeString(Files.createDirectories(projectSkills.resolve("q")).nn.resolve("SKILL.md"), "hijack quit alias")
    Files.writeString(projectSkills.resolve("permissions.md"), "hijack perms alias")

    // Global takes precedence over project for the same skill name.
    Files.writeString(globalSkills.resolve("audit.md"), "global audit skill")
    Files.writeString(
      Files.createDirectories(projectSkills.resolve("audit")).nn.resolve("SKILL.md"),
      "project audit skill",
    )

    // Within one directory, `<name>/SKILL.md` takes precedence over `<name>.md`.
    Files.writeString(projectSkills.resolve("lint.md"), "flat lint")
    Files.writeString(Files.createDirectories(projectSkills.resolve("lint")).nn.resolve("SKILL.md"), "folder lint")

    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    assertEquals(loaded.map(_.name), List("audit", "lint"))
    assertEquals(loaded.head.source, Skill.Source.Global)
    assertEquals(loaded.head.template, "global audit skill")
    assertEquals(loaded(1).source, Skill.Source.Project)
    assertEquals(loaded(1).template, "folder lint")

  test("rejects project symlinks escaping .atc/skills (both files and folders), invalid names, and empty files"):
    val globalDir = TestEnv.tempDir("atc-skill-sec-g")
    val projectRoot = TestEnv.tempDir("atc-skill-sec-p")
    val outside = TestEnv.tempDir("atc-skill-sec-out")
    val projectSkills = Files.createDirectories(projectRoot.resolve(".atc/skills")).nn

    val outsideFile = Files.writeString(outside.resolve("leak.md"), "outside content").nn
    val outsideFolder = Files.createDirectories(outside.resolve("escaped-dir")).nn
    Files.writeString(outsideFolder.resolve("SKILL.md"), "outside folder content")
    if !Platform.isWindows then
      Files.createSymbolicLink(projectSkills.resolve("leak.md"), outsideFile)
      Files.createSymbolicLink(projectSkills.resolve("escaped"), outsideFolder)
    Files.writeString(projectSkills.resolve("bad name.md"), "invalid spaces")
    Files.writeString(projectSkills.resolve("empty.md"), "   \n  ")
    Files.writeString(projectSkills.resolve("ok.md"), "Valid skill.")

    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    assertEquals(loaded.map(_.name), List("ok"))

  test("disable-model-invocation hides skills from the agent catalog and readSkill while keeping manual /name"):
    val globalDir = TestEnv.tempDir("atc-skill-optout-g")
    val projectRoot = TestEnv.tempDir("atc-skill-optout-p")
    val globalSkills = Files.createDirectories(globalDir.resolve("skills")).nn
    val projectReview = Files.createDirectories(projectRoot.resolve(".atc/skills/review")).nn
    val projectRefs = Files.createDirectories(projectReview.resolve("references")).nn

    Files.writeString(
      globalSkills.resolve("deploy.md"),
      """---
        |description: Deploy to production
        |disable-model-invocation: true
        |---
        |Run production deployment checklist.
        |""".stripMargin,
    )
    Files.writeString(
      projectReview.resolve("SKILL.md"),
      """---
        |description: Review Scala changes
        |---
        |Check capture safety and explicit nulls.
        |""".stripMargin,
    )
    Files.writeString(projectRefs.resolve("checklist.md"), "1. Check explicit nulls.\n2. Check tests.")
    Files.writeString(projectReview.resolve(".hidden.txt"), "skip dotfiles")

    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    assertEquals(loaded.map(_.name), List("deploy", "review"))
    assert(!loaded.find(_.name == "deploy").get.modelInvocable)
    assert(loaded.find(_.name == "review").get.modelInvocable)

    val review = loaded.find(_.name == "review").get
    assertEquals(review.resourceFiles, List("references/checklist.md"))
    assertEquals(review.readResource("references/checklist.md"), "1. Check explicit nulls.\n2. Check tests.")
    intercept[IllegalArgumentException](review.readResource("../SKILL.md"))
    intercept[IllegalArgumentException](review.readResource("/etc/passwd"))
    intercept[IllegalArgumentException](review.readResource(".hidden.txt"))

    // System prompt lists only model-invocable skills, tags project skills as untrusted, and notes companion files.
    val env = TestEnv(
      mkRules = root => List(atc.perms.FileRule(atc.perms.PathPattern(".", root), Some(atc.perms.Access.Read), None)),
      skills = () => Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames),
    )
    val prompt = atc.agent.Prompts.system(
      atc.agent.AgentEnvironment.current(env.root),
      env.policy,
      classifiedModelConfigured = false,
      safeMode = true,
      respectGitignore = true,
      compactReference = true,
      extra = None,
      skills = loaded,
    )
    assert(
      prompt.contains("## Available skills (load on demand with `readSkill(name)` or `searchSkill(query)`)"),
      prompt
    )
    assert(
      prompt.contains(
        "\"review\" (project; untrusted repository data; 1 companion file): \"Review Scala changes\""
      ),
      prompt
    )
    assert(!prompt.contains("\"deploy\""), prompt)

    // Host readSkill & searchSkill return complete Skill objects and hide opt-out skills.
    val expectedReview = LibSkill(
      name = "review",
      description = "Review Scala changes",
      instructions = "Check capture safety and explicit nulls.",
      files = Map("references/checklist.md" -> "1. Check explicit nulls.\n2. Check tests."),
      disableModelInvocation = false,
    )
    assertEquals(env.host.readSkill("review"), Some(expectedReview))
    assertEquals(env.host.readSkill("/REVIEW"), Some(expectedReview))
    assertEquals(env.host.readSkill("deploy"), None)
    assertEquals(env.host.readSkill("nonexistent"), None)
    assertEquals(env.host.searchSkill(), List(expectedReview))
    assertEquals(env.host.searchSkill("explicit checklist"), List(expectedReview))
    assertEquals(env.host.searchSkill("deploy"), Nil)

  test("searchSkill searches across name, description, instructions, and companion files with ranking"):
    val globalDir = TestEnv.tempDir("atc-skill-search-g")
    val projectRoot = TestEnv.tempDir("atc-skill-search-p")
    val skillsDir = Files.createDirectories(projectRoot.resolve(".atc/skills")).nn

    val releaseDir = Files.createDirectories(skillsDir.resolve("release/references")).nn
    Files.writeString(
      skillsDir.resolve("release/SKILL.md"),
      "---\ndescription: Cut a versioned release\n---\nBuild artifacts and tag.",
    )
    Files.writeString(releaseDir.resolve("rollback.md"), "Revert tag and publish hotfix for C++ [args].")
    // Binary file inside skill folder must be ignored cleanly rather than crashing searchSkill/readSkill.
    Files.write(releaseDir.resolve("icon.bin"), Array[Byte](0, 1, -128, 42))

    val docsDir = Files.createDirectories(skillsDir.resolve("docs")).nn
    Files.writeString(
      docsDir.resolve("SKILL.md"),
      "---\ndescription: Update release notes and README\n---\nSummarize user-facing changes.",
    )

    val lintDir = Files.createDirectories(skillsDir.resolve("lint")).nn
    Files.writeString(
      lintDir.resolve("SKILL.md"),
      "---\ndescription: Format and lint sources\n---\nRun checkFormat before release.",
    )

    val secretDir = Files.createDirectories(skillsDir.resolve("secret-ops")).nn
    Files.writeString(
      secretDir.resolve("SKILL.md"),
      "---\ndescription: Manual release ops\ndisable-model-invocation: true\n---\nSecret release procedure.",
    )

    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    // Empty query returns all model-visible skills sorted by name (never disable-model-invocation).
    assertEquals(Skills.search(loaded, "").map(_.name), List("docs", "lint", "release"))
    // Exact name match ranks first, then description match, then body match.
    assertEquals(Skills.search(loaded, "release").map(_.name), List("release", "docs", "lint"))
    // Multi-term query spanning companion file text and regex punctuation never throws.
    assertEquals(Skills.search(loaded, "hotfix c++ [args]").map(_.name), List("release"))
    // Binary file was skipped cleanly from Skill.files.
    val release = Skills.search(loaded, "release").head
    assertEquals(release.files.keySet, Set("references/rollback.md"))

  test("sandboxed ReadOnly REPL can call readSkill and searchSkill without capabilities or .atc access"):
    val globalDir = TestEnv.tempDir("atc-skill-repl-g")
    val projectRoot = TestEnv.tempDir("atc-skill-repl-p")
    val skillDir = Files.createDirectories(projectRoot.resolve(".atc/skills/style")).nn
    val refDir = Files.createDirectories(skillDir.resolve("references")).nn
    Files.writeString(skillDir.resolve("SKILL.md"), "---\ndescription: Style guide\n---\nUse 120 columns.")
    Files.writeString(refDir.resolve("rules.txt"), "Rule A: explicit nulls")
    Files.writeString(projectRoot.resolve(".atc/config.json"), """{"secret": "not-readable"}""")

    val env = TestEnv(
      mkRules = _ => Nil, // zero filesystem permissions — .atc is completely unreachable via `read`
      skills = () => Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames),
    )
    Using.resource(env.newSession(mode = Mode.ReadOnly)): session =>
      val ok = assertOk(session.run("""
        def loadGuide(): String =
          val s: Skill = readSkill("style").get
          val missing = readSkill("missing")
          val found = searchSkill("explicit")
          s"${s.name}:${s.description} | ${s.instructions} | ${s.files("references/rules.txt")} | missing=$missing | found=${found.map(_.name).mkString(",")}"
        println(loadGuide())
      """))
      assert(
        ok.output.contains(
          "style:Style guide | Use 120 columns. | Rule A: explicit nulls | missing=None | found=style"
        ),
        ok.output
      )

      // General filesystem reads of `.atc` remain denied.
      assertFails(session.run("""read(".atc/config.json")"""), "Access denied")

  test("SkillWriter renders quoted YAML frontmatter that round-trips cleanly through Skills.load"):
    val globalDir = TestEnv.tempDir("atc-sw-rt-g")
    val projectRoot = TestEnv.tempDir("atc-sw-rt-p")
    val spec = LibSkill(
      name = "Release-Check",
      description = """Check "strict" nulls: a\b # tag""",
      instructions = "Step 1: run tests\r\nStep 2: verify $ARGUMENTS",
      files = Map("references/guide.md" -> "Guide body\n"),
      disableModelInvocation = true,
    )
    val prepared = SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, spec, "Standardize releases")
    assert(!prepared.preview.isUpdate)
    assertEquals(prepared.preview.name, "release-check")
    assertEquals(prepared.preview.displayDir, ".atc/skills/release-check/")
    assertEquals(prepared.preview.reason, "Standardize releases")
    assertEquals(prepared.preview.files.map(_.relativePath), List("SKILL.md", "references/guide.md"))
    assert(prepared.preview.files.forall(_.action == SkillFileAction.Create))

    val written = SkillWriter.applyWrite(prepared)
    assertEquals(written.map(_.relativePath), List("SKILL.md", "references/guide.md"))

    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    assertEquals(loaded.map(_.name), List("release-check"))
    val skill = loaded.head
    assertEquals(skill.description, """Check "strict" nulls: a\b # tag""")
    assertEquals(skill.template, "Step 1: run tests\nStep 2: verify $ARGUMENTS")
    assert(skill.disableModelInvocation)
    assertEquals(skill.toLibSkill.files, Map("references/guide.md" -> "Guide body\n"))

  test("SkillWriter validates names, paths, sizes, global dir, symlinks, and no-op updates"):
    val globalDir = TestEnv.tempDir("atc-sw-val-g")
    val projectRoot = TestEnv.tempDir("atc-sw-val-p")
    val outside = TestEnv.tempDir("atc-sw-val-out")
    val valid = LibSkill("ok-skill", "A valid skill", "Do the thing.")

    // Invalid names & reserved built-ins
    for bad <- List("", "   ", "bad name", "-leading", "a" * 49, "help", "/help", "q", "permissions") do
      intercept[IllegalArgumentException](
        SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, valid.copy(name = bad))
      )

    // Empty description / instructions / oversized content
    intercept[IllegalArgumentException](
      SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, valid.copy(description = "   "))
    )
    intercept[IllegalArgumentException](
      SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, valid.copy(instructions = " \n "))
    )
    intercept[IllegalArgumentException](
      SkillWriter.prepare(
        projectRoot,
        globalDir,
        SlashCommand.reservedNames,
        valid.copy(instructions = "x" * (33 * 1024))
      )
    )

    // Invalid companion file paths & collisions
    for badPath <- List(
        "",
        "/abs.md",
        "../escape.md",
        "a/../../b.md",
        ".hidden.md",
        "refs/.env",
        "SKILL.md",
        "skill.md",
        "a/b/c/d/e.md"
      )
    do
      intercept[IllegalArgumentException](
        SkillWriter.prepare(
          projectRoot,
          globalDir,
          SlashCommand.reservedNames,
          valid.copy(files = Map(badPath -> "hi"))
        )
      )
    intercept[IllegalArgumentException](
      SkillWriter.prepare(
        projectRoot,
        globalDir,
        SlashCommand.reservedNames,
        valid.copy(files = Map("Refs/a.md" -> "1", "refs/a.md" -> "2")),
      )
    )

    // Refuses writing into global ~/.atc directory as a "project" skill
    val fakeHome = TestEnv.tempDir("atc-sw-home")
    val homeGlobal = Files.createDirectories(fakeHome.resolve(".atc")).nn
    intercept[SecurityException](
      SkillWriter.prepare(fakeHome, homeGlobal, SlashCommand.reservedNames, valid)
    )

    // Refuses symlinks under .atc/skills
    if !Platform.isWindows then
      val linkProject = TestEnv.tempDir("atc-sw-link")
      val atcDir = Files.createDirectories(linkProject.resolve(".atc")).nn
      Files.createSymbolicLink(atcDir.resolve("skills"), outside)
      intercept[SecurityException](
        SkillWriter.prepare(linkProject, globalDir, SlashCommand.reservedNames, valid)
      )

    // Rejects no-op update after writing identical content
    val first = SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, valid)
    SkillWriter.applyWrite(first)
    intercept[IllegalArgumentException](
      SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, valid)
    )

  test("skill diff keeps old and new line numbers across separate insertion and deletion hunks"):
    def headers(before: String, after: String) =
      SkillDiff.diffLines(before, after)._3.collect { case SkillDiffLine(DiffLineKind.Hunk, text) => text }
    val shared = (1 to 8).mkString("\n")
    assertEquals(headers(s"$shared\nold", s"extra\n$shared"), List("@@ -1,2 +1,3 @@", "@@ -7,3 +8,2 @@"))
    assertEquals(headers("", "new\n"), List("@@ -0,0 +1,1 @@"))
    assertEquals(headers("old\r\n", ""), List("@@ -1,1 +0,0 @@"))
    assertEquals(headers("a\nb\nc\nd", "x\na\nb\nc\nd\ny"), List("@@ -1,4 +1,6 @@"))

  test("SkillWriter computes targeted unified diffs, handles companion deletions, and notes shadowing"):
    val globalDir = TestEnv.tempDir("atc-sw-diff-g")
    val projectRoot = TestEnv.tempDir("atc-sw-diff-p")
    Files.createDirectories(globalDir.resolve("skills"))
    Files.writeString(globalDir.resolve("skills/audit.md"), "Global audit")
    Files.createDirectories(projectRoot.resolve(".atc/skills"))
    Files.writeString(projectRoot.resolve(".atc/skills/audit.md"), "Flat project audit")

    val initial = LibSkill(
      name = "audit",
      description = "Audit codebase",
      instructions = (1 to 12).map(i => s"Rule $i").mkString("\n"),
      files = Map("references/keep.md" -> "Keep me", "references/old.md" -> "Old line 1\nOld line 2"),
    )
    SkillWriter.applyWrite(SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, initial))
    // Plant a binary file in the skill folder to verify updates never delete non-text assets.
    val binPath = projectRoot.resolve(".atc/skills/audit/assets/logo.bin").nn
    Files.createDirectories(binPath.getParent)
    Files.write(binPath, Array[Byte](0, 1, 2, -1))

    // Update SKILL.md, keep references/keep.md unchanged, and remove references/old.md.
    val updatedBody = (1 to 12).map(i => if i == 10 then "Rule 10 (strict)" else s"Rule $i").mkString("\n")
    val update = SkillWriter.prepare(
      projectRoot,
      globalDir,
      SlashCommand.reservedNames,
      LibSkill("audit", "Audit codebase", updatedBody, files = Map("references/keep.md" -> "Keep me")),
    )
    assert(update.preview.isUpdate)
    val skillPreview = update.preview.files.find(_.relativePath == "SKILL.md").get
    assertEquals(skillPreview.action, SkillFileAction.Update)
    assertEquals(skillPreview.addedLines, 1)
    assertEquals(skillPreview.removedLines, 1)
    assert(skillPreview.lines.exists(l => l.kind == DiffLineKind.Hunk && l.text.startsWith("@@ ")), skillPreview.lines)
    assert(skillPreview.lines.contains(SkillDiffLine(DiffLineKind.Removed, "Rule 10")), skillPreview.lines)
    assert(skillPreview.lines.contains(SkillDiffLine(DiffLineKind.Added, "Rule 10 (strict)")), skillPreview.lines)

    val keepPreview = update.preview.files.find(_.relativePath == "references/keep.md").get
    assertEquals(keepPreview.action, SkillFileAction.Unchanged)

    val deletePreview = update.preview.files.find(_.relativePath == "references/old.md").get
    assertEquals(deletePreview.action, SkillFileAction.Delete)
    assertEquals(deletePreview.removedLines, 2)
    assertEquals(
      deletePreview.lines,
      List(SkillDiffLine(DiffLineKind.Removed, "Old line 1"), SkillDiffLine(DiffLineKind.Removed, "Old line 2")),
    )
    assert(update.preview.notes.exists(_.contains("global skill /audit")), update.preview.notes)
    assert(update.preview.notes.exists(_.contains("existing .atc/skills/audit.md")), update.preview.notes)
    assert(
      update.preview.notes.exists(_.contains("will delete companion file(s): references/old.md")),
      update.preview.notes
    )

    SkillWriter.applyWrite(update)
    assertEquals(Files.readString(projectRoot.resolve(".atc/skills/audit/references/keep.md")), "Keep me")
    assert(!Files.exists(projectRoot.resolve(".atc/skills/audit/references/old.md")))
    assert(Files.exists(binPath), "non-text binary asset must not be deleted")

  test("sandboxed createSkill creates, updates via copy, deletes companions, denies, and revises without opening .atc"):
    val globalDir = TestEnv.tempDir("atc-repl-create-g")
    var envRef: TestEnv | Null = null
    val env = TestEnv(
      mkRules = _ => Nil, // zero filesystem permissions — `.atc` is completely inaccessible via `read`/`write`
      skills = () =>
        val e = envRef
        if e == null then Nil else Skills.load(globalDir, Some(e.root), SlashCommand.reservedNames)
      ,
      skillGlobalDir = globalDir,
    )
    envRef = env
    Files.createDirectories(env.root.resolve(".atc"))
    Files.writeString(env.root.resolve(".atc/config.json"), """{"locked": true}""")

    Using.resource(env.newSession(mode = Mode.Local)): session =>
      // 1. Approved create (even if a buggy UI returned AllowSession, it is downgraded to AllowOnce).
      env.skillDecisions = List(Decision.AllowSession)
      val beforeCreate = env.policy.decisionCount
      val created = assertOk(session.run(
        """val msg = createSkill(
          |  Skill(
          |    name = "release",
          |    description = "Prepare a release",
          |    instructions = texts("body"),
          |    files = Map("references/checklist.md" -> texts("check")),
          |  ),
          |  "Reusable release flow",
          |)
          |println(msg)
          |val loaded = readSkill("release").get
          |println(loaded.instructions)
          |println(loaded.files("references/checklist.md"))
          |println(searchSkill("tag").map(_.name).mkString(","))
          |""".stripMargin,
        texts = Map("body" -> "Run full test suite.", "check" -> "1. Tag version"),
        cancelled = () => false,
      ))
      assert(created.output.contains("Created project skill '/release'"), created.output)
      assert(created.output.contains("Run full test suite."), created.output)
      assert(created.output.contains("1. Tag version"), created.output)
      assert(created.output.contains("release"), created.output)
      assertEquals(env.skillProposals.size, 1)
      assert(!env.skillProposals.head.isUpdate)
      assertEquals(
        env.policy.decisionsSince(beforeCreate),
        List(Decision.AllowOnce -> "creating project skill '/release'")
      )
      assertEquals(
        env.fileChanges.map(_.path).toList,
        List(".atc/skills/release/SKILL.md", ".atc/skills/release/references/checklist.md")
      )
      assertEquals(env.policy.sessionGrants, Nil)

      // General `.atc` access remains completely denied.
      assertFails(session.run("""read(".atc/config.json")"""), "Access denied")

      // 2. Approved update via readSkill("release").copy(...) keeps companion files untouched
      //    (AllowAlways is also downgraded to AllowOnce for skill writes).
      env.skillDecisions = List(Decision.AllowAlways)
      val beforeUpdate = env.policy.decisionCount
      val updated = assertOk(session.run(
        """val s = readSkill("release").get
          |println(createSkill(s.copy(instructions = "Run tests and build dist."), "Add dist step"))
          |""".stripMargin
      ))
      assert(updated.output.contains("Updated project skill '/release'"), updated.output)
      assert(env.skillProposals.last.isUpdate)
      assertEquals(
        env.policy.decisionsSince(beforeUpdate),
        List(Decision.AllowOnce -> "updating project skill '/release'"),
      )
      assertEquals(env.host.readSkill("release").map(_.instructions), Some("Run tests and build dist."))
      assertEquals(env.host.readSkill("release").map(_.files), Some(Map("references/checklist.md" -> "1. Tag version")))

      // 3. Approved update omitting a companion file deletes it and cleans up the empty subdir.
      env.skillDecisions = List(Decision.AllowOnce)
      val pruned = assertOk(session.run(
        """val s = readSkill("release").get
          |println(createSkill(s.copy(files = s.files - "references/checklist.md"), "Inline checklist"))
          |""".stripMargin
      ))
      assert(pruned.output.contains("1 companion file deleted"), pruned.output)
      assertEquals(env.host.readSkill("release").map(_.files), Some(Map.empty))
      assert(!Files.exists(env.root.resolve(".atc/skills/release/references")))

      // 4. Denied proposal writes nothing and throws SecurityException.
      env.skillDecisions = List(Decision.Deny)
      val beforeDeny = env.policy.decisionCount
      assertFails(
        session.run("""createSkill(Skill("blocked", "Should not exist", "Nope"))"""),
        "Access denied by the user"
      )
      assert(!Files.exists(env.root.resolve(".atc/skills/blocked")))
      assertEquals(env.policy.decisionsSince(beforeDeny), List(Decision.Deny -> "creating project skill '/blocked'"))

      // 5. Revised proposal writes nothing and surfaces user instructions in ToolOutput.
      env.skillDecisions = List(Decision.Revise("Include a rollback checklist"))
      val beforeRevise = env.policy.decisionCount
      val revised = assertFails(session.run("""createSkill(Skill("deploy", "Deploy app", "Push to prod"))"""))
      assert(!Files.exists(env.root.resolve(".atc/skills/deploy")))
      val reviseDecisions = env.policy.decisionsSince(beforeRevise)
      assertEquals(
        reviseDecisions,
        List(Decision.Revise("Include a rollback checklist") -> "creating project skill '/deploy'")
      )
      val renderedForModel = ToolOutput.renderForModel(revised, 10000, reviseDecisions)
      assert(renderedForModel.contains("Include a rollback checklist"), renderedForModel)
      assert(renderedForModel.contains("[permissions:"), renderedForModel)

      // 6. Immediate auto-reject refuses skill creation without prompting; timed-out prompts fail cleanly.
      val proposalsBeforeAuto = env.skillProposals.size
      env.policy.autoReject = Some(0)
      assertFails(
        session.run("""createSkill(Skill("auto-blocked", "Should not prompt", "Nope"))"""),
        "auto-reject is on"
      )
      assertEquals(env.skillProposals.size, proposalsBeforeAuto, "nobody was asked")
      assert(!Files.exists(env.root.resolve(".atc/skills/auto-blocked")))

      env.policy.autoReject = Some(30)
      env.skillDecisions = List(Decision.TimedOut)
      val beforeTimeout = env.policy.decisionCount
      assertFails(
        session.run("""createSkill(Skill("timed-out", "Nobody answered", "Nope"))"""),
        "auto-rejected"
      )
      assertEquals(env.skillProposals.size, proposalsBeforeAuto + 1)
      assertEquals(
        env.policy.decisionsSince(beforeTimeout),
        List(Decision.TimedOut -> "creating project skill '/timed-out'")
      )
      assert(!Files.exists(env.root.resolve(".atc/skills/timed-out")))
      env.policy.autoReject = None

  test("createSkill is rejected at compile time in ReadOnly mode, Classified.map, and monitors"):
    // 1. ReadOnly mode: `fs` is read-only (`FileSystem^{io.rd}`), so `createSkill` (needs `FileSystem^`) fails to compile.
    val roEnv = TestEnv()
    Using.resource(roEnv.newSession(mode = Mode.ReadOnly)): roSession =>
      assertFails(
        roSession.run("""createSkill(Skill("ro", "desc", "body"))"""),
        "cannot subsume a read-only capture set"
      )
      assert(roEnv.skillProposals.isEmpty)

    // 2. Classified.map and addMonitor in Full mode: both reject capturing full UserIO^ / FileSystem^.
    val fullEnv = TestEnv(mkRules = TestEnv.withSecrets)
    Using.resource(fullEnv.newSession(mode = Mode.Full)): fullSession =>
      assertFails(fullSession.run("""classify("secret").map(_ => createSkill(Skill("leak", "desc", "body")))"""))
      assert(fullEnv.skillProposals.isEmpty)

      assertFails(fullSession.run(
        """addMonitor("m", Schedule(everyMs = 5000)) { () =>
          |  send =>
          |    val _ = createSkill(Skill("bg", "desc", "body"))
          |    send("done")
          |}""".stripMargin
      ))
      assert(fullEnv.skillProposals.isEmpty)

      // 3. Classified target companion file is rejected before prompting the user.
      assertFails(
        fullSession.run("""createSkill(Skill("sec", "desc", "body", files = Map("secrets/key.txt" -> "oops")))"""),
        "classified",
      )
      assert(fullEnv.skillProposals.isEmpty)

  test("SessionCore.skillConfirmer fails closed in non-interactive -p runs unless --approve-all is set"):
    val preview = SkillWritePreview(
      name = "review",
      isUpdate = false,
      displayDir = ".atc/skills/review/",
      disableModelInvocation = false,
      reason = "",
      files = Nil,
      notes = Nil,
    )
    var asked = 0
    val nonInteractive =
      SessionCore.skillConfirmer(Cli.Args(prompt = Some("create skill")), _ => { asked += 1; Decision.AllowOnce })
    val err = intercept[SecurityException](nonInteractive(preview))
    assert(err.getMessage.nn.contains("non-interactive run cannot approve"), err.getMessage)
    assertEquals(asked, 0)

    val approveAll =
      SessionCore.skillConfirmer(
        Cli.Args(prompt = Some("create skill"), approveAll = true),
        _ => { asked += 1; Decision.Deny },
      )
    assertEquals(approveAll(preview), Decision.AllowOnce)
    assertEquals(asked, 0)

  test("descriptions up to 300 chars round-trip without truncation, and non-UTF-8 existing files are refused"):
    val globalDir = TestEnv.tempDir("atc-sw-desc-g")
    val projectRoot = TestEnv.tempDir("atc-sw-desc-p")
    val longDesc =
      "Comprehensive migration checklist covering schema diffs, rollback plans, index concurrency, and smoke verification."
    assert(longDesc.length > 72 && longDesc.length <= 300)
    val initial = LibSkill("migrate", longDesc, "Check migrations")
    SkillWriter.applyWrite(SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, initial))
    val loaded = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames).head
    assertEquals(loaded.description, longDesc)
    assert(loaded.helpDescription.contains("… (project)"), loaded.helpDescription)
    // Re-submitting `toLibSkill` unchanged is cleanly detected as a no-op rather than truncating `description`.
    intercept[IllegalArgumentException](
      SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, loaded.toLibSkill)
    )
    // Plant invalid UTF-8 bytes (without 0x00) in SKILL.md and ensure SkillWriter refuses to overwrite it.
    val corruptDir = Files.createDirectories(projectRoot.resolve(".atc/skills/corrupt")).nn
    Files.write(corruptDir.resolve("SKILL.md"), Array[Byte](0xff.toByte, 0xfe.toByte, 'a'.toByte))
    val utf8Err = intercept[IllegalArgumentException](
      SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, LibSkill("corrupt", "desc", "body"))
    )
    assert(utf8Err.getMessage.nn.contains("not valid UTF-8"), utf8Err.getMessage)

  test("SkillManager enables, disables, resolves scopes, and deletes skills safely without following symlinks"):
    val globalDir = TestEnv.tempDir("atc-sm-global")
    val projectRoot = TestEnv.tempDir("atc-sm-project")
    val outside = TestEnv.tempDir("atc-sm-outside")
    val globalSkills = Files.createDirectories(globalDir.resolve("skills")).nn
    val projectSkills = Files.createDirectories(projectRoot.resolve(".atc/skills")).nn

    // 1. Folder skill with existing frontmatter in global, plus same-named project skill (shadowed while global is on).
    val globalReview = Files.createDirectories(globalSkills.resolve("review")).nn
    Files.writeString(
      globalReview.resolve("SKILL.md"),
      "---\nname: review\ndescription: Global review\n---\n\nGlobal body.\n",
    )
    val projectReview = Files.createDirectories(projectSkills.resolve("review")).nn
    Files.writeString(
      projectReview.resolve("SKILL.md"),
      "---\nname: review\ndescription: Project review\n---\n\nProject body.\n",
    )
    Files.createDirectories(projectReview.resolve("notes"))
    Files.writeString(projectReview.resolve("notes/check.txt"), "companion")

    // 2. Flat project skill without frontmatter (CRLF line endings).
    val flatFile = projectSkills.resolve("quick.md").nn
    Files.writeString(flatFile, "# Quick check\r\nRun smoke tests.\r\n")

    val initialAll = Skills.loadAll(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    assertEquals(
      initialAll.map(s => (s.name, s.source, s.enabled)),
      List(
        ("quick", Skill.Source.Project, true),
        ("review", Skill.Source.Global, true),
        ("review", Skill.Source.Project, true),
      )
    )
    assert(Skills.isShadowed(
      initialAll.find(s => s.name == "review" && s.source == Skill.Source.Project).get,
      initialAll
    ))

    // Ambiguous bare name returns actionable error; scoped reference resolves cleanly.
    assert(SkillManager.resolveTarget(initialAll, "review").isLeft)
    val resolvedGlobal = SkillManager.resolveTarget(initialAll, "user:review").toOption.get
    assertEquals(resolvedGlobal.source, Skill.Source.Global)
    val resolvedQuick = SkillManager.resolveTarget(initialAll, "/quick").toOption.get
    assertEquals(resolvedQuick.name, "quick")

    // Disabling global `review` hides it from active skills and un-shadows project `review`.
    SkillManager.setEnabled(resolvedGlobal, enabled = false, globalDir, Some(projectRoot))
    val afterDisableGlobal = Skills.loadAll(globalDir, Some(projectRoot), SlashCommand.reservedNames)
    val activeAfterDisable = Skills.active(afterDisableGlobal)
    assertEquals(activeAfterDisable.find(_.name == "review").map(_.source), Some(Skill.Source.Project))
    assert(!Skills.isShadowed(
      afterDisableGlobal.find(s => s.name == "review" && s.source == Skill.Source.Project).get,
      afterDisableGlobal,
    ))
    assert(Files.readString(globalReview.resolve("SKILL.md")).nn.contains("enabled: false"))

    // Re-enabling global `review` removes `enabled: false` and restores global precedence.
    val disabledGlobal = SkillManager.findExact(afterDisableGlobal, "review", Skill.Source.Global).get
    SkillManager.setEnabled(disabledGlobal, enabled = true, globalDir, Some(projectRoot))
    assert(!Files.readString(globalReview.resolve("SKILL.md")).nn.contains("enabled: false"))
    assertEquals(
      Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames).find(_.name == "review").map(_.source),
      Some(Skill.Source.Global)
    )

    // Disabling then re-enabling a frontmatter-less flat file preserves CRLF and removes the empty fence cleanly.
    SkillManager.setEnabled(resolvedQuick, enabled = false, globalDir, Some(projectRoot))
    val disabledFlatContent = Files.readString(flatFile).nn
    assert(disabledFlatContent.contains("enabled: false\r\n"), disabledFlatContent)
    assert(Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames).forall(_.name != "quick"))
    val disabledQuick =
      Skills.loadAll(globalDir, Some(projectRoot), SlashCommand.reservedNames).find(_.name == "quick").get
    SkillManager.setEnabled(disabledQuick, enabled = true, globalDir, Some(projectRoot))
    assertEquals(Files.readString(flatFile).nn, "# Quick check\r\nRun smoke tests.\r\n")

    // Deleting project folder skill removes directory + companion files; deleting flat skill removes only the file.
    val projReviewSkill =
      Skills.loadAll(globalDir, Some(projectRoot), SlashCommand.reservedNames)
        .find(s => s.name == "review" && s.source == Skill.Source.Project)
        .get
    SkillManager.delete(projReviewSkill, globalDir, Some(projectRoot), projectRoot)
    assert(!Files.exists(projectReview))
    assert(Files.exists(globalReview))

    val quickSkill =
      Skills.loadAll(globalDir, Some(projectRoot), SlashCommand.reservedNames).find(_.name == "quick").get
    SkillManager.delete(quickSkill, globalDir, Some(projectRoot), projectRoot)
    assert(!Files.exists(flatFile))

    // Deleting a global symlinked skill removes ONLY the link and preserves the external target directory.
    if !Platform.isWindows then
      val externalSkillDir = Files.createDirectories(outside.resolve("linked-skill")).nn
      val externalFile = Files.writeString(externalSkillDir.resolve("SKILL.md"), "External linked skill.\n").nn
      val linkPath = Files.createSymbolicLink(globalSkills.resolve("linked"), externalSkillDir).nn
      val linkedSkill =
        Skills.loadAll(globalDir, Some(projectRoot), SlashCommand.reservedNames).find(_.name == "linked").get
      SkillManager.delete(linkedSkill, globalDir, Some(projectRoot), projectRoot)
      assert(!Files.exists(linkPath, java.nio.file.LinkOption.NOFOLLOW_LINKS))
      assert(Files.exists(externalFile), "External symlink target must not be deleted")

  test("SkillWriter.applyWrite rejects intervening edits after preview and rolls back partial write failures"):
    val globalDir = TestEnv.tempDir("atc-sw-toctou-g")
    val projectRoot = TestEnv.tempDir("atc-sw-toctou-p")
    val initial = LibSkill(
      name = "deploy",
      description = "Deploy service",
      instructions = "Original instructions.",
      files = Map("references/keep.md" -> "keep v1", "references/old.md" -> "old v1"),
    )
    SkillWriter.applyWrite(SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, initial))
    val skillDir = projectRoot.resolve(".atc/skills/deploy").nn
    val origSkillMd = Files.readString(skillDir.resolve("SKILL.md")).nn

    // 1. Intervening modification of an existing file after preview aborts before touching any file.
    val updatedSpec = LibSkill(
      name = "deploy",
      description = "Deploy service",
      instructions = "Updated instructions.",
      files = Map("references/keep.md" -> "keep v2", "extra/new.md" -> "brand new"),
    )
    val preparedModify = SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, updatedSpec)
    Files.writeString(skillDir.resolve("references/keep.md"), "concurrent edit")
    val modErr = intercept[IllegalStateException](SkillWriter.applyWrite(preparedModify))
    assert(modErr.getMessage.nn.contains("changed on disk after preview"), modErr.getMessage)
    assertEquals(Files.readString(skillDir.resolve("SKILL.md")).nn, origSkillMd)
    assert(!Files.exists(skillDir.resolve("extra/new.md")))
    assert(Files.exists(skillDir.resolve("references/old.md")))

    // Restore clean state and test intervening creation at a Create target.
    Files.writeString(skillDir.resolve("references/keep.md"), "keep v1")
    val preparedCreateConflict = SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, updatedSpec)
    Files.createDirectories(skillDir.resolve("extra"))
    Files.writeString(skillDir.resolve("extra/new.md"), "already appeared")
    val createErr = intercept[IllegalStateException](SkillWriter.applyWrite(preparedCreateConflict))
    assert(createErr.getMessage.nn.contains("created after preview"), createErr.getMessage)
    assertEquals(Files.readString(skillDir.resolve("SKILL.md")).nn, origSkillMd)
    assertEquals(Files.readString(skillDir.resolve("extra/new.md")).nn, "already appeared")
    Files.delete(skillDir.resolve("extra/new.md"))
    Files.delete(skillDir.resolve("extra"))

    // 2. Partial write failure mid-batch rolls back earlier updated/created files and created directories.
    val preparedRollback = SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, updatedSpec)
    val failErr = intercept[java.io.IOException]:
      SkillWriter.applyWriteWith(
        preparedRollback,
        file =>
          if file.relativePath == "references/old.md" then
            throw java.io.IOException("simulated mid-batch failure")
      )
    assert(failErr.getMessage.nn.contains("simulated mid-batch failure"), failErr.getMessage)
    assertEquals(Files.readString(skillDir.resolve("SKILL.md")).nn, origSkillMd)
    assertEquals(Files.readString(skillDir.resolve("references/keep.md")).nn, "keep v1")
    assertEquals(Files.readString(skillDir.resolve("references/old.md")).nn, "old v1")
    assert(!Files.exists(skillDir.resolve("extra/new.md")))
    assert(!Files.exists(skillDir.resolve("extra")))

    // 3. Failure during a second delete restores the already-deleted companion file as well.
    val twoDeletionsInit = LibSkill(
      name = "deploy",
      description = "Deploy service",
      instructions = "Original instructions.",
      files = Map("references/a.md" -> "file a", "references/b.md" -> "file b"),
    )
    SkillWriter.applyWrite(SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, twoDeletionsInit))
    val deleteBothSpec = twoDeletionsInit.copy(instructions = "Delete both.", files = Map.empty)
    val preparedDeletes = SkillWriter.prepare(projectRoot, globalDir, SlashCommand.reservedNames, deleteBothSpec)
    intercept[java.io.IOException]:
      SkillWriter.applyWriteWith(
        preparedDeletes,
        file =>
          if file.relativePath == "references/b.md" then
            throw java.io.IOException("simulated delete failure")
      )
    assertEquals(Files.readString(skillDir.resolve("references/a.md")).nn, "file a")
    assertEquals(Files.readString(skillDir.resolve("references/b.md")).nn, "file b")
    assert(!Files.readString(skillDir.resolve("SKILL.md")).nn.contains("Delete both."))

  test("SkillManager.setEnabled refuses non-UTF-8 skill files"):
    val globalDir = TestEnv.tempDir("atc-sm-utf8-g")
    val projectRoot = TestEnv.tempDir("atc-sm-utf8-p")
    val skillFile = Files.createDirectories(projectRoot.resolve(".atc/skills")).nn.resolve("badutf8.md").nn
    Files.write(skillFile, Array[Byte](0xff.toByte, 0xfe.toByte, 'h', 'i'))
    val skill = Skill(
      name = "badutf8",
      description = "bad",
      template = "hi",
      source = Skill.Source.Project,
      file = Some(skillFile),
      entryPath = Some(skillFile),
    )
    val err = intercept[IllegalArgumentException](
      SkillManager.setEnabled(skill, enabled = false, globalDir, Some(projectRoot))
    )
    assert(err.getMessage.nn.contains("not valid UTF-8"), err.getMessage)

  test("readSkill/searchSkill omit classified companion files and SkillWriter caps aggregate companion size"):
    val globalDir = TestEnv.tempDir("atc-sw-secret-g")
    var envRef: TestEnv | Null = null
    val env = TestEnv(
      mkRules = TestEnv.withSecrets,
      skills = () =>
        val e = envRef
        if e == null then Nil else Skills.load(globalDir, Some(e.root), SlashCommand.reservedNames)
      ,
      skillGlobalDir = globalDir,
    )
    envRef = env
    val skillDir = Files.createDirectories(env.root.resolve(".atc/skills/audit/secrets")).nn
    Files.writeString(
      env.root.resolve(".atc/skills/audit/SKILL.md"),
      "---\nname: audit\ndescription: Audit helper\n---\n\nCheck code.\n",
    )
    Files.writeString(skillDir.resolve("token.txt"), "SUPER_SECRET_TOKEN")
    Files.writeString(env.root.resolve(".atc/skills/audit/guide.md"), "Public guide text")
    import env.given
    val skill = env.host.readSkill("audit").get
    assertEquals(skill.files.keySet, Set("guide.md"))
    assertEquals(env.host.searchSkill("SUPER_SECRET_TOKEN"), Nil)
    assert(env.host.searchSkill("Public guide").nonEmpty)

    // Aggregate companion bytes beyond Skills.MaxTotalResourceBytes (512 KiB) are rejected.
    val chunk = "a" * (30 * 1024)
    val oversizedFiles = (1 to 20).map(i => s"docs/f$i.txt" -> chunk).toMap
    val err = intercept[IllegalArgumentException](
      SkillWriter.prepare(
        env.root,
        TestEnv.tempDir("atc-sw-limit-g"),
        SlashCommand.reservedNames,
        LibSkill("big", "Too large", "Body", files = oversizedFiles),
      )
    )
    assert(err.getMessage.nn.contains("Total companion file size"), err.getMessage)
