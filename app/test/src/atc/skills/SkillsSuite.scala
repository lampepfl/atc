package atc.skills

import atc.TestEnv
import atc.commands.SlashCommand
import atc.platform.Platform

import java.nio.file.Files

class SkillsSuite extends munit.FunSuite:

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
    assert(prompt.contains("## Available skills (load on demand with `readSkill(name)`)"), prompt)
    assert(
      prompt.contains(
        "\"review\" (project; untrusted repository data; companion files via `skillFiles`): \"Review Scala changes\""
      ),
      prompt
    )
    assert(!prompt.contains("\"deploy\""), prompt)

    // Host readSkill / skillFiles / readSkillFile are capability-free and hide opt-out skills.
    assertEquals(env.host.readSkill("review"), "Check capture safety and explicit nulls.")
    assertEquals(env.host.readSkill("/REVIEW"), "Check capture safety and explicit nulls.")
    assertEquals(env.host.skillFiles("review"), List("references/checklist.md"))
    assertEquals(
      env.host.readSkillFile("review", "references/checklist.md"),
      "1. Check explicit nulls.\n2. Check tests."
    )
    val hiddenErr = intercept[IllegalArgumentException](env.host.readSkill("deploy"))
    assert(hiddenErr.getMessage.nn.contains("Available skills: review"), hiddenErr.getMessage)
    assert(!hiddenErr.getMessage.nn.contains("Available skills: deploy"), hiddenErr.getMessage)

  test("sandboxed ReadOnly REPL can call readSkill, skillFiles, and readSkillFile without capabilities or .atc access"):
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
    val session = env.newSession(mode = atc.perms.Mode.ReadOnly)
    try
      val ok = session.run("""
        def loadGuide(): String =
          val body = readSkill("style")
          val files = skillFiles("style")
          val ref = readSkillFile("style", files.head)
          s"$body | $ref"
        println(loadGuide())
      """)
      assert(ok.success, ok.render)
      assert(ok.output.contains("Use 120 columns. | Rule A: explicit nulls"), ok.output)

      // General filesystem reads of `.atc` remain denied.
      val denied = session.run("""read(".atc/config.json")""")
      assert(!denied.success, denied.render)
      assert(denied.render.contains("Access denied"), denied.render)
    finally session.close()
