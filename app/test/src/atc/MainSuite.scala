package atc

import atc.perms.{Decision, ExecRequest, Mode, NetRequest, NetworkPattern, PermissionAnswer, PermissionRequest}
import atc.platform.Platform

import java.nio.file.{Files, Paths}

/** CLI parsing, launcher transport, and argument validation. */
class MainSuite extends munit.FunSuite:
  private def parse(args: String*): Cli.Args = Cli.parse(args.toList)

  test("defaults and the long/short flag forms"):
    val d = parse()
    assert(d.config.isEmpty && d.model.isEmpty && d.prompt.isEmpty && d.mode.isEmpty)
    assert(!d.approveAll && !d.init && !d.initGlobal && !d.help && !d.version)
    val a = parse("-C", "/work", "-m", "gpt", "-p", "hi", "--mode", "local", "--approve-all")
    assertEquals(a.cwd, Paths.get("/work").toAbsolutePath.normalize)
    assertEquals(a.model, Some("gpt"))
    assertEquals(a.prompt, Some("hi"))
    assertEquals(a.mode, Some(Mode.Local))
    assert(a.approveAll)
    val absoluteCwd = TestEnv.tempDir("atc-main-absolute").toAbsolutePath.nn.normalize.nn
    val absoluteConfig = absoluteCwd.resolve("c.json").nn
    val b = parse("--cwd", absoluteCwd.toString, "--config", absoluteConfig.toString, "--prompt", "x")
    assertEquals(b.cwd, absoluteCwd)
    assertEquals(b.config, Some(absoluteConfig))
    assert(parse("--init").init)
    assert(parse("--init-global").initGlobal)
    assert(parse("--help").help && parse("-h").help)
    assert(parse("--version").version && parse("-v").version)

  test("relative cwd and config resolve consistently regardless of flag order"):
    val base = TestEnv.tempDir("atc-main-base").toAbsolutePath.nn.normalize.nn
    val expectedCwd = base.resolve("project").nn
    val expectedConfig = Some(base.resolve("project/extra.json").nn)
    val cwdFirst = Cli.parse(List("--cwd", "project", "--config", "extra.json"), Cli.Args(cwd = base))
    val configFirst = Cli.parse(List("--config", "extra.json", "--cwd", "project"), Cli.Args(cwd = base))
    assertEquals(cwdFirst.cwd, expectedCwd)
    assertEquals(cwdFirst.config, expectedConfig)
    assertEquals(configFirst.cwd, expectedCwd)
    assertEquals(configFirst.config, expectedConfig)

  test("unknown arguments and a bad mode are clear errors"):
    val e = intercept[IllegalArgumentException](parse("--bogus"))
    assert(e.getMessage.nn.contains("Unknown argument"), e.getMessage)
    intercept[IllegalArgumentException](parse("--mode", "bogus"))
    val missing = intercept[IllegalArgumentException](parse("-p"))
    assert(missing.getMessage.nn.contains("requires a value"), missing.getMessage)

  test("child processes drop credentials and launcher arguments before applying explicit overrides"):
    def child(windows: Boolean) =
      val env = java.util.HashMap[String, String]()
      env.put("ATC_INTERNAL_ARG_0", "private prompt")
      env.put("OPENAI_API_KEY", "sdk key")
      env.put("Custom_Token", "provider key")
      env.put("Other", "keep")
      env.put("Path", "inherited")
      ProcessEnvironment.configureChild(env, Set("CUSTOM_TOKEN"), Map("PATH" -> "explicit"), windows)
      env
    val windows = child(windows = true)
    assertEquals(windows.size(), 2)
    assertEquals(windows.get("PATH"), "explicit")
    assertEquals(windows.get("Other"), "keep")
    val unix = child(windows = false)
    assertEquals(unix.size(), 4)
    assertEquals(unix.get("Custom_Token"), "provider key")
    assertEquals(unix.get("Path"), "inherited")

  test("the internal Windows argument protocol restores Unicode, quotes, and empty values"):
    val values = List("-C", "C:\\仕事 dir", "-p", "run: println(\"Ω !\")", "")
    val environment =
      (Map("ATC_INTERNAL_ARG_COUNT" -> values.length.toString) ++
        values.zipWithIndex.map((value, index) => s"ATC_INTERNAL_ARG_$index" -> s"x$value")).get
    assertEquals(LauncherEnvironment.arguments(List("ignored"), environment, enabled = true), values)
    assertEquals(LauncherEnvironment.arguments(List("direct"), _ => None, enabled = true), List("direct"))
    assertEquals(LauncherEnvironment.arguments(List("kept"), environment, enabled = false), List("kept"))
    intercept[IllegalArgumentException](
      LauncherEnvironment.arguments(Nil, Map("ATC_INTERNAL_ARG_COUNT" -> "1").get, enabled = true)
    )
    intercept[IllegalArgumentException](
      LauncherEnvironment.arguments(
        Nil,
        Map("ATC_INTERNAL_ARG_COUNT" -> "1", "ATC_INTERNAL_ARG_0" -> "missing-sentinel").get,
        enabled = true,
      )
    )
    assert(LauncherEnvironment.isInternal("atc_Internal_Arg_0"))

    val cwd = TestEnv.tempDir("atc-launch-cwd").toAbsolutePath.nn.normalize.nn
    assertEquals(
      LauncherEnvironment.workingDirectory(Map("ATC_INTERNAL_LAUNCH_CWD" -> cwd.toString).get, enabled = true),
      cwd,
    )
    assertEquals(
      LauncherEnvironment.workingDirectory(Map("ATC_INTERNAL_LAUNCH_CWD" -> cwd.toString).get, enabled = false),
      Paths.get("").toAbsolutePath.normalize,
    )

  test("Windows-friendly path syntax expands home and validates paths before running"):
    assertEquals(parse("-C", "~").cwd, Paths.get(scala.util.Properties.userHome).toAbsolutePath.normalize)
    val missingDir = TestEnv.tempDir("atc-main-missing").resolve("gone")
    val cwdError = intercept[IllegalArgumentException](Cli.validate(Cli.Args(cwd = missingDir)))
    assert(cwdError.getMessage.nn.contains("does not exist"), cwdError.getMessage)
    val file = Files.writeString(TestEnv.tempDir("atc-main-file").resolve("file.txt"), "").nn
    val fileError = intercept[IllegalArgumentException](Cli.validate(Cli.Args(cwd = file)))
    assert(fileError.getMessage.nn.contains("not a directory"), fileError.getMessage)
    val cwd = TestEnv.tempDir("atc-main-cwd")
    val configError = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, config = Some(cwd.resolve("missing.json"))))
    )
    assert(configError.getMessage.nn.contains("Config file does not exist"), configError.getMessage)
    // A blank request would only reach the provider as an empty message.
    val blank = intercept[IllegalArgumentException](Cli.validate(Cli.Args(cwd = cwd, prompt = Some("  "))))
    assert(blank.getMessage.nn.contains("-p needs a request"), blank.getMessage)
    // Informational/global-init actions do not depend on cwd or an explicit config.
    Cli.validate(Cli.Args(cwd = missingDir, help = true, config = Some(missingDir)))
    if Platform.isWindows then
      intercept[IllegalArgumentException](parse("-C", "C:work"))
      intercept[IllegalArgumentException](parse("-c", "NUL.json"))

  test("scripted runs deny permission requests without prompting unless approve-all is explicit"):
    val request = ExecRequest(List("git status"), "test")
    var asked = 0
    def interactive(request: PermissionRequest, timeout: Option[scala.concurrent.duration.FiniteDuration]) =
      asked += 1
      PermissionAnswer(Decision.AllowOnce)
    val scripted = SessionCore.SessionPrompter(Cli.Args(prompt = Some("work")), interactive)
    val denied = intercept[SecurityException](scripted.ask(request))
    assert(denied.getMessage.nn.contains("non-interactive run cannot ask"), denied.getMessage)
    // The refusal names what was asked for: a script's log holds nothing else of it.
    assert(denied.getMessage.nn.contains("Run commands; reason: test; command 1: git status"), denied.getMessage)
    assertEquals(asked, 0)
    val approved = SessionCore.SessionPrompter(Cli.Args(prompt = Some("work"), approveAll = true), interactive)
    assertEquals(approved.ask(request), Decision.AllowSession)
    assertEquals(asked, 0)
    val normal = SessionCore.SessionPrompter(Cli.Args(), interactive)
    assertEquals(normal.ask(request), Decision.AllowOnce)
    assertEquals(asked, 1)

  test("askAndPersist saves on AllowAlways and downgrades to AllowSession if saving fails"):
    val request = ExecRequest(List("npm test"), "run tests")
    val infos = scala.collection.mutable.ListBuffer[String]()
    val errors = scala.collection.mutable.ListBuffer[String]()

    val saved = SessionCore.askAndPersist(
      request,
      _ => Some(".atc/config.json"),
      (_, target) =>
        assertEquals(target, Some(".atc/config.json"))
        PermissionAnswer(Decision.AllowAlways)
      ,
      Nil,
      _ => "saved to .atc/config.json",
      infos += _,
      errors += _,
    )
    assertEquals(saved.decision, Decision.AllowAlways)
    assertEquals(infos.toList, List("saved to .atc/config.json"))
    assertEquals(errors.toList, Nil)

    infos.clear()
    val failed = SessionCore.askAndPersist(
      request,
      _ => Some(".atc/config.json"),
      (_, _) => PermissionAnswer(Decision.AllowAlways),
      Nil,
      _ => throw IllegalArgumentException("disk full"),
      infos += _,
      errors += _,
    )
    assertEquals(failed.decision, Decision.AllowSession)
    assertEquals(infos.toList, Nil)
    assert(errors.exists(_.contains("could not be saved: disk full")), errors.toString)

  test("only validated, canonical network edits reach the project config"):
    val saved = scala.collection.mutable.ListBuffer.empty[PermissionRequest]
    def approve(hosts: List[String]) = SessionCore.askAndPersist(
      NetRequest(List("example.com"), "read docs"),
      _ => Some(".atc/config.json"),
      (_, _) => PermissionAnswer(Decision.AllowAlways, Some(hosts)),
      List(NetworkPattern.parse("blocked.example.com")),
      req => { saved += req; "saved" },
      _ => (),
      _ => (),
    )
    for targets <- List(Nil, List("blocked.example.com"), List("ftp://example.com")) do
      assertEquals(approve(targets), PermissionAnswer(Decision.Deny))
    assertEquals(saved.toList, Nil)
    val canonical = List("https://example.com/docs")
    assertEquals(
      approve(List("https://example.com/docs/", "https://example.com/docs")),
      PermissionAnswer(Decision.AllowAlways, Some(canonical)),
    )
    assertEquals(saved.toList, List(NetRequest(canonical, "read docs")))

  test("supports --flag=value syntax and validates --output json"):
    val parsed = parse("--model=gpt", "--mode=readonly", "--output=json", "--prompt=a=b")
    assertEquals(parsed.model, Some("gpt"))
    assertEquals(parsed.mode, Some(Mode.ReadOnly))
    assertEquals(parsed.output, Cli.OutputFormat.Json)
    assert(parsed.outputJson)
    assertEquals(parsed.prompt, Some("a=b"))

    val cwd = TestEnv.tempDir("atc-main-json")
    Cli.validate(Cli.Args(cwd = cwd, prompt = Some("hi"), output = Cli.OutputFormat.Json))
    val requiresPrompt = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, output = Cli.OutputFormat.Json))
    )
    assert(requiresPrompt.getMessage.nn.contains("requires -p"), requiresPrompt.getMessage)
    // --help skips the -p requirement even when --output json is present.
    Cli.validate(Cli.Args(cwd = cwd, output = Cli.OutputFormat.Json, help = true))

    val badFmt = intercept[IllegalArgumentException](parse("--output", "yaml"))
    assert(badFmt.getMessage.nn.contains("Unknown output format"), badFmt.getMessage)

  test("parses and validates --server flag constraints"):
    val parsed = parse("--ide", "--mode", "local")
    assert(parsed.server)
    assertEquals(parsed.client, Cli.Client.Panels)
    assert(parse("--server").server)
    assertEquals(parse("--server", "--client", "menus").client, Cli.Client.Menus)
    intercept[IllegalArgumentException](parse("--server", "--client", "browser"))
    assertEquals(parsed.mode, Some(Mode.Local))
    val cwd = TestEnv.tempDir("atc-main-ide")
    Cli.validate(Cli.Args(cwd = cwd, server = true))
    val withPrompt = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, server = true, prompt = Some("hi")))
    )
    assert(withPrompt.getMessage.nn.contains("--server cannot be used with -p"), withPrompt.getMessage)
    val withJson = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, server = true, output = Cli.OutputFormat.Json))
    )
    assert(withJson.getMessage.nn.contains("--server cannot be used with --output json"), withJson.getMessage)
    val withInit = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, server = true, init = true))
    )
    assert(withInit.getMessage.nn.contains("--server cannot be used with --init"), withInit.getMessage)

  test("parses and validates repeatable -i / --image flags"):
    val cwd = TestEnv.tempDir("atc-main-images")
    val img1 = Files.writeString(cwd.resolve("a.png"), "placeholder").nn
    val img2 = Files.writeString(cwd.resolve("b.png"), "placeholder").nn
    val parsed = parse("-C", cwd.toString, "-i", "a.png", "--image=b.png", "-p", "describe")
    assertEquals(parsed.images, List(img1, img2))
    Cli.validate(parsed)

    val missing = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, prompt = Some("hi"), images = List(cwd.resolve("missing.png").nn)))
    )
    assert(missing.getMessage.nn.contains("does not exist"), missing.getMessage)

    val dir = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, prompt = Some("hi"), images = List(cwd)))
    )
    assert(dir.getMessage.nn.contains("not a regular file"), dir.getMessage)

    val withIde = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(cwd = cwd, server = true, images = List(img1)))
    )
    assert(withIde.getMessage.nn.contains("-i / --image cannot be used with --server"), withIde.getMessage)

    val tooMany = intercept[IllegalArgumentException](
      Cli.validate(Cli.Args(
        cwd = cwd,
        prompt = Some("hi"),
        images = List.fill(atc.llm.Images.MaxImagesPerMessage + 1)(img1)
      ))
    )
    assert(tooMany.getMessage.nn.contains("Too many images"), tooMany.getMessage)

  test("--auto-reject parses optional seconds (default 0), validates range, and checks conflicts"):
    assertEquals(parse().autoReject, None)
    assertEquals(parse("--auto-reject").autoReject, Some(0))
    assertEquals(parse("--auto-reject", "30").autoReject, Some(30))
    assertEquals(parse("--auto-reject=45").autoReject, Some(45))
    assertEquals(parse("--auto-reject", "0").autoReject, Some(0))
    val withNextFlag = parse("--auto-reject", "--mode", "local")
    assertEquals(withNextFlag.autoReject, Some(0))
    assertEquals(withNextFlag.mode, Some(atc.perms.Mode.Local))
    val withShortFlag = parse("--auto-reject", "-m", "gpt-5")
    assertEquals(withShortFlag.autoReject, Some(0))
    assertEquals(withShortFlag.model, Some("gpt-5"))

    for bad <- List(List("--auto-reject", "-5"), List("--auto-reject", "86401"), List("--auto-reject=-1")) do
      val err = intercept[IllegalArgumentException](parse(bad*))
      assert(err.getMessage.nn.contains("0 to 86400"), err.getMessage)
    for bad <- List(List("--auto-reject", "abc"), List("--auto-reject=abc"), List("--auto-reject=")) do
      val err = intercept[IllegalArgumentException](parse(bad*))
      assert(err.getMessage.nn.contains("--auto-reject expects an integer"), err.getMessage)

    val cwd = TestEnv.tempDir("atc-main-auto-reject")
    val outOfRange = intercept[IllegalArgumentException](Cli.validate(Cli.Args(cwd = cwd, autoReject = Some(-1))))
    assert(outOfRange.getMessage.nn.contains("0 to 86400"), outOfRange.getMessage)
    val conflict = intercept[IllegalArgumentException](Cli.validate(parse("--auto-reject", "--approve-all")))
    assert(conflict.getMessage.nn.contains("pick one"), conflict.getMessage)
    val conflictTimed = intercept[IllegalArgumentException](Cli.validate(parse("--auto-reject", "30", "--approve-all")))
    assert(conflictTimed.getMessage.nn.contains("pick one"), conflictTimed.getMessage)
    val ideAutoReject =
      intercept[IllegalArgumentException](Cli.validate(Cli.Args(cwd = cwd, server = true, autoReject = Some(0))))
    assert(ideAutoReject.getMessage.nn.contains("cannot be used with --auto-reject"), ideAutoReject.getMessage)
    // Terminal server clients (`menus` / `plain`) may use `--auto-reject`.
    Cli.validate(Cli.Args(cwd = cwd, server = true, client = Cli.Client.Menus, autoReject = Some(30)))
    Cli.validate(Cli.Args(cwd = cwd, server = true, client = Cli.Client.Plain, autoReject = Some(0)))
