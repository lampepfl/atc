package atc.commands

import atc.TestEnv
import atc.config.{Config, ConfigEdits, ProjectTrust}

import java.nio.file.Files

/** The settings `/config` changes: what a typed value means, and how the value in force reads. */
class ConfigCommandsSuite extends munit.FunSuite:
  import ConfigCommands.Setting.*

  test("typed values become config values, and anything else is refused with what is allowed"):
    assertEquals(PredictInput.parse("off"), Right(ujson.False))
    assertEquals(WebSearch.parse(" TRUE "), Right(ujson.True))
    assertEquals(Notifications.parse("Bell"), Right(ujson.Str("bell")))
    assertEquals(Startup.parse(" RESUME "), Right(ujson.Str("resume")))
    assertEquals(Startup.current(Config()), "ask")
    assert(Startup.parse("restart").isLeft)
    assertEquals(AutoCompactThreshold.parse("0.5"), Right(ujson.Num(0.5)))
    assertEquals(AutoCompactThreshold.parse("-0.0"), Right(ujson.Num(0.0)))
    assertEquals(CompactKeepRatio.parse("0"), Right(ujson.Num(0)))
    assertEquals(ApiReference.parse("FULL"), Right(ujson.Str("full")))
    assert(ApiReference.parse("short").left.exists(_.contains("compact | full")))
    assertEquals(PredictInput.parse("maybe"), Left("predictInput is true or false, not 'maybe'"))
    assertEquals(Notifications.parse("loud").left.map(_.contains("auto | system | terminal | bell | off")), Left(true))
    for bad <- List("1.5", "-0.1", "NaN", "Infinity", "half") do
      assert(AutoCompactThreshold.parse(bad).isLeft, bad)

  test("every offered choice parses, and the value in force reads as one"):
    for setting <- values; choice <- setting.choices do assert(setting.parse(choice).isRight, s"${setting.key} $choice")
    val defaults = Config()
    for setting <- values do assert(setting.choices.contains(setting.current(defaults)), setting.key)
    assertEquals(AutoCompactThreshold.current(Config(autoCompactThreshold = 0.75)), "0.75")

  test("settings are named case-insensitively; policy settings are not among them"):
    assertEquals(named("AUTOCOMPACTTHRESHOLD"), Some(AutoCompactThreshold))
    assertEquals(named("maxToolCalls"), None)

  test("a project config that is a link, or lies in a linked .atc, is not written"):
    // A repository can ship either, pointing the write at a file of the user's.
    val atcDir = TestEnv.tempDir("atc-home")
    val victim = TestEnv.tempDir("atc-victim").resolve("settings.json").nn
    Files.writeString(victim, """{ "model": "kept" }""")
    def refused(config: java.nio.file.Path): Unit =
      val root = config.getParent.nn.getParent.nn
      val e = intercept[IllegalArgumentException]:
        ConfigEdits.editConfigs(root, atcDir, List(config))(Config.setTopLevel(config, "model", ujson.Str("x")))(())
      assert(e.getMessage.nn.contains("is a symbolic link"), e.getMessage)
      assertEquals(Files.readString(victim), """{ "model": "kept" }""")
    val linkedFile = TestEnv.tempDir("atc-project")
    Files.createDirectories(linkedFile.resolve(".atc"))
    assume(TestEnv.trySymbolicLink(Config.projectPath(linkedFile), victim), "symbolic links are unavailable")
    refused(Config.projectPath(linkedFile))
    val linkedDir = TestEnv.tempDir("atc-project")
    Files.writeString(victim.resolveSibling("config.json"), """{ "model": "kept" }""")
    Files.createSymbolicLink(linkedDir.resolve(".atc"), victim.getParent)
    refused(Config.projectPath(linkedDir))
    assertEquals(Files.readString(victim.resolveSibling("config.json")), """{ "model": "kept" }""")
    // The global config is the user's own: a link they made there is written through.
    val global = atcDir.resolve("config.json").nn
    Files.createSymbolicLink(global, victim)
    ConfigEdits.editConfigs(
      linkedFile,
      atcDir,
      List(global)
    )(Config.setTopLevel(global, "model", ujson.Str("x")))(())
    assertEquals(ujson.read(Files.readString(victim))("model").str, "x")

  test("a config edit keeps a trusted project trusted, and a failed one restores the files and the trust"):
    val atcDir = TestEnv.tempDir("atc-home")
    def project(trusted: Boolean) =
      val root = TestEnv.tempDir("atc-project")
      Files.createDirectories(root.resolve(".atc"))
      Files.writeString(Config.projectPath(root), """{ "commands": ["ls"] }""")
      if trusted then ProjectTrust.trust(root, atcDir)
      root
    def webSearch(root: java.nio.file.Path) = Config.setTopLevel(Config.projectPath(root), "webSearch", ujson.True)
    val trusted = project(trusted = true)
    ConfigEdits.editConfigs(trusted, atcDir, List(Config.projectPath(trusted)))(webSearch(trusted))(())
    assertEquals(ProjectTrust.pending(trusted, atcDir), None, "the user's own edit keeps it trusted")
    val untrusted = project(trusted = false)
    ConfigEdits.editConfigs(untrusted, atcDir, List(Config.projectPath(untrusted)))(webSearch(untrusted))(())
    assert(ProjectTrust.pending(untrusted, atcDir).isDefined, "and does not trust one that was not")
    val config = Config.projectPath(trusted)
    val before = Files.readString(config)
    val global = atcDir.resolve("config.json").nn
    intercept[IllegalStateException]:
      ConfigEdits.editConfigs(trusted, atcDir, List(config, global)) {
        Config.setTopLevel(config, "hosts", ujson.Arr("example.com"))
        Config.setTopLevel(global, "model", ujson.Str("m"))
      }(throw IllegalStateException("the reload failed"))
    assertEquals(Files.readString(config), before)
    assert(!Files.exists(global), "the global config it created is gone")
    assertEquals(ProjectTrust.pending(trusted, atcDir), None)

  test("rolling back a failed edit of a symlinked global config restores its target and keeps the link"):
    val atcDir = TestEnv.tempDir("atc-home-link")
    val target = TestEnv.tempDir("atc-shared").resolve("global.json").nn
    val original = """{ "model": "before" }"""
    Files.writeString(target, original)
    val global = atcDir.resolve("config.json").nn
    assume(TestEnv.trySymbolicLink(global, target), "symbolic links are unavailable")
    intercept[IllegalStateException]:
      ConfigEdits.editConfigs(atcDir, atcDir, List(global)) {
        Config.setTopLevel(global, "model", ujson.Str("after"))
      }(throw IllegalStateException("reload failed"))
    assert(Files.isSymbolicLink(global), "rollback must preserve the symbolic link")
    assertEquals(Files.readString(target), original)
