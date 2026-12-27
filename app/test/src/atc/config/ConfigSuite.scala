package atc.config

import atc.TestEnv
import atc.perms.{Access, Decision, EnvironmentRule, GlobMatcher, Mode, Policy}

import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, Path}

/** ATC's configuration: JSON parsing, layered merge, file-rule construction,
  * access-level parsing and API-key resolution. */
class ConfigSuite extends munit.FunSuite:
  /** Load with an absent global layer, so a test never depends on the machine's
    * own `~/.atc/config.json`. Layer combination and project trust are `LayerSuite`. */
  private def load(dir: Path, explicit: Option[Path]): Configuration =
    Config.load(dir, explicit, dir.resolve("no-such-global.json").nn, trustProject = true)

  /** Load `file` as the explicit config, from its own directory. */
  private def load(file: Path): Configuration = load(file.getParent.nn, Some(file))

  private def tempDir(): Path = TestEnv.tempDir("atc-cfg")

  private def writeCfg(dir: Path, name: String, json: String): Path =
    val p = dir.resolve(name)
    Files.writeString(p, json)
    p

  /** `json` as the `config.json` of a fresh directory. */
  private def configFile(json: String): Path = writeCfg(tempDir(), "config.json", json)

  /** The message of the error that loading `json` raises. */
  private def loadError(json: String)(using munit.Location): String =
    intercept[IllegalArgumentException](load(configFile(json))).getMessage.nn

  // ── Access.parse ────────────────────────────────────────────────

  test("Access.parse accepts the documented spellings"):
    assertEquals(Access.parse("none"), Access.None)
    assertEquals(Access.parse("deny"), Access.None)
    assertEquals(Access.parse("read"), Access.Read)
    assertEquals(Access.parse("r"), Access.Read)
    assertEquals(Access.parse("ro"), Access.Read)
    assertEquals(Access.parse("write"), Access.Write)
    assertEquals(Access.parse("rw"), Access.Write)
    assertEquals(Access.parse("read-write"), Access.Write)
    assertEquals(Access.parse("  WRITE "), Access.Write)
  test("Access.parse rejects an unknown level"):
    val e = intercept[IllegalArgumentException](Access.parse("execute"))
    assert(e.getMessage.nn.contains("execute"), e.getMessage)

  // ── defaults ────────────────────────────────────────────────────

  test("an empty config has the documented defaults"):
    val c = Config()
    assertEquals(c.model, None)
    assertEquals(c.safeMode, true)
    assertEquals(c.executionTimeoutMs, Some(300000L))
    assertEquals(c.maxToolCalls, 200)
    assertEquals(c.maxToolOutputChars, 40000)
    assert(c.files.isEmpty && c.commands.isEmpty && c.hosts.isEmpty && c.env.isEmpty)
    assert(c.denyCommands.isEmpty && c.denyHosts.isEmpty && c.denyEnv.isEmpty)
    assertEquals(c.respectGitignore, true)

  test("the starting global config protects the usual secrets and its own directory"):
    // Asserted as properties, not as a list: the template is meant to be edited.
    val start = upickle.default.read[Config](ujson.read(Config.globalTemplate))
    val classified = start.files.filter(_.classified.contains(true)).map(_.path)
    for expected <- List(".ssh", ".env", ".env.*", "*.pem", "id_rsa", ".aws") do
      assert(classified.contains(expected), s"missing $expected")
    val ownConfig = start.files.find(_.path == ".atc").get
    assertEquals(ownConfig.access, Some("none"))
    assert(ownConfig.locked, "the config that grants everything must not be reachable")
    assert(start.commands.isEmpty, "a fresh config grants no command")
    for command <- List("rm -rf /tmp/example", "sudo", "sudo -s") do
      assert(start.denyCommands.exists(GlobMatcher.matchesCommand(command, _)), s"must deny `$command`")

  test("the starting global config denies common command shells"):
    val denied = upickle.default.read[Config](ujson.read(Config.globalTemplate)).denyCommands
    val shellInvocations = List(
      "sh" -> "sh -c true",
      "bash" -> "bash -c true",
      "dash" -> "dash -c true",
      "ash" -> "ash -c true",
      "zsh" -> "zsh -c true",
      "ksh" -> "ksh -c true",
      "ksh93" -> "ksh93 -c true",
      "mksh" -> "mksh -c true",
      "fish" -> "fish -c true",
      "csh" -> "csh -c true",
      "tcsh" -> "tcsh -c true",
      "cmd" -> "cmd /c echo ok",
      "powershell" -> "powershell -Command Write-Output ok",
      "pwsh" -> "pwsh -Command Write-Output ok",
      "wsl" -> "wsl -e sh -c true",
      "git-bash" -> "git-bash --cd-to-home",
    )
    for (bare, withArgs) <- shellInvocations do
      assert(denied.contains(bare), s"the starting denyCommands must contain the bare shell name `$bare`")
      for command <- List(bare, withArgs) do
        assert(
          denied.exists(GlobMatcher.matchesCommand(command, _)),
          s"the starting denyCommands must refuse shell invocation `$command`: ${denied.mkString(", ")}",
        )

  test("the starting global config denies dangerous environment overrides"):
    val denied = upickle.default.read[Config](ujson.read(Config.globalTemplate)).denyEnv
    for
      name <- List(
        "LD_PRELOAD",
        "LD_LIBRARY_PATH",
        "DYLD_INSERT_LIBRARIES",
        "PATH",
        "BASH_ENV",
        "ENV",
        "GIT_CONFIG",
        "GIT_CONFIG_COUNT",
        "GIT_SSH_COMMAND",
        "GIT_EXEC_PATH",
        "GIT_EXTERNAL_DIFF",
        "JAVA_TOOL_OPTIONS",
        "JDK_JAVA_OPTIONS",
        "_JAVA_OPTIONS",
        "NODE_OPTIONS",
        "PYTHONPATH",
        "PYTHONSTARTUP",
      )
    do
      assert(denied.exists(EnvironmentRule.matchesName(name, _)), s"starter global config must deny $name overrides")
    assert(!denied.exists(EnvironmentRule.matchesName("APP_MODE", _)))

  test("a provider may list no models: an endpoint whose models are listed or filled in later"):
    val json = """{ "providers": { "openrouter": { "api": "openai", "url": "https://openrouter.ai/api/v1" } } }"""
    val loaded = load(configFile(json))
    assertEquals(loaded.settings.providers("openrouter").models, Map.empty[String, ModelConfig])
    val catalog = ModelCatalog.from(loaded.settings)
    assertEquals(catalog.configured, Nil, "it configures no model")
    assertEquals(catalog.discoverable.map(_.provider), List("openrouter"), "it lists its own")
    // and a later layer can add one without repeating the endpoint
    val withModel = upickle.default.read[Config](Configuration.mergeJson(
      ujson.read(json).obj,
      ujson.read(
        """{ "providers": { "openrouter": { "models": { "sonnet": { "name": "anthropic/claude-sonnet-4.5" } } } } }"""
      ).obj
    ))
    val spec = ModelCatalog.from(withModel).find("sonnet")
    assertEquals(spec.modelId, "anthropic/claude-sonnet-4.5") // a model *name* may contain a slash
    assertEquals(spec.baseUrl, Some("https://openrouter.ai/api/v1"))

  test("the starting global config is a usable set of providers"):
    val start = upickle.default.read[Config](ujson.read(Config.globalTemplate))
    assert(start.providers.nonEmpty)
    assert(start.providers.forall((_, p) => p.api.exists(_.nonEmpty)), start.toString)
    assert(start.providers.forall((_, p) => p.models.isEmpty), "each provider lists its own models")
    assertEquals(start.model, None, "no model is named before one is listed")
    assertEquals(start.classifiedModel, None, "a classified model is chosen deliberately")

  // ── parsing a single file ───────────────────────────────────────

  test("a full config parses into the model"):
    val cfg = configFile(
      """
      {
        "model": "claude", "classifiedModel": "local",
        "providers": {
          "anthropic": { "api": "anthropic",
            "models": { "claude": { "name": "claude-opus-5", "webSearch": true } } },
          "ollama": { "api": "openai", "url": "http://localhost:11434/v1",
            "models": { "local": {} } }
        },
        "files": [ { "path": ".", "access": "write" }, { "path": "secrets", "classified": true } ],
        "commands": ["git status"], "hosts": ["*.scala-lang.org"],
        "safeMode": false, "maxToolCalls": 10
      }
    """
    )
    val loaded = load(cfg)
    val c = loaded.settings
    assertEquals(loaded.layers.flatMap(_.path), List(cfg))
    assertEquals(c.model, Some("claude"))
    assertEquals(c.classifiedModel, Some("local"))
    assertEquals(c.providers("anthropic").models("claude").name, Some("claude-opus-5"))
    // `name` defaults to the alias, and provider settings reach the resolved model
    val local = ModelCatalog.from(c).find("local")
    assertEquals(local.modelId, "local")
    assertEquals(local.api, "openai")
    assertEquals(local.baseUrl, Some("http://localhost:11434/v1"))
    assertEquals(local.apiKey, None) // keys live in keys.properties, never in a config
    // the file's own rules come after the built-in layer's
    assertEquals(loaded.rules.takeRight(2).map(_.rule.path), List(".", "secrets"))
    assertEquals(loaded.rules.last.rule.classified, Some(true))
    assertEquals(c.commands, List("git status"))
    assertEquals(c.safeMode, false)
    assertEquals(c.maxToolCalls, 10)

  test("UTF-8 BOMs from Windows editors are accepted and preserved when editing"):
    val cfg = configFile("\uFEFF{\r\n  \"safeMode\": true\r\n}\r\n")
    assert(load(cfg).settings.safeMode)
    Config.setTopLevel(cfg, "safeMode", ujson.Bool(false))
    val edited = Files.readString(cfg).nn
    assert(edited.startsWith("\uFEFF{\r\n"), edited)
    assertEquals(ujson.read(edited.stripPrefix("\uFEFF"))("safeMode").bool, false)

  test("a reasoning style fills in the effort, or leaves its member out without one"):
    val fragment = ujson.read("""{ "extra_body": { "google": { "thinking_config":
      { "include_thoughts": true, "thinking_level": "{effort}" } } } }""")
    assertEquals(
      ReasoningStyle.withEffort(fragment, Some("high"))("extra_body")("google")("thinking_config"),
      ujson.Obj("include_thoughts" -> true, "thinking_level" -> "high"),
    )
    assertEquals(
      ReasoningStyle.withEffort(fragment, None)("extra_body")("google")("thinking_config"),
      ujson.Obj("include_thoughts" -> true),
    )
    val gemini = upickle.default.read[Config](ujson.read(Config.globalTemplate)).providers("gemini")
    assertEquals(gemini.reasoningStyle.flatMap(_.tags), Some(List("<thought>", "</thought>")))

  test("a reasoning style is checked: Chat Completions only, JSON objects, two tags"):
    def problem(provider: String) = loadError(s"""{ "providers": { "p": $provider } }""")
    assert(problem("""{ "api": "anthropic", "reasoningStyle": { "tags": ["<t>", "</t>"] } }""").contains("api openai"))
    assert(
      problem("""{ "api": "openai", "reasoningStyle": { "request": [1] } }""").contains("request must be a JSON object")
    )
    assert(problem("""{ "api": "openai", "reasoningStyle": { "tags": ["<t>"] } }""").contains("two non-empty strings"))

  test("a malformed config file is a clear error"):
    val message = loadError("{ not json ]")
    assert(message.contains("Cannot parse config"), message)

  test("a config that cannot be read says why and where, not only a JSON path"):
    // A trailing comma: the reader's path for it names the member before, so the line and column are given.
    val syntax = loadError("{ \"providers\": {},\n \"files\": [ { \"path\": \".\" }, ]\n}")
    assert(syntax.contains("line 2, column 30: expected json value"), syntax)
    assert(!syntax.contains("$["), syntax)
    assert(loadError("""{ "commands": "ls" }""").endsWith("commands: expected sequence got string"))
    assert(
      loadError("""{ "files": [ { "access": "read" } ] }""").endsWith("files[0]: missing keys in dictionary: path")
    )
    assert(loadError("""{ "files": [ { "path": ".", "classified": "yes" } ] }""").contains("files[0].classified: "))
    assert(loadError("""{ "maxToolCalls": "many" }""").endsWith("maxToolCalls: must be a number (was many)"))

  test("a non-object config file is rejected"):
    val message = loadError("[1, 2, 3]")
    assert(message.contains("must be a JSON object"), message)

  test("invalid runtime limits are rejected while loading config"):
    val message = loadError("""{ "maxToolOutputChars": 0 }""")
    assert(message.contains("maxToolOutputChars"), message)

  test("a null for a setting that is not optional, or a fraction for a whole number, is rejected with its file"):
    def rejected(json: String): String =
      val cfg = configFile(json)
      val e = intercept[IllegalArgumentException](load(cfg))
      assert(e.getMessage.nn.startsWith(s"Invalid config $cfg: "), e.getMessage)
      e.getMessage.nn
    for
      key <- List(
        "files",
        "denyCommands",
        "denyEnv",
        "commands",
        "env",
        "providers",
        "notifications",
        "safeMode",
        "maxToolCalls"
      )
    do
      val message = rejected(s"""{ "$key": null }""")
      assert(message.endsWith(s": $key must not be null"), message)
    def model(settings: String) = s"""{ "providers": { "p": { "api": "echo", "models": { "m": $settings } } } }"""
    assert(rejected("""{ "providers": { "p": null } }""").endsWith("providers.p must not be null"))
    assert(
      rejected("""{ "providers": { "p": { "api": "echo", "models": null } } }""").endsWith("models must not be null")
    )
    assert(rejected(model("null")).endsWith("providers.p.models.m must not be null"))
    assert(rejected(model("""{ "efforts": ["low", null] }""")).endsWith("m.efforts[1] must not be null"))
    assert(
      rejected("""{ "files": [ { "path": ".", "locked": null } ] }""").endsWith("files[0].locked must not be null")
    )
    assert(rejected("""{ "maxToolCalls": 1e10 }""").endsWith("in range (was 10000000000)"))
    assert(rejected("""{ "maxToolOutputChars": 1.5 }""").endsWith("must be a whole number in range (was 1.5)"))
    assert(rejected("""{ "executionTimeoutMs": 1e30 }""").contains("executionTimeoutMs must be a whole number"))
    assert(rejected(model("""{ "maxTokens": 2.5 }""")).contains("providers.p.models.m.maxTokens must be a whole"))
    // A null unsets an optional setting, and a reasoning style's request is JSON taken as written.
    val ok = configFile(
      """{ "executionTimeoutMs": null, "classifiedModel": null, "maxToolCalls": 1e3,
        |  "providers": { "p": { "api": "openai", "reasoningStyle": { "request": { "x": null } },
        |                         "models": { "m": { "maxTokens": 4096.0 } } } } }""".stripMargin
    )
    val settings = load(ok).settings
    assertEquals(settings.executionTimeoutMs, None)
    assertEquals(settings.maxToolCalls, 1000)
    assertEquals(settings.providers("p").models("m").maxTokens, Some(4096))

  test("autoReject accepts null or 0..86400 seconds and rejects invalid types or values"):
    assertEquals(load(configFile("""{ "autoReject": null }""")).settings.autoReject, None)
    assertEquals(load(configFile("""{ "autoReject": 0 }""")).settings.autoReject, Some(0))
    assertEquals(load(configFile("""{ "autoReject": 60 }""")).settings.autoReject, Some(60))
    assertEquals(load(configFile("""{ "autoReject": 86400 }""")).settings.autoReject, Some(86400))
    for bad <- List("""{ "autoReject": -1 }""", """{ "autoReject": 86401 }""") do
      val e = intercept[IllegalArgumentException](load(configFile(bad)))
      assert(e.getMessage.nn.contains("autoReject must be from 0 to 86400"), e.getMessage)
    for bad <- List("""{ "autoReject": true }""", """{ "autoReject": "30" }""", """{ "autoReject": 1.5 }""") do
      intercept[IllegalArgumentException](load(configFile(bad)))

  test("a key that is not a setting is rejected with its file, not skipped"):
    def rejected(json: String): String =
      val cfg = configFile(json)
      val e = intercept[IllegalArgumentException](load(cfg))
      assert(e.getMessage.nn.startsWith(s"Invalid config $cfg: "), e.getMessage)
      e.getMessage.nn
    def model(settings: String) = s"""{ "providers": { "p": { "api": "echo", "models": { "m": $settings } } } }"""
    // A misspelt deny list would otherwise load and deny nothing.
    val deny = rejected("""{ "denyComands": ["rm *"] }""")
    assert(deny.contains("denyComands is not a setting"), deny)
    assert(deny.contains("denyCommands"), "the message lists the settings: " + deny)
    assert(
      rejected("""{ "files": [ { "path": ".", "acess": "write" } ] }""").contains("files[0].acess is not a setting")
    )
    assert(rejected("""{ "files": [ { "path": ".env", "clasified": true } ] }""").contains("files[0].clasified is not"))
    assert(rejected("""{ "providers": { "p": { "api": "echo", "urll": "x" } } }""").contains("providers.p.urll is not"))
    assert(rejected(model("""{ "webSerch": true }""")).contains("providers.p.models.m.webSerch is not a setting"))
    // Names the user chooses, and JSON taken as written, are not settings to check.
    load(
      configFile(
        """{ "providers": { "any-name": { "api": "openai", "headers": { "x-any": "v" },
          |    "reasoningStyle": { "request": { "anything": { "nested": 1 } } },
          |    "models": { "any.alias": {} } } } }""".stripMargin
      )
    )

  test("a value of another kind than its setting is rejected, not converted"):
    def rejected(json: String): String =
      val cfg = configFile(json)
      val e = intercept[IllegalArgumentException](load(cfg))
      assert(e.getMessage.nn.startsWith(s"Invalid config $cfg: "), e.getMessage)
      e.getMessage.nn
    def model(settings: String) = s"""{ "providers": { "p": { "api": "echo", "models": { "m": $settings } } } }"""
    // The JSON reader takes each of these: "true" as true, 5 as "5", "0.5" as 0.5.
    assert(rejected("""{ "webSearch": "true" }""").endsWith("webSearch must be true or false (was \"true\")"))
    assert(rejected("""{ "safeMode": "false" }""").endsWith("safeMode must be true or false (was \"false\")"))
    assert(rejected(model("""{ "webSearch": "true" }""")).contains("providers.p.models.m.webSearch must be true"))
    assert(rejected("""{ "files": [ { "path": ".", "classified": "true" } ] }""").contains("files[0].classified must"))
    assert(rejected("""{ "classifiedModel": 5 }""").endsWith("classifiedModel must be a string (was 5)"))
    assert(
      rejected("""{ "hosts": ["a.example", 2130706433] }""").endsWith("hosts[1] must be a string (was 2130706433)")
    )
    assert(rejected("""{ "commands": [7] }""").endsWith("commands[0] must be a string (was 7)"))
    assert(rejected("""{ "denyEnv": [7] }""").endsWith("denyEnv[0] must be a string (was 7)"))
    assert(rejected("""{ "maxToolCalls": "7" }""").endsWith("maxToolCalls must be a number (was \"7\")"))
    assert(rejected("""{ "autoCompactThreshold": "0.5" }""").contains("autoCompactThreshold must be a number"))
    assert(rejected(model("""{ "maxTokens": "4096" }""")).contains("providers.p.models.m.maxTokens must be a number"))
    // A context window is the one number that may be written as text.
    val ok = configFile(model("""{ "contextWindow": "256k", "maxTokens": 4096, "temperature": 1 }"""))
    val settings = load(ok).settings.providers("p").models("m")
    assertEquals(settings.contextWindow.map(_.toInt), Some(256000))
    assertEquals(settings.temperature, Some(1.0))

  test("malformed env and denyEnv rules are rejected"):
    assert(loadError("""{ "env": { "APP_LOCKED": null } }""").contains("use denyEnv"))
    assert(loadError("""{ "env": { "APP_LOCKED": [] } }""").contains("use denyEnv"))
    assert(loadError("""{ "env": { "1BAD": "x" } }""").contains("invalid environment variable name pattern"))
    assert(loadError("""{ "env": { "A-B": "x" } }""").contains("invalid environment variable name pattern"))
    assert(loadError("""{ "env": { "FOO": 123 } }""").contains("expected a string or non-empty array of strings"))
    assert(loadError("""{ "env": { "FOO": ["ok", 1] } }""").contains("value patterns must be strings"))
    assert(loadError("""{ "env": { "FOO": "a\u0000b" } }""").contains("may not contain NUL"))
    assert(loadError("""{ "denyEnv": ["LD_PRELOAD=*"] }""").contains("invalid environment variable name pattern"))
    assert(loadError("""{ "denyEnv": [""] }""").contains("invalid environment variable name pattern"))

  test("a files entry with an unknown access level or an unusable pattern is rejected while loading"):
    val access = loadError("""{ "files": [ { "path": ".", "access": "rw2" } ] }""")
    assert(access.contains("Invalid config") && access.contains("rw2"), access)
    val glob = loadError("""{ "files": [ { "path": "src/[a", "access": "read" } ] }""")
    assert(glob.contains("Invalid config") && glob.contains("src/[a"), glob)
    loadError("""{ "files": [ { "path": "  " } ] }""")

  test("with no config file at all, nothing is configured and nothing is permitted"):
    val loaded = load(tempDir(), None)
    assert(loaded.layers.flatMap(_.path).isEmpty)
    assertEquals(loaded.layers, Nil)
    assertEquals(loaded.rules, Nil)
    assertEquals(loaded.settings.commands, Nil)

  test("the same config path is not merged twice"):
    val dir = tempDir()
    val projectDir = Files.createDirectories(dir.resolve(".atc")).nn
    val project = writeCfg(projectDir, "config.json", """{ "commands": ["git status"] }""")
    val loaded = load(dir, Some(project))
    assertEquals(loaded.layers.flatMap(_.path), List(project))
    // read once, in its project role
    assertEquals(loaded.layers.map(_.origin), List(Origin.Project))
    assertEquals(loaded.settings.commands, List("git status"))

  // ── layered merge (global ← project ← explicit) ─────────────────

  test("later layers override scalars, extend list keys and merge models"):
    val base = """
      { "model": "a", "safeMode": true, "files": [ {"path": "."} ], "commands": ["ls"],
        "providers": { "anthropic": { "api": "anthropic", "models": { "a": { "name": "m1" } } } } }
    """
    val over = """
      { "model": "b", "safeMode": false, "files": [ {"path": "secrets", "classified": true} ],
        "commands": ["git status"],
        "providers": { "openai": { "api": "openai-responses", "models": { "b": { "name": "m2" } } } } }
    """
    // load merges global(a) ← project ← explicit(b); this drives mergeJson directly.
    val merged = Configuration.mergeJson(ujson.read(base).obj, ujson.read(over).obj)
    val c = upickle.default.read[Config](merged)
    assertEquals(c.model, Some("b")) // scalar overridden
    assertEquals(c.safeMode, false) // scalar overridden
    assertEquals(c.files.map(_.path), List(".", "secrets")) // list extended
    assertEquals(c.commands, List("ls", "git status")) // list extended
    assertEquals(c.providers.keySet, Set("anthropic", "openai")) // providers merged
    assertEquals(ModelCatalog.from(c).labels, List("a", "b"))

  test("deny lists extend across layers, so a later layer cannot drop a deny pattern"):
    val a = ujson.read("""{ "commands": ["ls"], "denyCommands": ["rm *"], "denyHosts": ["*.internal"] }""").obj
    val b = ujson.read("""{ "commands": ["cat"], "denyCommands": ["curl *"] }""").obj
    val c = upickle.default.read[Config](Configuration.mergeJson(a, b))
    assertEquals(c.commands, List("ls", "cat"))
    assertEquals(c.denyCommands, List("rm *", "curl *"))
    assertEquals(c.denyHosts, List("*.internal"))

  test("a provider is merged field by field: models are added, a redefined alias replaced"):
    val a = ujson.read("""{ "providers": {
        "openai": { "api": "openai", "url": "http://old", "key": "k",
          "models": { "old": { "name": "v1", "webSearch": true } } },
        "anthropic": { "api": "anthropic", "models": { "claude": {} } } } }""").obj
    val b = ujson.read("""{ "providers": {
        "openai": { "api": "openai", "url": "http://new",
          "models": { "old": { "name": "v2" }, "fresh": { "name": "v3" } } } } }""").obj
    val c = upickle.default.read[Config](Configuration.mergeJson(a, b))
    val p = c.providers("openai")
    assertEquals(p.url, Some("http://new")) // provider scalar overridden
    assertEquals(p.models.keySet, Set("old", "fresh")) // model added, not replaced wholesale
    assertEquals(p.models("old").name, Some("v2")) // redefined alias replaced entirely
    assertEquals(p.models("old").webSearch, None) // ... including its dropped settings
    assertEquals(c.providers("anthropic").models.keySet, Set("claude")) // other providers untouched

  // ── API-key resolution ──────────────────────────────────────────

  test("a BOM-prefixed keys file is a properties file, and an empty value is not a binding"):
    val unset = "ATC_TEST_KEY_" + ProcessHandle.current().pid()
    val file = tempDir().resolve(Config.KeysFile).nn
    Files.writeString(
      file,
      s"""|\uFEFF# a comment
          |! also a comment
          |
          |DEEPSEEK_API_KEY=sk-secret
          |COLON_KEY: colon value
          |SPACED_KEY = spaced
          |ESCAPED_KEY=with\\=sign
          |BLANK_KEY=
          |""".stripMargin
    )
    val keys = KeyBindings.load(List(file))
    assertEquals(keys.get("DEEPSEEK_API_KEY"), Some("sk-secret"))
    assertEquals(keys.get("COLON_KEY"), Some("colon value")) // `:` separates too, as in any .properties
    assertEquals(keys.get("SPACED_KEY"), Some("spaced"))
    assertEquals(keys.get("ESCAPED_KEY"), Some("with=sign"))
    assertEquals(keys.get("BLANK_KEY"), None) // an empty value means "not set"
    assertEquals(keys.get(unset), None)
    // the blank one is not listed
    assertEquals(keys.names, List("COLON_KEY", "DEEPSEEK_API_KEY", "ESCAPED_KEY", "SPACED_KEY"))

  test("the warning about a keys file other users can read shows its path without terminal controls"):
    assume(!atc.platform.Platform.isWindows, "POSIX permissions")
    val dir = Files.createDirectories(tempDir().resolve("a\u001b]0;x\u0007b")).nn
    val file = dir.resolve(Config.KeysFile).nn
    Files.writeString(file, "SHARED_KEY=value\n")
    Files.setPosixFilePermissions(file, java.nio.file.attribute.PosixFilePermissions.fromString("rw-r--r--"))
    val keys = KeyBindings.load(List(file))
    assertEquals(keys.get("SHARED_KEY"), Some("value"))
    assertEquals(keys.warnings.size, 1, keys.warnings.toString)
    val warning = keys.warnings.head
    assert(warning.contains("a]0;xb") && warning.contains("can be read by other users"), warning)
    assert(!warning.exists(c => c == '\u001b' || c == '\u0007'), warning)

  test("a ${VAR} in a provider's key is resolved through the bindings, then the environment"):
    val file = writeCfg(tempDir(), Config.KeysFile, "DEEPSEEK_API_KEY=sk-secret\n")
    val keys = KeyBindings.load(List(file))
    def spec(p: ProviderConfig) =
      ModelCatalog.from(Config(providers = Map("deepseek" -> p)), keys).find("m")
    val models = Map("m" -> ModelConfig())
    assertEquals(
      spec(ProviderConfig(Some("openai"), key = Some("${DEEPSEEK_API_KEY}"), models = models)).apiKey,
      Some("sk-secret")
    )
    assertEquals(
      spec(ProviderConfig(Some("openai"), keyEnv = Some("DEEPSEEK_API_KEY"), models = models)).apiKey,
      Some("sk-secret")
    )
    assertEquals(spec(ProviderConfig(Some("openai"), key = Some("literal"), models = models)).apiKey, Some("literal"))
    assertEquals(spec(ProviderConfig(Some("openai"), models = models)).apiKey, None)
    // and it never reaches a message or a log through toString
    val s = spec(ProviderConfig(Some("openai"), key = Some("${DEEPSEEK_API_KEY}"), models = models))
    assert(!s.toString.contains("sk-secret"), s.toString)

  test("the starting keys file binds the variables the starting config names"):
    val named = "\\$\\{([A-Za-z_][A-Za-z0-9_]*)\\}".r
      .findAllMatchIn(Config.globalTemplate).map(_.group(1).nn).toSet - "ATC_SESSION" // filled in per conversation
    val bound = Config.keysTemplate.linesIterator.filter(_.contains("=")).map(_.takeWhile(_ != '=').trim).toSet
    assertEquals(named -- bound, Set.empty[String], "every ${VAR} the config names should have a line to fill in")

  // ── Configuration.fileRules ──────────────────────────────────────────────

  test("fileRules carries each rule's origin and parses its access level"):
    val cfg = configFile(
      """
      { "files": [ { "path": ".", "access": "read" },
                   { "path": "build", "access": "write", "locked": true },
                   { "path": "secrets", "classified": true } ] }
    """
    )
    val dir = cfg.getParent.nn
    val rules = load(cfg).fileRules(dir)
    val configured = rules
    assertEquals(configured.map(_.access), List(Some(Access.Read), Some(Access.Write), None))
    assert(configured.forall(_.grantsWithin.isEmpty), "an explicit -c file grants wherever it matches")
    assert(configured(1).locked)
    assert(configured(2).pattern.matches(dir.resolve("sub/secrets/k")))
    // the summary folds the classified-only rules into one line
    val summary = Policy(rules, Nil, Nil, _ => Decision.Deny).summary
    assertEquals(summary.linesIterator.count(_.contains("classified patterns")), 1, summary)
    assert(summary.contains("classified patterns: secrets"), summary)

  test("contextWindow takes a number, a numeric string, or k/m suffixes; anything else is a clear error"):
    def parsed(json: String): Option[Int] =
      upickle.default.read[ModelConfig](ujson.read(json)).contextWindow.map(_.toInt)
    assertEquals(parsed("""{ "contextWindow": 200000 }"""), Some(200000))
    assertEquals(parsed("""{ "contextWindow": "200000" }"""), Some(200000))
    assertEquals(parsed("""{ "contextWindow": "256k" }"""), Some(256000))
    assertEquals(parsed("""{ "contextWindow": "1m" }"""), Some(1000000))
    assertEquals(parsed("""{ "contextWindow": "1M" }"""), Some(1000000))
    assertEquals(parsed("""{ "contextWindow": "1.5m" }"""), Some(1500000))
    assertEquals(parsed("""{ "contextWindow": " 128 K " }"""), Some(128000))
    assertEquals(parsed("""{}"""), None)
    for bad <- List("\"abc\"", "\"-5k\"", "\"\"", "0", "-1", "\"0k\"", "1.5", "3e9", "true", "\"1g\"") do
      intercept[Exception](parsed(s"""{ "contextWindow": $bad }"""))
    // every Tokens is a positive count, however it is made
    intercept[IllegalArgumentException](Tokens(0))
    intercept[IllegalArgumentException](Tokens(-5))
    assertEquals(Tokens(1).toInt, 1)
    assertEquals(Tokens.from(200000L).map(_.toInt), Some(200000))
    assertEquals(Tokens.from(0L), None)
    assertEquals(Tokens.from(Int.MaxValue.toLong + 1), None)
    // Tokens.parse is the same reader, for anything that wants to accept the notation
    assertEquals(Tokens.parse("64k").toInt, 64000)
    intercept[IllegalArgumentException](Tokens.parse("lots"))
    // and it survives a full config load
    val cfg =
      configFile("""{ "providers": { "p": { "api": "echo", "models": { "m": { "contextWindow": "32k" } } } } }""")
    assertEquals(load(cfg).settings.providers("p").models("m").contextWindow.map(_.toInt), Some(32000))

  test("predictInput is on by default and a later layer can turn it off"):
    assertEquals(upickle.default.read[Config](ujson.read("{}")).predictInput, true)
    val merged =
      Configuration.mergeJson(
        ujson.read("""{ "predictInput": true }""").obj,
        ujson.read("""{ "predictInput": false }""").obj
      )
    assertEquals(upickle.default.read[Config](merged).predictInput, false)

  // ── template ────────────────────────────────────────────────────

  test("the settings the starting config shows are the code defaults"):
    val start = ConfigLayer.bundled.config
    assertEquals(start.mode, Some(Mode.Full.label), "the mode an unset one stands for")
    val shown =
      start.copy(
        providers = Map.empty,
        files = Nil,
        memory = Nil,
        denyCommands = Nil,
        denyHosts = Nil,
        denyEnv = Nil,
        mode = None,
      )
    assertEquals(shown, Config())

  // ── editing a config in place (`/model` remembers the choice) ───

  test("withTopLevel replaces an existing key's value and leaves the rest of the text alone"):
    val text =
      "{\n  \"model\": \"chat\",\n  \"classifiedModel\": \"local\",\n\n  \"commands\": [\"git status\", \"git log\"]\n}\n"
    val out = ObjectText.withTopLevel(text, "model", ujson.Str("anthropic/sonnet"))
    assertEquals(out, text.replace("\"model\": \"chat\"", "\"model\": \"anthropic/sonnet\""))
    // a value that is not a string, e.g. unsetting the classified model
    val off = ObjectText.withTopLevel(text, "classifiedModel", ujson.Null)
    assertEquals(off, text.replace("\"classifiedModel\": \"local\"", "\"classifiedModel\": null"))
    assertEquals(ujson.read(off)("classifiedModel"), ujson.Null)

  test("withTopLevel adds a missing key first, or after the named key, matching the file's indentation"):
    val text = "{\n    \"files\": [ { \"path\": \".\" } ],\n    \"safeMode\": true\n}\n"
    val first = ObjectText.withTopLevel(text, "model", ujson.Str("gpt"))
    assertEquals(
      first,
      "{\n    \"model\": \"gpt\",\n    \"files\": [ { \"path\": \".\" } ],\n    \"safeMode\": true\n}\n"
    )
    val after = ObjectText.withTopLevel(first, "classifiedModel", ujson.Str("local"), after = List("model"))
    assertEquals(
      after,
      "{\n    \"model\": \"gpt\",\n    \"classifiedModel\": \"local\",\n    \"files\": [ { \"path\": \".\" } ],\n    \"safeMode\": true\n}\n"
    )
    // after a key that is the last member (no trailing comma to reuse)
    val last =
      ObjectText.withTopLevel("{\n  \"model\": \"a\"\n}", "classifiedModel", ujson.Str("b"), after = List("model"))
    assertEquals(last, "{\n  \"model\": \"a\",\n  \"classifiedModel\": \"b\"\n}")
    // one-line and empty objects
    assertEquals(
      ObjectText.withTopLevel("""{ "safeMode": true }""", "model", ujson.Str("x")),
      """{ "model": "x", "safeMode": true }"""
    )
    assertEquals(ObjectText.withTopLevel("{}", "model", ujson.Str("x")), "{\n  \"model\": \"x\"\n}")
    assertEquals(ObjectText.withTopLevel("{ }", "model", ujson.Str("x")), "{\n  \"model\": \"x\"\n}")

  test("withTopLevel preserves CRLF when it inserts a key"):
    val text = "{\r\n    \"files\": [],\r\n    \"safeMode\": true\r\n}\r\n"
    val after = ObjectText.withTopLevel(text, "model", ujson.Str("gpt"), after = List("files"))
    assertEquals(
      after,
      "{\r\n    \"files\": [],\r\n    \"model\": \"gpt\",\r\n    \"safeMode\": true\r\n}\r\n",
    )
    val empty = ObjectText.withTopLevel("{\r\n}\r\n", "model", ujson.Str("gpt"))
    assertEquals(empty, "{\r\n  \"model\": \"gpt\"\r\n}\r\n")

  test("withTopLevel preserves bare CR and a BOM when it inserts a key"):
    val text = "\uFEFF{\r    \"files\": [],\r    \"safeMode\": true\r}\r"
    val after = ObjectText.withTopLevel(text, "model", ujson.Str("gpt"), after = List("files"))
    assertEquals(
      after,
      "\uFEFF{\r    \"files\": [],\r    \"model\": \"gpt\",\r    \"safeMode\": true\r}\r",
    )
    assertEquals(
      ObjectText.withTopLevel("\uFEFF{\r}\r", "model", ujson.Str("gpt")),
      "\uFEFF{\r  \"model\": \"gpt\"\r}\r"
    )

  test("withTopLevel only touches the top level: nested keys, strings and brackets do not confuse it"):
    val text =
      """{
        |  "providers": { "p": { "api": "openai", "models": { "model": { "name": "m }, \" { [" } } } },
        |  "hosts": ["a.example", "b}example"],
        |  "instructions": "no \"model\" here, {and} [there]",
        |  "model": "old"
        |}""".stripMargin
    val out = ObjectText.withTopLevel(text, "model", ujson.Str("new"))
    assertEquals(out, text.replace("\"model\": \"old\"", "\"model\": \"new\""))
    assertEquals(ujson.read(out)("providers")("p")("models")("model")("name").str, "m }, \" { [")
    // the whole template survives a round trip with only the value changed
    val template = Config.projectTemplate
    val edited = ObjectText.withTopLevel(template, "safeMode", ujson.False)
    assertEquals(edited, template.replace("\"safeMode\": true", "\"safeMode\": false"))
    assertEquals(upickle.default.read[Config](ujson.read(edited)).safeMode, false)

  test("withTopLevel rejects text that is not a JSON object"):
    intercept[IllegalArgumentException](ObjectText.withTopLevel("[1, 2]", "model", ujson.Str("x")))
    intercept[IllegalArgumentException](ObjectText.withTopLevel("{ oops", "model", ujson.Str("x")))

  test("withTopLevel edits the LAST of duplicated keys (the one the JSON reader honors)"):
    val text = "{\n  \"model\": \"a\",\n  \"model\": \"b\"\n}\n"
    val out = ObjectText.withTopLevel(text, "model", ujson.Str("c"))
    assertEquals(out, "{\n  \"model\": \"a\",\n  \"model\": \"c\"\n}\n")
    assertEquals(ujson.read(out)("model").str, "c") // the effective value actually changed

  test("withAppended adds entries after the last one, keeps hand-formatted layout, and aligns multi-line objects"):
    val text = "{\n  \"hosts\": [\n    \"a.org\",\n\n    \"b.org\"\n  ]\n}\n"
    assertEquals(
      ObjectText.withAppended(text, "hosts", List(ujson.Str("c.org"))),
      "{\n  \"hosts\": [\n    \"a.org\",\n\n    \"b.org\", \"c.org\"\n  ]\n}\n",
    )
    val filesText = "{\r\n  \"files\": [\r\n    { \"path\": \".\", \"access\": \"write\" }\r\n  ]\r\n}\r\n"
    assertEquals(
      ObjectText.withAppended(filesText, "files", List(ujson.Obj("path" -> "./src", "access" -> "write"))),
      "{\r\n  \"files\": [\r\n    { \"path\": \".\", \"access\": \"write\" },\r\n    { \"path\": \"./src\", \"access\": \"write\" }\r\n  ]\r\n}\r\n",
    )
    assertEquals(
      ObjectText.withAppended("""{ "files": [{ "path": "." }] }""", "files", List(ujson.Obj("path" -> "./src"))),
      """{ "files": [{ "path": "." }, { "path": "./src" }] }""",
    )
    assertEquals(
      ObjectText.withAppended("""{ "hosts": [   ] }""", "hosts", List(ujson.Str("x"))),
      """{ "hosts": ["x"] }""",
    )
    assertEquals(
      ObjectText.withAppended("""{ "a": 1 }""", "files", List(ujson.Obj("path" -> "./src"))),
      """{ "files": [{ "path": "./src" }], "a": 1 }""",
    )
    intercept[IllegalArgumentException](ObjectText.withAppended("""{ "hosts": "x" }""", "hosts", List(ujson.Str("y"))))
    intercept[IllegalArgumentException](ObjectText.withAppended("[1, 2]", "hosts", List(ujson.Str("y"))))

  // ── project detection, key files, init ──────────────────────────

  test("a .atc holding only keys.properties still marks a project root"):
    val dir = tempDir().toRealPath().nn
    val sub = Files.createDirectories(dir.resolve("sub")).nn
    Files.createDirectories(dir.resolve(".atc"))
    Files.writeString(dir.resolve(".atc").resolve(Config.KeysFile), "K=v\n")
    assertEquals(Config.projectRoot(sub), Some(dir))

  test("KeyBindings fall through to the environment after the files"):
    val keys = KeyBindings.load(Nil)
    assertEquals(keys.get("PATH"), Option(System.getenv("PATH")).filter(_.nonEmpty))

  test("ensureGlobal creates the keys file readable by the owner only"):
    val dir = tempDir()
    val created = Config.ensureGlobal(dir.resolve("config.json").nn)
    assertEquals(created.size, 2)
    val keys = dir.resolve(Config.KeysFile).nn
    val posix = Files.getFileAttributeView(keys, classOf[java.nio.file.attribute.PosixFileAttributeView])
    if posix != null then
      import java.nio.file.attribute.PosixFilePermission as P
      val perms = Files.getPosixFilePermissions(keys).nn
      assert(!perms.contains(P.GROUP_READ) && !perms.contains(P.OTHERS_READ), perms.toString)
    else assert(Files.isRegularFile(keys), keys.toString)

  test("initProject adds keys.properties to a pre-existing .atc/.gitignore"):
    /** The `.atc/.gitignore` that `initProject` leaves in a project whose one held `before`. */
    def afterInit(before: String): String =
      val dir = tempDir()
      writeCfg(Files.createDirectories(dir.resolve(".atc")).nn, ".gitignore", before)
      val created = Config.initProject(dir, dir.resolve("no-such-global.json").nn)
      assert(created.contains(Config.projectPath(dir)), created.toString)
      Files.readString(dir.resolve(".atc/.gitignore")).nn
    val added = afterInit("target\n")
    assert(added.startsWith("target\n") && added.linesIterator.exists(_.trim == Config.KeysFile), added)
    assertEquals(afterInit("keys.properties\n"), "keys.properties\n") // already covered: untouched
    assertEquals(
      afterInit("keys.properties\n!keys.properties\n"),
      "keys.properties\n!keys.properties\nkeys.properties\n"
    )
    assertEquals( // a negation that may re-include the key file
      afterInit("keys.properties\n!*.properties\n"),
      "keys.properties\n!*.properties\nkeys.properties\n"
    )
    assertEquals(afterInit("!build\nkeys.properties\n# done\n"), "!build\nkeys.properties\n# done\n")
    assertEquals(afterInit("target\r\n"), "target\r\nkeys.properties\r\n")
    assertEquals(afterInit(""), "keys.properties\n")
    assertEquals(afterInit("\uFEFFtarget\r"), "\uFEFFtarget\rkeys.properties\r")

  test("an invalid reasoning effort or summary is a config error, not a per-turn crash"):
    def withModel(model: String) = s"""{ "providers": { "p": { "api": "echo", "models": { "m": $model } } } }"""
    assert(loadError(withModel("""{ "reasoning": "not valid" }""")).contains("reasoning"))
    assert(loadError(withModel("""{ "reasoning": "default" }""")).contains("reasoning"))
    assert(loadError(withModel("""{ "reasoning": "--flag" }""")).contains("reasoning"))
    assert(loadError(withModel("""{ "reasoningSummary": "loud" }""")).contains("reasoningSummary"))
    // known and unconventional valid effort names pass
    for eff <- List("high", "ultra", "persistent", "deep") do
      val valid = load(configFile(withModel(s"""{ "reasoning": "$eff", "reasoningSummary": "auto" }""")))
      assertEquals(valid.settings.providers("p").models("m").reasoning, Some(eff))

  test("provider APIs, web-search versions, and case-insensitive model references validate at load time"):
    def rejected(providers: String): String = loadError(s"""{ "providers": $providers }""")
    assert(rejected("""{ "p": { "api": "opneai", "models": {} } }""").contains("api"))
    assert(rejected(
      """{ "p": { "api": "anthropic", "models": { "m": { "webSearchVersion": "2026509" } } } }"""
    ).contains("webSearchVersion"))
    assert(rejected(
      """{ "p": { "api": "anthropic", "models": { "m": { "reasoning": " high " } } } }"""
    ).contains("whitespace"))
    assert(rejected(
      """{ "p": { "api": "anthropic", "models": { "m": { "webSearchVersion": " 20250305 " } } } }"""
    ).contains("whitespace"))
    assert(rejected(
      """{ "p": { "api": "echo", "models": { "m": { "displayName": "   " } } } }"""
    ).contains("displayName"))
    assert(rejected(
      """{ "p": { "api": "echo", "models": { "m": { "displayName": " Friendly " } } } }"""
    ).contains("whitespace"))
    assert(rejected(
      """{ "p": { "api": "echo", "models": { "m": { "displayName": "First\nSecond" } } } }"""
    ).contains("single line"))
    val duplicate = rejected(
      """{ "P": { "api": "echo", "models": { "M": {} } },
        |    "p": { "api": "echo", "models": { "m": {} } } }""".stripMargin
    )
    assert(duplicate.contains("unique ignoring case"), duplicate)
    assert(rejected("""{ " p": { "api": "echo", "models": { "m": {} } } }""").contains("provider name"))
    assert(rejected("""{ "p": { "api": "echo", "models": { "m ": {} } } }""").contains("model alias"))
    // A control character in a reference would reach the terminal wherever the model is named.
    val alias = rejected("""{ "p": { "api": "echo", "models": { "m\u001b[2J": {} } } }""")
    assert(alias.contains("""model alias 'm\u001b[2J' must not contain control characters"""), alias)
    val provider = rejected("""{ "p\u0007q": { "api": "echo", "models": { "m": {} } } }""")
    assert(provider.contains("""provider name 'p\u0007q' must not contain control characters"""), provider)

  test("setTopLevel rewrites the project config, and a null classifiedModel there unsets a global one"):
    val dir = tempDir()
    val projectDir = Files.createDirectories(dir.resolve(".atc")).nn
    val project = writeCfg(projectDir, "config.json", "{\n  \"model\": \"a\",\n  \"commands\": [\"ls\"]\n}\n")
    val global = writeCfg(
      dir,
      "global.json",
      """{ "model": "b", "classifiedModel": "b",
        |  "providers": { "p": { "api": "echo", "models": { "a": {}, "b": {} } } } }""".stripMargin
    )
    val posix = Files.getFileAttributeView(project, classOf[java.nio.file.attribute.PosixFileAttributeView])
    val permissions = Option(posix).map(_ => Files.getPosixFilePermissions(project).nn)
    Config.setTopLevel(project, "model", ujson.Str("b"))
    Config.setTopLevel(project, "classifiedModel", ujson.Null, after = List("model"))
    assertEquals(
      Files.readString(project),
      "{\n  \"model\": \"b\",\n  \"classifiedModel\": null,\n  \"commands\": [\"ls\"]\n}\n"
    )
    permissions.foreach(p => assertEquals(Files.getPosixFilePermissions(project).nn, p))
    val loaded = Config.load(dir, None, global, trustProject = true)
    assertEquals(loaded.settings.model, Some("b"))
    assertEquals(loaded.settings.classifiedModel, None)
    assertEquals(loaded.settings.commands, List("ls"))

  test("setTopLevel preserves an intentional shared-config symlink"):
    val dir = tempDir()
    val victim = writeCfg(dir, "victim.json", "{ \"model\": \"a\" }")
    val link = dir.resolve("link.json").nn
    assume(TestEnv.trySymbolicLink(link, victim), "symbolic links are unavailable for this account")
    Config.setTopLevel(link, "model", ujson.Str("b"))
    assert(Files.isSymbolicLink(link), "an intentional shared-config symlink must survive")
    assertEquals(ujson.read(Files.readString(victim))("model").str, "b")

  test("autoCompactThreshold defaults to 80 percent and validates fractions including off"):
    assertEquals(upickle.default.read[Config]("{}").autoCompactThreshold, 0.8)
    List(0.0, 0.7, 1.0).foreach: value =>
      val parsed = upickle.default.read[Config](s"""{"autoCompactThreshold": $value}""")
      assertEquals(ConfigValidation.validate(parsed).autoCompactThreshold, value)
    List(-0.1, 1.01, Double.NaN, Double.PositiveInfinity).foreach: value =>
      val error = intercept[IllegalArgumentException](ConfigValidation.validate(Config(autoCompactThreshold = value)))
      assert(error.getMessage.nn.contains("autoCompactThreshold"))

  test("autoCompactThreshold follows normal global, project and explicit precedence"):
    def layer(origin: Origin, json: String): ConfigLayer =
      val obj = ujson.read(json).obj
      ConfigLayer(origin, None, obj, upickle.default.read[Config](obj), None)
    val global = layer(Origin.Global, """{"autoCompactThreshold": 0.9}""")
    val project = layer(Origin.Project, """{"autoCompactThreshold": 0.6}""")
    val explicit = layer(Origin.Explicit, """{"autoCompactThreshold": 0}""")
    assertEquals(Configuration.combine(List(global, project)).settings.autoCompactThreshold, 0.6)
    assertEquals(Configuration.combine(List(global, project, explicit)).settings.autoCompactThreshold, 0.0)

  test("effort accepts known, unconventional, or default values and rejects invalid names"):
    List("high", "none", "ultra", "persistent", "turbo", "default").foreach: value =>
      assertEquals(ConfigValidation.validate(Config(effort = Some(value))).effort, Some(value))
    for bad <- List("", " high ", "two words", "--flag") do
      val error = intercept[IllegalArgumentException](ConfigValidation.validate(Config(effort = Some(bad))))
      assert(error.getMessage.nn.contains("effort"), error.getMessage)

  test("editFile leaves a file alone when the edit changes nothing"):
    val file = configFile("""{ "model": "a" }""")
    Files.setLastModifiedTime(file, java.nio.file.attribute.FileTime.fromMillis(0))
    Config.editFile(file)(ObjectText.withMember(_, List("effort"), None))
    assertEquals(Files.getLastModifiedTime(file).toMillis, 0L)
    Config.editFile(file)(ObjectText.withTopLevel(_, "effort", ujson.Str("high"), after = List("model")))
    assertEquals(Files.readString(file), """{ "model": "a", "effort": "high" }""")
    Config.editFile(file)(ObjectText.withMember(_, List("effort"), None))
    assertEquals(Files.readString(file), """{ "model": "a" }""")

  test("a config or key write with a lone surrogate fails and leaves the file unchanged"):
    val dir = TestEnv.tempDir("atc-strict-utf8")
    val config = writeCfg(dir, "config.json", """{ "model": "a" }""")
    val keys = dir.resolve("keys.properties").nn
    intercept[CharacterCodingException](Config.editFile(config)(_ + "\uD800"))
    assertEquals(Files.readString(config), """{ "model": "a" }""")
    intercept[CharacterCodingException](KeyBindings.bind(keys, "A_KEY", "\uD800"))
    assert(!Files.exists(keys))
    KeyBindings.bind(keys, "A_KEY", "one")
    val bound = Files.readString(keys)
    intercept[CharacterCodingException](KeyBindings.bind(keys, "A_KEY", "two\uD800"))
    assertEquals(Files.readString(keys), bound)
    val entries = Files.list(dir).nn
    try assertEquals(entries.count(), 2L)
    finally entries.close()

  test("startup defaults to ask, accepts resume and fresh, and rejects unknown behaviors"):
    assertEquals(load(configFile("{}")).settings.startup, "ask")
    for value <- Config.StartupChoices do
      assertEquals(load(configFile(s"""{"startup":"$value"}""")).settings.startup, value)
    assert(loadError("""{"startup":"continue"}""").contains("startup"))
    assert(loadError("""{"startup":null}""").contains("startup"))

  test("notifications accepts the known methods only"):
    assertEquals(upickle.default.read[Config]("{}").notifications, "auto")
    List("auto", "system", "terminal", "bell", "off", "Bell").foreach: value =>
      assertEquals(ConfigValidation.validate(Config(notifications = value)).notifications, value)
    val error = intercept[IllegalArgumentException](ConfigValidation.validate(Config(notifications = "popup")))
    assert(error.getMessage.nn.contains("notifications"), error.getMessage)

  test("terminalTitle is on unless a config turns it off"):
    assertEquals(upickle.default.read[Config]("{}").terminalTitle, true)
    assertEquals(upickle.default.read[Config]("""{ "terminalTitle": false }""").terminalTitle, false)

  test("compactKeepRatio validates fractions and follows layer precedence"):
    assertEquals(upickle.default.read[Config]("{}").compactKeepRatio, 0.2)
    List(0.0, 0.3, 1.0).foreach: ratio =>
      val parsed = upickle.default.read[Config](s"""{"compactKeepRatio": $ratio}""")
      assertEquals(ConfigValidation.validate(parsed).compactKeepRatio, ratio)
    List(-0.1, 1.01, Double.NaN, Double.PositiveInfinity).foreach: ratio =>
      intercept[IllegalArgumentException](ConfigValidation.validate(Config(compactKeepRatio = ratio)))
    def layer(origin: Origin, ratio: Double): ConfigLayer =
      val json = ujson.Obj("compactKeepRatio" -> ratio)
      ConfigLayer(origin, None, json, upickle.default.read[Config](json), None)
    val global = layer(Origin.Global, 0.3)
    val project = layer(Origin.Project, 0.4)
    val explicit = layer(Origin.Explicit, 0.1)
    assertEquals(Configuration.combine(List(global, project)).settings.compactKeepRatio, 0.4)
    assertEquals(Configuration.combine(List(global, project, explicit)).settings.compactKeepRatio, 0.1)

  test("an empty literal key is not a binding"):
    assertEquals(KeyBindings.empty.resolve(""), None)
    assertEquals(KeyBindings.empty.resolve("sk-1"), Some("sk-1"))
    val p = ProviderConfig(api = Some("anthropic"), key = Some(""), keyEnv = Some("K"))
    assertEquals(
      KeyBindings(List((java.nio.file.Path.of("k"), Map("K" -> "from-env")))).apiKey(p),
      Some("from-env")
    )

  test("provider key variables: named references, keyEnv, headers and the SDK defaults"):
    val anthropic = Set("ANTHROPIC_API_KEY", "ANTHROPIC_AUTH_TOKEN")
    val openai =
      Set("OPENAI_API_KEY", "AZURE_OPENAI_KEY", "OPENAI_ADMIN_KEY", "OPENAI_WEBHOOK_SECRET", "OPENAI_CUSTOM_HEADERS")
    val named = ProviderConfig(
      api = Some("anthropic"),
      url = Some("https://gateway.example"),
      key = Some("${MY_KEY}"),
      headers = Map("x-token" -> "${GATEWAY_TOKEN}", "x-plain" -> "literal"),
    )
    assertEquals(KeyBindings.variables(named), Set("MY_KEY", "GATEWAY_TOKEN"))
    // At the default endpoint a key whose variable is unset leaves the SDK to read its own.
    assertEquals(KeyBindings.variables(named.copy(url = None)), Set("MY_KEY", "GATEWAY_TOKEN") ++ anthropic)
    assertEquals(KeyBindings.variables(ProviderConfig(api = Some("openai"), keyEnv = Some("K"))), openai + "K")
    assertEquals(KeyBindings.variables(ProviderConfig(api = Some("anthropic"))), anthropic)
    assertEquals(KeyBindings.variables(ProviderConfig(api = Some("openai-responses"))), openai)
    assertEquals(KeyBindings.variables(ProviderConfig(api = Some("openai"), url = Some("http://localhost"))), Set())
    assertEquals(KeyBindings.variables(ProviderConfig(api = Some("chatgpt"))), Set())
    // Every spelling of an api that `ChatModel.create` accepts.
    for api <- List("Claude", "ANTHROPIC") do assertEquals(KeyBindings.variables(ProviderConfig(Some(api))), anthropic)
    for api <- List("responses", "openai-chat", "chat", "OpenAI") do
      assertEquals(KeyBindings.variables(ProviderConfig(Some(api))), openai)
    val config = ujson.read("""{ "providers": { "c": { "api": "Claude", "models": { "m": {} } } } }""").obj
    val global = ConfigLayer(Origin.Global, None, config, upickle.default.read[Config](config))
    assertEquals(Configuration.combine(List(global)).keyVariables, anthropic)

  test("provider headers resolve ${VAR} values, drop unset ones and keep the session placeholder"):
    val p = ProviderConfig(
      api = Some("openai"),
      headers = Map(
        "x-literal" -> "plain",
        "x-secret" -> "${HDR}",
        "x-unset" -> "${NO_SUCH_HEADER_VAR_XYZ}",
        "x-session" -> ProviderConfig.SessionRef,
      ),
    )
    val bindings = KeyBindings(List((java.nio.file.Path.of("k"), Map("HDR" -> "from-file"))))
    assertEquals(
      bindings.headers(p),
      Map("x-literal" -> "plain", "x-secret" -> "from-file", "x-session" -> "${ATC_SESSION}"),
    )
    assertEquals(KeyBindings.empty.headers(ProviderConfig(api = Some("openai"))), Map.empty)

  test("provider header names must follow RFC 9110 token syntax and values must be single-line"):
    val valid = Config(providers = Map("p" -> ProviderConfig(Some("openai"), headers = Map("X-Custom_1.0" -> "ok"))))
    ConfigValidation.validate(valid)
    for badName <- List("", "Bad Name", "Bad:Header", "X-Test\r\n", "X-Test\u0000", "X(bad)") do
      val bad = Config(providers = Map("p" -> ProviderConfig(Some("openai"), headers = Map(badName -> "v"))))
      intercept[IllegalArgumentException](ConfigValidation.validate(bad))
    for badValue <- List("a\nb", "a\rb", "a\u0000b") do
      val bad = Config(providers = Map("p" -> ProviderConfig(Some("openai"), headers = Map("X-Ok" -> badValue))))
      intercept[IllegalArgumentException](ConfigValidation.validate(bad))

  // ── efforts and listed models ───────────────────────────────────

  private def withModel(model: String): Config =
    upickle.default.read[Config](
      s"""{ "providers": { "p": { "api": "anthropic", "models": { "m": $model } } } }"""
    )

  test("efforts accept known or unconventional names, reject invalid ones, and include the starting one"):
    ConfigValidation.validate(
      withModel("""{ "reasoning": "persistent", "efforts": ["low", "high", "ultra", "persistent", "deep"] }""")
    )
    val invalid =
      intercept[IllegalArgumentException](
        ConfigValidation.validate(withModel("""{ "efforts": ["low", "not valid"] }"""))
      )
    assert(invalid.getMessage.contains("providers.p.models.m.efforts"), invalid.getMessage)
    val reserved =
      intercept[IllegalArgumentException](
        ConfigValidation.validate(withModel("""{ "efforts": ["low", "default"] }"""))
      )
    assert(reserved.getMessage.contains("providers.p.models.m.efforts"), reserved.getMessage)
    val outside =
      intercept[IllegalArgumentException](
        ConfigValidation.validate(withModel("""{ "reasoning": "max", "efforts": ["low"] }"""))
      )
    assert(outside.getMessage.contains("not one of its efforts"), outside.getMessage)

  private def listing = upickle.default.read[Config](
    """{ "providers": {
      "fixed": { "api": "openai", "models": { "a": { "name": "model-a" } } },
      "open":  { "api": "openai", "url": "http://localhost:1" },
      "keyed": { "api": "openai", "key": "${ATC_TEST_UNSET_KEY}" },
      "echo":  { "api": "echo" }
    } }"""
  )

  private def listingCatalog(list: ModelSpec => List[ModelSpec]): (ModelCatalog, () => List[String]) =
    val asked = java.util.concurrent.ConcurrentLinkedQueue[String]()
    val catalog = ModelCatalog.from(
      listing,
      discover = Some: p =>
        asked.add(p.provider)
        list(p)
    )
    (catalog, () => scala.jdk.CollectionConverters.IterableHasAsScala(asked).asScala.toList)

  private def listed(p: ModelSpec, ids: String*) = ids.toList.map(id => p.copy(alias = id, modelId = id))

  test("a provider without models is listed once, when needed, and its models are named by reference"):
    val (catalog, asked) = listingCatalog(p => listed(p, "vendor/big", "small"))
    assertEquals(catalog.find("a").modelId, "model-a")
    assertEquals(asked(), Nil, "a configured model needs no listing")
    assertEquals(
      catalog.discoverable.map(_.provider),
      List("open"),
      "echo and a provider with an unset key are not asked"
    )
    assertEquals(catalog.models.map(catalog.label), List("a", "open/vendor/big", "open/small"))
    assertEquals(catalog.find("open/vendor/big").modelId, "vendor/big")
    assertEquals(catalog.find("SMALL").ref, "open/small")
    assertEquals(catalog.find("open/small").baseUrl, Some("http://localhost:1"))
    val missing = intercept[IllegalArgumentException](catalog.find("open/typo"))
    assert(missing.getMessage.contains("open list their own"), missing.getMessage)
    assertEquals(asked(), List("open"))

  test("a lookup never waits for a list, and a provider named in a reference keeps it to that provider"):
    val withOff =
      listing.copy(providers = listing.providers + ("off" -> ProviderConfig(Some("openai"), enabled = false)))
    val asked = java.util.concurrent.ConcurrentLinkedQueue[String]()
    val catalog = ModelCatalog.from(
      withOff,
      discover = Some: p =>
        asked.add(p.provider)
        listed(p, "small", "fixed/b", "off/c", "keyed/d")
    )
    // a bare id that no list has named yet is unknown, without fetching a list for it
    intercept[IllegalArgumentException](catalog.find("small"))
    assert(asked.isEmpty, asked.toString)
    assertEquals(catalog.labels, List("a"), "completion offers what is known without fetching a list")
    assert(asked.isEmpty, asked.toString)
    catalog.models // the lists arrive
    assertEquals(catalog.find("small").ref, "open/small")
    assertEquals(catalog.find("open/fixed/b").ref, "open/fixed/b")
    // these name models of the providers `fixed`, `off` and `keyed`, which have none of that name
    for reference <- List("fixed/b", "off/c", "keyed/d") do
      val e = intercept[IllegalArgumentException](catalog.find(reference))
      assert(e.getMessage.contains("Unknown model"), e.getMessage)

  test("a failed listing is ignored and a provider/model-id reference is taken as given"):
    val (catalog, _) = listingCatalog(_ => throw RuntimeException("connection refused"))
    assertEquals(catalog.find("open/anything").modelId, "anything")
    assertEquals(catalog.models.map(catalog.label), List("a"))
    intercept[IllegalArgumentException](catalog.find("anything"))

  test("validation leaves model names to the start, which warns about one that names no model"):
    ConfigValidation.validate(listing.copy(model = Some("open/gpt-x"), classifiedModel = Some("gpt-y")))
    val noListing = listing.copy(providers = listing.providers - "open")
    ConfigValidation.validate(noListing.copy(model = Some("gpt-y"), classifiedModel = Some("typo")))

  test("the top-level webSearch applies to every model that does not set its own"):
    val c = upickle.default.read[Config](
      """{ "webSearch": true, "providers": {
        "p": { "api": "openai", "models": { "on": {}, "off": { "webSearch": false } } },
        "q": { "api": "openai", "url": "http://localhost:1" } } }"""
    )
    val catalog = ModelCatalog.from(c, discover = Some(p => List(p.copy(alias = "listed", modelId = "listed"))))
    assertEquals(catalog.find("on").settings.webSearch, Some(true))
    assertEquals(catalog.find("off").settings.webSearch, Some(false))
    assertEquals(catalog.find("q/listed").settings.webSearch, Some(true))
    assertEquals(ModelCatalog.from(c.copy(webSearch = None)).find("on").settings.webSearch, None)

  test("a stored list names models without fetching, and a refresh replaces it in the background"):
    val store = ModelListStore(TestEnv.tempDir("atc-lists").resolve("model-lists.json").nn)
    val open = ModelCatalog.from(listing).discoverable.head
    store.save(
      open,
      List(open.copy(alias = "old", modelId = "old", settings = ModelConfig(efforts = Some(List("high")))))
    )
    val release = java.util.concurrent.CountDownLatch(1)
    val catalog = ModelCatalog.from(
      listing.copy(webSearch = Some(true)),
      discover = Some { p =>
        release.await()
        listed(p, "new")
      },
      store = Some(store),
    )
    val old = catalog.find("open/old")
    assertEquals(old.settings.efforts, Some(List("high")), "found without waiting for a fetch")
    assertEquals(old.settings.webSearch, Some(true), "the current defaults apply to a stored list")
    assertEquals(catalog.find("open/unlisted").modelId, "unlisted", "an unknown id is taken as given before a fetch")
    catalog.refresh() // returns at once, the fetch is still blocked
    assertEquals(catalog.find("old").ref, "open/old")
    release.countDown()
    assertEquals(catalog.models.map(catalog.label), List("a", "open/new"))
    intercept[IllegalArgumentException](catalog.find("open/old"))
    assertEquals(store.load(open).map(_.map(_.modelId)), Some(List("new")), "the fetched list is stored")
    assertEquals(store.load(open.copy(baseUrl = Some("http://elsewhere"))), None, "only for the same endpoint")

  test("manual refresh bypasses completed requests and keeps explicit models and overrides"):
    val store = ModelListStore.in(tempDir())
    val config = listing.copy(providers =
      listing.providers ++ Map(
        "disabled" -> ProviderConfig(api = Some("openai"), enabled = false),
        "fixed" -> ProviderConfig(
          api = Some("openai"),
          models = Map(
            "a" -> ModelConfig(name = Some("model-a"), displayName = Some("My alias"), webSearch = Some(false)),
            "b" -> ModelConfig(enabled = false),
          )
        ),
      )
    )
    val calls = java.util.concurrent.atomic.AtomicInteger()
    def discover(p: ModelSpec): List[ModelSpec] = p.provider match
      case "open" => listed(p, s"version-${calls.incrementAndGet()}")
      case "fixed" =>
        val details = ModelConfig(
          displayName = Some("Remote"),
          contextWindow = Some(Tokens(32000)),
          webSearch = Some(true),
          temperature = Some(0.8)
        )
        List(p.listed("model-a", details), p.listed("b", details), p.listed("hidden", details))
      case _ => fail("unexpected request")
    val catalog = ModelCatalog.from(config, discover = Some(discover), store = Some(store))
    assertEquals(catalog.models.map(_.ref), List("fixed/a", "open/version-1"))
    assertEquals(catalog.refreshable.map(_.provider), List("fixed", "open"))
    assertEquals(catalog.providerUnavailable("keyed"), Some("missing key"))
    assertEquals(catalog.providerUnavailable("disabled"), None)
    assertEquals(catalog.providerUnavailable("echo"), None)
    val report = catalog.refetch("").fold(fail(_), identity).get(5, java.util.concurrent.TimeUnit.SECONDS).nn
    assertEquals(report.counts, List("fixed" -> Some(3), "open" -> Some(1)))
    assertEquals(catalog.models.map(_.ref), List("fixed/a", "open/version-2"))
    assertEquals(catalog.find("a").settings.contextWindow, Some(Tokens(32000)))
    assertEquals(catalog.find("a").displayName, Some("My alias"))
    assertEquals(catalog.unavailable(catalog.find("a")), None)
    assertEquals(catalog.find("a").settings.webSearch, Some(false))
    assertEquals(catalog.find("a").settings.temperature, None)
    val restored = ModelCatalog.from(config, store = Some(store))
    assertEquals(restored.find("a").settings, catalog.find("a").settings)
    assertEquals(restored.labels, List("a", "open/version-2"))
    assert(catalog.refetch("disabled").isLeft && catalog.refetch("keyed").isLeft && catalog.refetch("echo").isLeft)
    catalog.refetch("OPEN").fold(fail(_), identity).get(5, java.util.concurrent.TimeUnit.SECONDS)
    assertEquals(catalog.labels, List("a", "open/version-3"))

  test("concurrent refreshes share pending discovery and a partial failure preserves the last good list"):
    val release = java.util.concurrent.CountDownLatch(1)
    val started = java.util.concurrent.CountDownLatch(1)
    val calls = java.util.concurrent.atomic.AtomicInteger()
    def discover(p: ModelSpec): List[ModelSpec] =
      if p.provider == "open" && calls.incrementAndGet() == 2 then
        started.countDown()
        release.await()
        throw RuntimeException("private response")
      listed(p, "known")
    val shared = ModelCatalog.Listings()
    val catalog = ModelCatalog.from(listing, discover = Some(discover), listings = shared)
    val granting =
      ModelCatalog.from(listing.copy(webSearch = Some(false)), discover = Some(discover), listings = shared)
    assertEquals(catalog.models.map(_.ref), List("fixed/a", "open/known"))
    val pending = catalog.refetch("").fold(fail(_), identity)
    try
      assert(started.await(5, java.util.concurrent.TimeUnit.SECONDS))
      assertEquals(catalog.find("known").ref, "open/known")
      assertEquals(catalog.unavailable(catalog.find("known")), None)
      assertEquals(granting.find("known").settings.webSearch, Some(false))
      assert(!granting.refetch("open").fold(fail(_), identity).isDone)
    finally release.countDown()
    val report = pending.get(5, java.util.concurrent.TimeUnit.SECONDS).nn
    assertEquals(report.failed, List("open"))
    assert(!report.message.contains("private response"))
    assertEquals(calls.get(), 2)
    assertEquals(catalog.labels, List("a", "open/known"))
    assertEquals(catalog.providerUnavailable("open"), Some("model list failed"))
    assertEquals(granting.unavailable(granting.find("known")), Some("model list failed"))
    assertEquals(catalog.providerUnavailable("fixed"), None)
    assertEquals(catalog.unavailable(catalog.find("a")), Some("not listed by provider"))
    catalog.refetch("open").fold(fail(_), identity).get(5, java.util.concurrent.TimeUnit.SECONDS)
    assertEquals(catalog.providerUnavailable("open"), None)
    assertEquals(granting.unavailable(granting.find("known")), None)

  test("only a live listing marks a configured ID absent and a later match clears the warning"):
    val store = ModelListStore.in(tempDir())
    val provider = ModelCatalog.from(listing).refreshable.find(_.provider == "fixed").get
    store.save(provider, listed(provider, "other"))
    val current = java.util.concurrent.atomic.AtomicReference("other")
    val catalog = ModelCatalog.from(listing, discover = Some(p => listed(p, current.get())), store = Some(store))
    def warning = catalog.unavailable(catalog.find("a"))
    def refresh() = catalog.refetch("fixed").fold(fail(_), identity).get(5, java.util.concurrent.TimeUnit.SECONDS)
    assertEquals(warning, None)
    refresh()
    assertEquals(warning, Some("not listed by provider"))
    current.set("MODEL-A")
    refresh()
    assertEquals(warning, None)

  test("provider names reject slashes and case-insensitive duplicates fail even when disabled"):
    val slash = loadError("""{ "providers": { "a/b": { "api": "echo", "models": { "m": {} } } } }""")
    assert(slash.contains("must not contain '/'"), slash)
    val dupProvider = loadError(
      """{ "providers": {
        |  "P": { "api": "echo", "enabled": false, "models": {} },
        |  "p": { "api": "echo", "models": {} }
        |} }""".stripMargin
    )
    assert(dupProvider.contains("unique ignoring case"), dupProvider)
    val dupModel = loadError(
      """{ "providers": {
        |  "p": { "api": "echo", "models": { "M": { "enabled": false }, "m": {} } }
        |} }""".stripMargin
    )
    assert(dupModel.contains("unique ignoring case"), dupModel)

  // ── Schema parity with vscode/schemas/atc-config.schema.json ────────────

  private def locateConfigSchema(): Option[Path] =
    atc.platform.PlatformPath
      .ancestors(Path.of("").toAbsolutePath.nn.normalize.nn)
      .map(_.resolve("vscode").nn.resolve("schemas").nn.resolve("atc-config.schema.json").nn)
      .find(Files.isRegularFile(_))

  test("Config case classes, Access, Mode, APIs, and efforts stay in parity with atc-config.schema.json"):
    val schemaPath = locateConfigSchema().getOrElse(fail("Could not locate vscode/schemas/atc-config.schema.json"))
    val schema = ujson.read(Files.readString(schemaPath).nn).obj
    val defs = schema("definitions").obj

    def schemaKeys(obj: ujson.Obj): Set[String] =
      obj("properties").obj.keySet.toSet - "$schema"
    def enumStrings(obj: ujson.Obj): Set[String] =
      obj("enum").arr.collect { case ujson.Str(s) => s }.toSet

    assertEquals(schemaKeys(schema), Config().productElementNames.toSet, "top-level Config keys")
    assertEquals(schema("properties")("startup")("default").str, Config().startup)
    assertEquals(schema("properties")("startup")("enum").arr.map(_.str).toList, Config.StartupChoices)
    assertEquals(schemaKeys(defs("provider").obj), ProviderConfig().productElementNames.toSet, "ProviderConfig keys")
    assertEquals(
      schemaKeys(defs("provider").obj("properties").obj("reasoningStyle").obj),
      ReasoningStyle().productElementNames.toSet,
      "ReasoningStyle keys",
    )
    assertEquals(schemaKeys(defs("model").obj), ModelConfig().productElementNames.toSet, "ModelConfig keys")
    assertEquals(schemaKeys(defs("fileRule").obj), FileRuleConfig(".").productElementNames.toSet, "FileRuleConfig keys")
    assertEquals(
      schemaKeys(defs("memoryRule").obj),
      MemoryRuleConfig("project").productElementNames.toSet,
      "MemoryRuleConfig keys",
    )

    val expectedAccess = Set("none", "read", "write", "ro", "rw")
    for defName <- List("fileRule", "memoryRule") do
      val values = enumStrings(defs(defName).obj("properties").obj("access").obj)
      assertEquals(values, expectedAccess, s"$defName.access enum")
      values.foreach(Access.parse)

    val modeValues = enumStrings(schema("properties").obj("mode").obj)
    assert(Set("readonly", "local", "full").subsetOf(modeValues), s"mode enum missing core values: $modeValues")
    modeValues.foreach(Mode.parse)

    assertEquals(
      enumStrings(defs("provider").obj("properties").obj("api").obj),
      ProviderConfig.Apis.keySet,
      "provider.api enum",
    )
    def effortSchemaEnum(obj: ujson.Obj): Set[String] =
      val branches = obj("anyOf").arr.map(_.obj)
      assert(branches.exists(_.get("pattern").isDefined), s"expected custom effort pattern branch in $obj")
      enumStrings(branches.find(_.contains("enum")).get)

    val expectedEfforts = ModelConfig.ReasoningEfforts.toSet
    assertEquals(
      effortSchemaEnum(defs("model").obj("properties").obj("reasoning").obj),
      expectedEfforts,
      "model.reasoning enum",
    )
    assertEquals(
      effortSchemaEnum(defs("model").obj("properties").obj("efforts").obj("items").obj),
      expectedEfforts,
      "model.efforts enum",
    )
    assertEquals(
      effortSchemaEnum(schema("properties").obj("effort").obj),
      expectedEfforts + ModelConfig.DefaultEffort,
      "top-level effort enum",
    )

  test("key rotation respects escaped names and continuations in other bindings"):
    val file = writeCfg(tempDir(), Config.KeysFile, "# comment\\\nOTHER=one\\\nTOKEN=two\nTO\\KEN=old\nLAST=end\\")
    KeyBindings.bind(file, "TOKEN", "fresh-secret")
    val keys = KeyBindings.load(List(file))
    assertEquals(keys.get("OTHER"), Some("oneTOKEN=two"))
    assertEquals(keys.get("LAST"), Some("end"))
    assertEquals(keys.get("TOKEN"), Some("fresh-secret"))
    assert(!Files.readString(file).nn.contains("old"))
    assert(!keys.toString.contains("fresh-secret"))
    KeyBindings.unbind(file, "TOKEN")
    assert(!KeyBindings.read(file).contains("TOKEN"))

  test("KeyBindings.allocateKeyVariable skips already-bound variable names"):
    val empty = KeyBindings.empty
    assertEquals(KeyBindings.allocateKeyVariable("my-proxy", empty), "MY_PROXY_API_KEY")
    val existing = KeyBindings(List(Path.of("keys.properties").nn -> Map("MY_PROXY_API_KEY" -> "secret")))
    assertEquals(KeyBindings.allocateKeyVariable("my-proxy", existing), "MY_PROXY_API_KEY_2")

  test("hosts and denyHosts accept URL prefix patterns and reject invalid patterns at config load"):
    val valid = configFile(
      """{
        |  "hosts": [
        |    "docs.scala-lang.org",
        |    "https://github.com/lampepfl/atc",
        |    "https://raw.githubusercontent.com/lampepfl/atc/*",
        |    "http://localhost:8080/api",
        |    "gitlab.com/org/repo"
        |  ],
        |  "denyHosts": [
        |    "http://*",
        |    "https://github.com/lampepfl/atc/settings"
        |  ]
        |}""".stripMargin
    )
    val loaded = load(valid)
    assertEquals(loaded.settings.hosts.size, 5)
    assertEquals(loaded.settings.denyHosts.size, 2)

    for bad <- List(
        "",
        "ftp://github.com/lampepfl/atc",
        "https://user:pass@github.com/lampepfl/atc",
        "https://github.com/lampepfl/atc?tab=readme",
        "https://github.com/lampepfl/atc#top",
        "https://github.com/lampepfl/../evil",
        "https://github.com/lampepfl//atc",
        "localhost:8080/api",
      )
    do
      val hostsCfg = configFile(s"""{ "hosts": [${ujson.write(bad)}] }""")
      val e1 = intercept[IllegalArgumentException](load(hostsCfg))
      assert(e1.getMessage.nn.contains("hosts[0]"), s"$bad -> ${e1.getMessage}")
      val denyCfg = configFile(s"""{ "denyHosts": [${ujson.write(bad)}] }""")
      val e2 = intercept[IllegalArgumentException](load(denyCfg))
      assert(e2.getMessage.nn.contains("denyHosts[0]"), s"$bad -> ${e2.getMessage}")
