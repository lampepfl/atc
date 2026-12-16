package atc.llm

import atc.{Cli, Models, TestEnv}
import atc.config.{Config, ModelCatalog, ModelConfig, ModelSpec, ProjectTrust, ProviderConfig}
import atc.perms.Mode
import atc.platform.PlatformPath

import java.nio.file.Files

/** The model layer: stop-reason normalization, provider settings, the echo
  * model, adapter dispatch and the model catalog. */
class ModelSuite extends munit.FunSuite:

  private def collect(m: ChatModel, history: List[Msg]): (Completion, String) =
    val sb = StringBuilder()
    val c = m.complete("sys", history, Nil, StreamSink(sb.append(_)), () => false)
    (c, sb.toString)

  test("model stop reasons are normalized into typed loop states"):
    assertEquals(CompletionStop.fromReason("pause_turn"), CompletionStop.Resume)
    assertEquals(CompletionStop.fromReason("length"), CompletionStop.Truncated)
    assertEquals(CompletionStop.fromReason("MAX-TOKENS"), CompletionStop.Truncated)
    assertEquals(CompletionStop.fromReason("max_output_tokens"), CompletionStop.Truncated)
    assertEquals(CompletionStop.fromReason("model_context_window_exceeded"), CompletionStop.Truncated)
    assertEquals(CompletionStop.fromReason("CONTENT-FILTER"), CompletionStop.Blocked)
    assertEquals(CompletionStop.fromReason("refusal"), CompletionStop.Blocked)
    assertEquals(CompletionStop.fromReason("end_turn"), CompletionStop.Complete)

  // ── OpenAI reasoning effort for non-thinking calls ──────────────

  test("the lowest reasoning effort follows the model family, and is not sent to models not known to reason"):
    def lowest(id: String, configured: Boolean = false) = OpenAIShapedModel.lowestEffort(id, configured)
    assertEquals(lowest("gpt-5.1"), Some("none"))
    assertEquals(lowest("gpt-5.2-codex"), Some("none"))
    assertEquals(lowest("gpt-5"), Some("minimal"))
    assertEquals(lowest("gpt-5-mini"), Some("minimal"))
    assertEquals(lowest("gpt-5-mini-2025-08-07"), Some("minimal"))
    assertEquals(lowest("o3"), Some("low"))
    assertEquals(lowest("o4-mini"), Some("low"))
    assertEquals(lowest("openai/o1"), Some("low"))
    assertEquals(lowest("gpt-4.1"), None)
    assertEquals(lowest("gpt-4o-mini"), None)
    assertEquals(lowest("llama3.1"), None)
    // a model the config gives an effort to takes the parameter, so ask for the universal minimum
    assertEquals(lowest("deepseek-v4-pro", configured = true), Some("low"))

  test("effort fallback recognizes only reasoning-effort bad requests"):
    assert(OpenAIShapedModel.isReasoningEffortRejection(Some("reasoning_effort"), "unsupported parameter"))
    assert(OpenAIShapedModel.isReasoningEffortRejection(Some("reasoning"), "unsupported block"))
    assert(OpenAIShapedModel.isReasoningEffortRejection(None, "The reasoning.effort field is not supported"))
    assert(!OpenAIShapedModel.isReasoningEffortRejection(Some("input"), "input is too long"))
    assert(!OpenAIShapedModel.isReasoningEffortRejection(None, "unknown model"))

  test("the thinking switch of OpenAI-compatible vendors is `{\"type\": \"enabled\"|\"disabled\"}`"):
    import scala.jdk.OptionConverters.*
    def typeOf(on: Boolean) = OpenAIShapedModel.thinkingSwitch(on).asObject().toScala.get.get("type").asString().toScala
    assertEquals(typeOf(true), Some("enabled"))
    assertEquals(typeOf(false), Some("disabled"))

  // ── EchoModel ───────────────────────────────────────────────────

  test("EchoModel echoes a plain user message"):
    val (c, streamed) = collect(EchoModel("echo"), List(Msg.User("hello")))
    assertEquals(c.text, "echo: hello")
    assert(c.toolCalls.isEmpty)
    assertEquals(c.stopReason, "end_turn")
    assertEquals(c.stop, CompletionStop.Complete)
    assertEquals(streamed, "echo: hello")

  test("EchoModel turns a `run:` message into a run_scala tool call"):
    val (c, _) = collect(EchoModel("echo"), List(Msg.User("run: 1 + 1")))
    assertEquals(c.toolCalls.size, 1)
    assertEquals(c.toolCalls.head.name, "run_scala")
    assertEquals(c.stopReason, "tool_use")
    assertEquals(c.stop, CompletionStop.Complete)
    assertEquals(ujson.read(c.toolCalls.head.arguments).obj("code").str, "1 + 1")

  test("EchoModel reports tool results back"):
    val (c, _) =
      collect(EchoModel("echo"), List(Msg.ToolResults(List(ToolResult("id", "the output", isError = false)))))
    assert(c.text.contains("the output"))
    assert(c.toolCalls.isEmpty)

  test("echo: a run: message calls run_scala, even with a prepended agent note"):
    val m = EchoModel("echo")
    // The agent prepends `/new` and `/run` notes; the trigger must still be detected.
    val noted = "[sandbox notice] The Scala REPL was restarted (x).\n\nrun: 1 + 1"
    val (c, _) = collect(m, List(Msg.User(noted)))
    assertEquals(c.toolCalls.size, 1)
    val code = SdkJson.parseObject(c.toolCalls.head.arguments).value("code").str
    assertEquals(code, "1 + 1")
    // The trigger also works without a note, while a regular message is echoed.
    assertEquals(collect(m, List(Msg.User("run: 2 + 2")))._1.toolCalls.size, 1)
    val (plain, _) = collect(m, List(Msg.User("hello")))
    assertEquals(plain.text, "echo: hello")
    assert(plain.toolCalls.isEmpty)

  test("echo: a configured contextWindow is honored (so context-fitting demos work key-less)"):
    val m = EchoModel("echo", "echo", Some(5000))
    assertEquals(m.contextWindow, Some(5000))
    assertEquals(EchoModel("echo").contextWindow, None)

  test("EchoModel.simple and metadata"):
    val m = EchoModel("myalias")
    assertEquals(m.simple(None, "q").text, "echo: q")
    assertEquals(m.alias, "myalias")
    assertEquals(m.providerKey, "echo")
    assertEquals(m.webSearch, false)

  test("a model takes up a changed webSearch setting"):
    val spec = ModelSpec("p", "a", "openai", "a", Some("http://127.0.0.1:9"), Some("k"), ModelConfig())
    val m = ChatModel.create(spec)
    try
      assertEquals(m.webSearch, false)
      m.useWebSearch(true)
      assertEquals(m.webSearch, true)
      m.useWebSearch(false)
      assertEquals(m.webSearch, false)
    finally m.close()

  test("provider web search follows the sandbox mode: only full mode reaches the network"):
    val dir = TestEnv.tempDir("atc-search-mode")
    val global = dir.resolve("global.json").nn
    java.nio.file.Files.writeString(
      global,
      """{ "providers": { "p": { "api": "openai", "url": "http://127.0.0.1:9", "key": "k", "models": {
        |  "a": { "webSearch": true }, "b": { "webSearch": true } } } } }""".stripMargin
    )
    val models = Models(Cli.Args(cwd = dir), Config.load(dir, None, global), dir)
    try
      val a = models.client("a")
      assertEquals(a.webSearch, true)
      models.useMode(atc.perms.Mode.Local)
      assertEquals(a.webSearch, false)
      assertEquals(models.client("b").webSearch, false, "a client made in local mode starts without it")
      models.useMode(atc.perms.Mode.Full)
      assertEquals((a.webSearch, models.client("b").webSearch), (true, true))
    finally models.close()

  test("reasoning between tags is told from the answer, even when a tag is split across chunks"):
    val split = OpenAIChatModel.TagSplitter("<thought>", "</thought>")
    val parts = List("<tho", "ught>plan", " it</th", "ought>The answer", " is 42.<", "b>").flatMap(split.push) ++
      split.finish()
    def joined(thinking: Boolean) = parts.collect { case (`thinking`, text) => text }.mkString
    assertEquals(joined(true), "plan it")
    assertEquals(joined(false), "The answer is 42.<b>")
    assertEquals(OpenAIChatModel.answer("no tags <at all", "<thought>", "</thought>"), "no tags <at all")
    assertEquals(OpenAIChatModel.answer("<thought>unclosed", "<thought>", "</thought>"), "")

  // ── ChatModel.create dispatch ───────────────────────────────────

  private def spec(api: String, provider: String = "p", alias: String = "e") =
    ModelSpec(provider, alias, api, "ignored", None, None, ModelConfig())

  test("create dispatches on the provider's api and keeps the model's reference"):
    val m = ChatModel.create(spec("echo"))
    assert(m.isInstanceOf[EchoModel], m.getClass.getName)
    assertEquals(m.alias, "e")
    assertEquals(m.ref, "p/e")
    // The other names of an api, as `KeyBindings.variables` reads them too.
    assert(ChatModel.create(spec(" Claude ")).isInstanceOf[AnthropicModel])
    assert(ChatModel.create(spec("chat")).isInstanceOf[OpenAIChatModel])
    assert(ChatModel.create(spec("RESPONSES")).isInstanceOf[OpenAIResponsesModel])

  test("create rejects an unknown api with a helpful message"):
    val e = intercept[IllegalArgumentException](ChatModel.create(spec("myllm")))
    assert(e.getMessage.nn.contains("myllm"), e.getMessage)
    assert(e.getMessage.nn.contains("anthropic"), e.getMessage)

  test("provider models expose the output allowance used by context fitting"):
    val capped = ModelSpec("p", "gpt", "openai", "gpt", None, None, ModelConfig(maxTokens = Some(1234)))
    assertEquals(ChatModel.create(capped).maxOutputTokens, Some(1234))
    // Anthropic requires max_tokens; the adapter sends 32k when it is not configured.
    assertEquals(ChatModel.create(spec("anthropic")).maxOutputTokens, Some(32000))

  // ── ModelCatalog ────────────────────────────────────────────────

  private def catalog(providers: (String, String, List[String])*): ModelCatalog =
    ModelCatalog.from(Config(providers = providers.map { (name, api, aliases) =>
      name -> ProviderConfig(Some(api), models = aliases.map(_ -> ModelConfig()).toMap)
    }.toMap))

  test("a model is found by its alias, or by provider/alias"):
    val c = catalog(("anthropic", "anthropic", List("claude", "sonnet")), ("ollama", "openai", List("llama")))
    assertEquals(c.find("claude").ref, "anthropic/claude")
    assertEquals(c.find("anthropic/claude").ref, "anthropic/claude")
    assertEquals(c.find("Claude").ref, "anthropic/claude") // case-insensitive
    assertEquals(c.find("llama").provider, "ollama")
    // stable order (provider, then alias) and short labels while they are unique
    assertEquals(c.labels, List("claude", "sonnet", "llama"))
    assertEquals(c.default.ref, "anthropic/claude")
    // `name` defaults to the alias
    assertEquals(c.find("llama").modelId, "llama")

  test("a display name is presentation-only and formats banner and model-list names"):
    val configured = Config(
      providers = Map(
        "p" -> ProviderConfig(
          Some("openai"),
          models = Map(
            "stable-alias" -> ModelConfig(
              name = Some("backend-id"),
              webSearch = Some(true),
              displayName = Some("Friendly Model"),
            )
          ),
        )
      )
    )
    val c = ModelCatalog.from(configured)
    val modelSpec = c.find("stable-alias")
    val model = ChatModel.create(modelSpec)

    assertEquals(modelSpec.displayName, Some("Friendly Model"))
    assertEquals(modelSpec.modelId, "backend-id")
    assertEquals(c.labels, List("stable-alias"))
    assertEquals(model.ref, "p/stable-alias")
    assertEquals(model.modelId, "backend-id")
    assertEquals(Models.describe(model, modelSpec), "p/stable-alias — Friendly Model (web search)")
    intercept[IllegalArgumentException](c.find("Friendly Model"))

  test("model presentation is unchanged without a display name"):
    val modelSpec = spec("echo")
    val model = ChatModel.create(modelSpec)
    assertEquals(Models.describe(model, modelSpec), "p/e — echo")

  test("a bare alias two providers share is ambiguous; the qualified name is not"):
    val c = catalog(("ollama", "openai", List("llama")), ("vllm", "openai", List("llama")))
    val e = intercept[IllegalArgumentException](c.find("llama"))
    assert(e.getMessage.nn.contains("Ambiguous"), e.getMessage)
    assert(e.getMessage.nn.contains("ollama/llama") && e.getMessage.nn.contains("vllm/llama"), e.getMessage)
    assertEquals(c.find("vllm/llama").provider, "vllm")
    // an ambiguous alias is labelled with its provider everywhere
    assertEquals(c.labels, List("ollama/llama", "vllm/llama"))

  test("an unknown model names the configured ones"):
    val e = intercept[IllegalArgumentException](catalog(("p", "openai", List("a", "b"))).find("nope"))
    assert(e.getMessage.nn.contains("Unknown model 'nope'"), e.getMessage)
    assert(e.getMessage.nn.contains("a, b"), e.getMessage)

  test("listing every model waits a bounded time for a slow provider, which keeps its stored list until it answers"):
    val store = atc.config.ModelListStore(
      TestEnv.tempDir("atc-lists").resolve("model-lists.json").nn
    )
    val slow = ModelSpec("slow", "", "openai", "", Some("http://localhost:1"), None, ModelConfig())
    store.save(slow, List(slow.listed("old", ModelConfig())))
    val release = java.util.concurrent.CountDownLatch(1)
    val c = ModelCatalog(
      Nil,
      List(slow),
      Some { p =>
        release.await()
        List(p.listed("new", ModelConfig()))
      },
      Some(store),
      listWait = java.time.Duration.ofMillis(300),
    )
    try assertEquals(c.models.map(_.ref), List("slow/old"))
    finally release.countDown()
    assertEquals(c.models.map(_.ref), List("slow/new"))

  test("a config model that names no model is ignored with a warning naming its file; -m is not"):
    val dir = TestEnv.tempDir("atc-models")
    val global = dir.resolve("global.json").nn
    java.nio.file.Files.writeString(global, """{ "providers": { "p": { "api": "echo", "models": { "a": {} } } } }""")
    val project = dir.resolve("project").nn
    java.nio.file.Files.createDirectories(project.resolve(".atc"))
    java.nio.file.Files.writeString(
      Config.projectPath(project),
      """{ "model": "typo", "classifiedModel": "p/a" }"""
    )
    val configuration = Config.load(project, None, global, trustProject = true)
    val models = Models(Cli.Args(cwd = project), configuration, dir)
    val warned = List.newBuilder[String]
    assertEquals(models.configured("model", configuration.settings.model, warned += _), None)
    assertEquals(
      models.configured("classifiedModel", configuration.settings.classifiedModel, warned += _).map(_.ref),
      Some("p/a")
    )
    assertEquals(models.configured("model", None, warned += _), None)
    val warnings = warned.result()
    assertEquals(warnings.size, 1, warnings)
    assert(
      warnings.head.startsWith(
        s"Ignoring model in ${PlatformPath.display(Config.projectPath(project))}: Unknown model 'typo'"
      ),
      warnings.head
    )
    val (fallback, wasNamed) = models.initialWithSource(_ => ())
    assertEquals(fallback.ref, "p/a", "the only model stands in")
    assert(!wasNamed, "the config's model named none, so this one was not chosen by the user")
    intercept[IllegalArgumentException](Models(
      Cli.Args(cwd = project, model = Some("typo")),
      configuration,
      dir
    ).initial(_ => ()))

  test("a key variable that nothing binds is named at the start"):
    val dir = TestEnv.tempDir("atc-unset-key")
    val global = dir.resolve("config.json").nn
    java.nio.file.Files.writeString(
      global,
      """{ "providers": { "p": { "api": "echo", "key": "${ATC_TEST_KEY_THAT_IS_NOT_SET}", "models": { "a": {} } },
        |                 "q": { "api": "echo", "key": "literal", "models": { "b": {} } } } }""".stripMargin
    )
    def warnings(model: String): List[String] =
      val warned = List.newBuilder[String]
      val models = Models(Cli.Args(cwd = dir, model = Some(model)), Config.load(dir, None, global), dir)
      try models.initial(warned += _)
      finally models.close()
      warned.result()
    val unset = warnings("a")
    assert(unset.exists(_.startsWith("ATC_TEST_KEY_THAT_IS_NOT_SET, which the config names as the key of p/a")), unset)
    assertEquals(warnings("b"), Nil)

  test("the model last chosen is kept in the atc directory the session started with"):
    val dir = TestEnv.tempDir("atc-last")
    val global = dir.resolve("config.json").nn
    java.nio.file.Files.writeString(
      global,
      """{ "providers": { "p": { "api": "echo", "models": { "a": {}, "b": {} } } } }"""
    )
    val models = Models(Cli.Args(cwd = dir), Config.load(dir, None, global), dir)
    try
      assertEquals(models.initial(_ => ()).ref, "p/a", "the first model while none is remembered")
      models.rememberLast("p/b")
      assertEquals(java.nio.file.Files.readString(dir.resolve("last-model")).nn.trim, "p/b")
      val (remembered, rememberedNamed) = models.initialWithSource(_ => ())
      assertEquals(remembered.ref, "p/b")
      assert(!rememberedNamed)
      val named = Models(Cli.Args(cwd = dir, model = Some("b")), Config.load(dir, None, global), dir)
      try
        val (explicit, explicitNamed) = named.initialWithSource(_ => ())
        assertEquals(explicit.ref, "p/b")
        assert(explicitNamed)
      finally named.close()
    finally models.close()

  test("a project config cannot move the global classified model to another model"):
    val dir = TestEnv.tempDir("atc-classified")
    val global = dir.resolve(".atc").resolve("config.json").nn
    java.nio.file.Files.createDirectories(global.getParent)
    java.nio.file.Files.writeString(
      global,
      """{ "classifiedModel": "safe", "providers": {
        |  "local": { "api": "echo", "models": { "safe": { "name": "local-model" } } },
        |  "cloud": { "api": "echo", "models": { "big": {} } } } }""".stripMargin
    )
    def classified(project: String): (Option[String], List[String]) =
      val cwd = dir.resolve(s"p${project.hashCode.abs}").nn
      java.nio.file.Files.createDirectories(cwd.resolve(".atc"))
      java.nio.file.Files.writeString(Config.projectPath(cwd), project)
      val configuration = Config.load(cwd, None, global)
      assertEquals(ProjectTrust.pending(cwd, global.getParent.nn), None, "nothing is put to the user")
      val models = Models(Cli.Args(cwd = cwd), configuration, global.getParent.nn)
      val warned = List.newBuilder[String]
      val ref = models.classified(warned += _).map(_.ref)
      models.close()
      (ref, warned.result())
    assertEquals(classified("{}"), (Some("local/safe"), Nil))
    assertEquals(classified("""{ "providers": { "cloud": { "models": { "extra": {} } } } }""")._1, Some("local/safe"))
    // the provider that defines the alias turned off, and the alias added to another provider
    val (moved, warnings) = classified(
      """{ "providers": { "local": { "enabled": false }, "cloud": { "models": { "safe": { "name": "big" } } } } }"""
    )
    assertEquals(moved, None)
    assertEquals(warnings.size, 1, warnings)
    assert(warnings.head.startsWith(s"Ignoring classifiedModel in ${PlatformPath.display(global)}"), warnings.head)
    // the alias given another model of the same provider
    assertEquals(classified("""{ "providers": { "local": { "models": { "safe": { "name": "other" } } } } }""")._1, None)

  test("the config's effort replaces the model's reasoning at start, unless the model does not take it"):
    val dir = TestEnv.tempDir("atc-effort")
    val global = dir.resolve("global.json").nn
    java.nio.file.Files.writeString(
      global,
      """{ "providers": { "p": { "api": "openai", "url": "http://127.0.0.1:9", "key": "k", "models": {
        |  "a": { "reasoning": "low", "efforts": ["low", "high"] } } } } }""".stripMargin
    )
    def start(project: String): (ChatModel, List[String]) =
      val cwd = dir.resolve(s"p${project.hashCode.abs}").nn
      java.nio.file.Files.createDirectories(cwd.resolve(".atc"))
      java.nio.file.Files.writeString(Config.projectPath(cwd), project)
      val models = Models(Cli.Args(cwd = cwd), Config.load(cwd, None, global), dir)
      val warned = List.newBuilder[String]
      val model = models.initial(warned += _)
      models.close()
      (model, warned.result())
    val (configured, none) = start("{}")
    assertEquals((configured.effort, configured.defaultEffort, none), (Some("low"), Some("low"), Nil))
    assertEquals(start("""{ "effort": "high" }""")._1.effort, Some("high"))
    assertEquals(start("""{ "effort": "default" }""")._1.effort, None)
    val (kept, warnings) = start("""{ "effort": "max" }""")
    assertEquals(kept.effort, Some("low"))
    assertEquals(warnings.size, 1, warnings)
    assert(warnings.head.contains("p/a supports low | high, not 'max'"), warnings.head)

  // ── Anthropic prompt caching ────────────────────────────────────

  test("the history cache breakpoint is the last user-role message"):
    val user = Msg.User("q")
    val assistant = Msg.Assistant("a", Nil, None)
    val results = Msg.ToolResults(List(ToolResult("id", "out", isError = false)))
    assertEquals(AnthropicModel.cacheBreakpoint(List(user, assistant, results)), 2)
    assertEquals(AnthropicModel.cacheBreakpoint(List(user, assistant, Msg.Continuation("go"))), 2)
    // A round resumed after a server-side pause re-sends a history ending in an
    // assistant message; the breakpoint stays on the last user-role message.
    assertEquals(AnthropicModel.cacheBreakpoint(List(user, assistant)), 0)
    assertEquals(AnthropicModel.cacheBreakpoint(List(assistant)), -1)
    assertEquals(AnthropicModel.cacheBreakpoint(Nil), -1)

  test("request headers: the user agent unless configured, and the conversation id for ${ATC_SESSION}"):
    def spec(headers: Map[String, String]) =
      ModelSpec("p", "m", "openai", "m", None, None, ModelConfig(), headers)
    assertEquals(Providers.headers(spec(Map.empty)), Map("User-Agent" -> Providers.UserAgent))
    assert(Providers.UserAgent.startsWith("atc/"))
    assertEquals(Providers.headers(spec(Map("User-Agent" -> "mine/1")))("User-Agent"), "mine/1")
    assertEquals(Providers.headers(spec(Map("user-agent" -> "mine/1"))), Map("user-agent" -> "mine/1"))
    val withSession = spec(Map("x-session" -> ProviderConfig.SessionRef, "x-plain" -> "v"))
    val first = Providers.headers(withSession)
    assertEquals(first("x-plain"), "v")
    assert(first("x-session").matches("[0-9a-f-]{36}"), first("x-session"))
    // stable within a conversation, renewed by a new one
    assertEquals(Providers.headers(withSession)("x-session"), first("x-session"))
    Providers.newConversation()
    assertNotEquals(Providers.headers(withSession)("x-session"), first("x-session"))

  test("chat chunks are accumulated whichever way the usage arrives: after, on, or twice around the finish chunk"):
    import com.openai.models.chat.completions.{ChatCompletion, ChatCompletionChunk}
    import com.openai.models.completions.CompletionUsage
    def chunk(content: String, finished: Boolean, usage: Option[CompletionUsage]) =
      val delta = ChatCompletionChunk.Choice.Delta.builder().content(content).build()
      val choice = ChatCompletionChunk.Choice.builder().index(0L).delta(delta)
        .finishReason(if finished then java.util.Optional.of(ChatCompletionChunk.Choice.FinishReason.STOP)
        else java.util.Optional.empty())
        .build()
      ChatCompletionChunk.builder().id("c").created(1L).model("m").addChoice(choice)
        .usage(usage.map(java.util.Optional.of).getOrElse(java.util.Optional.empty())).build()
    def usageOf(total: Long) =
      CompletionUsage.builder().promptTokens(38L).completionTokens(total - 38L).totalTokens(total).build()
    def usageOnly(total: Long) =
      ChatCompletionChunk.builder().id("c").created(1L).model("m").choices(java.util.List.of()).usage(usageOf(
        total
      )).build()
    val bare = ChatCompletionChunk.builder().id("c").created(1L).model("m").choices(java.util.List.of()).build()
    def feed(chunks: ChatCompletionChunk*): ChatCompletion =
      val f = OpenAIChatModel.ChunkFeed()
      chunks.foreach(f.accumulate)
      f.completion()
    def text(c: ChatCompletion) = c.choicesOrThrow().get(0).messageOrThrow().contentOrThrow()
    def total(c: ChatCompletion) = c.usageOrThrow().totalTokensOrThrow()
    // OpenAI's shape: finish chunk, then a choice-less usage chunk
    val openai = feed(chunk("po", false, None), chunk("ng", true, None), usageOnly(67))
    assertEquals(text(openai), "pong")
    assertEquals(total(openai), 67L)
    // DeepSeek's shape: the usage rides on the finish chunk
    val deepseek = feed(chunk("po", false, None), chunk("ng", true, Some(usageOf(67))))
    assertEquals(text(deepseek), "pong")
    assertEquals(total(deepseek), 67L)
    // GLM through OpenCode's gateway: both, and the later one wins; a choice-less chunk
    // without usage (a cost line) is ignored
    val glm = feed(chunk("po", false, None), chunk("ng", true, Some(usageOf(67))), usageOnly(68), bare)
    assertEquals(text(glm), "pong")
    assertEquals(total(glm), 68L)
    // running usage on every chunk, and none at all
    assertEquals(total(feed(chunk("po", false, Some(usageOf(40))), chunk("ng", true, Some(usageOf(67))))), 67L)
    assert(feed(chunk("po", false, None), chunk("ng", true, None)).usage().isEmpty)
    // a stream cut before its finish chunk fails clearly instead of building a completion without choices
    val cut = intercept[IllegalStateException](feed(chunk("po", false, None), usageOnly(67)))
    assert(cut.getMessage.nn.contains("not yet received"), cut.getMessage)

  test("Models.useMode updates webSearch on isolated extraClients without letting project overrides enable it"):
    val dir = TestEnv.tempDir("atc-extra-clients")
    val global = dir.resolve("global.json").nn
    Files.writeString(
      global,
      """{ "webSearch": true, "providers": { "p": { "api": "openai", "url": "http://127.0.0.1:9", "key": "k",
        |  "models": { "fast": { "name": "m1", "webSearch": true } } } } }""".stripMargin,
    )
    val configuration = Config.load(dir, None, global)
    val models = Models(Cli.Args(cwd = dir), configuration, dir)
    try
      val baseSpec = models.catalog.find("fast")
      val primary = models.client(baseSpec)
      val isolatedOn = models.client(baseSpec.copy(settings = baseSpec.settings.copy(temperature = Some(0.1))))
      val isolatedOff = models.client(
        baseSpec.copy(settings = baseSpec.settings.copy(temperature = Some(0.2), webSearch = Some(false)))
      )
      assert(primary ne isolatedOn)
      assert(primary ne isolatedOff)
      assert(primary.webSearch && isolatedOn.webSearch && !isolatedOff.webSearch)
      models.useMode(Mode.ReadOnly)
      assert(!primary.webSearch && !isolatedOn.webSearch && !isolatedOff.webSearch)
      models.useMode(Mode.Full)
      assert(primary.webSearch && isolatedOn.webSearch && !isolatedOff.webSearch)
    finally models.close()

  test("Models.reload evicts deleted model refs and keeps grantingCatalog cached"):
    val dir = TestEnv.tempDir("atc-reload-evict")
    val global = dir.resolve("config.json").nn
    Files.writeString(
      global,
      """{ "providers": { "p": { "api": "echo", "models": { "a": {}, "b": {} } } } }""",
    )
    val models = Models(Cli.Args(cwd = dir), Config.load(dir, None, global), dir)
    try
      val firstA = models.client("p/a")
      val firstB = models.client("p/b")
      assertEquals(models.grantingCatalog.configured.map(_.ref), List("p/a", "p/b"))
      // Remove p/a from config and reload: p/a must be evicted while p/b stays cached.
      Files.writeString(global, """{ "providers": { "p": { "api": "echo", "models": { "b": {} } } } }""")
      models.reload()
      assert(models.client("p/b") eq firstB)
      assertEquals(models.grantingCatalog.configured.map(_.ref), List("p/b"))
      // Re-adding p/a creates a fresh client rather than returning the deleted one.
      Files.writeString(global, """{ "providers": { "p": { "api": "echo", "models": { "a": {}, "b": {} } } } }""")
      models.reload()
      assert(models.client("p/a") ne firstA)
      assert(models.client("p/b") eq firstB)
    finally models.close()
