package atc.config

import atc.TestEnv

import java.nio.file.{Files, Path}

/** The preset model catalog: how an entry matches a model, how matching entries
  * merge, where a preset ranks against what a provider reports and what the
  * user configures, and that the catalog shipped with the release is sound. */
class ModelPresetsSuite extends munit.FunSuite:

  private def spec(
    provider: String = "zai",
    api: String = "anthropic",
    modelId: String = "glm-5.4",
    settings: ModelConfig = ModelConfig(),
  ): ModelSpec =
    ModelSpec(provider, modelId, api, modelId, baseUrl = None, apiKey = None, settings = settings)

  private def entry(
    name: String,
    provider: Option[String] = None,
    api: Option[String] = None,
    only: Boolean = false,
  )(metadata: ModelConfig): PresetEntry =
    PresetEntry(PresetMatch(name, provider, api), metadata, only)

  private def window(n: Int): Option[Tokens] = Some(Tokens(n))

  // ---- matching ----

  test("an entry matches the whole model id, ignoring case"):
    val presets = ModelPresets.of(List(entry("glm-5\\.4")(ModelConfig(efforts = Some(List("low"))))))
    assertEquals(presets(spec(modelId = "glm-5.4")).settings.efforts, Some(List("low")))
    assertEquals(presets(spec(modelId = "GLM-5.4")).settings.efforts, Some(List("low")))
    // Anchored: a longer id is a different model, not a match.
    assertEquals(presets(spec(modelId = "glm-5.4-mini")).settings.efforts, None)

  test("an id listed under a vendor prefix matches without the entry spelling it out"):
    val presets = ModelPresets.of(List(entry("glm-5\\.4")(ModelConfig(efforts = Some(List("max"))))))
    val listed = spec(provider = "openrouter", api = "openai", modelId = "z-ai/glm-5.4")
    assertEquals(presets(listed).settings.efforts, Some(List("max")))

  test("provider and api scopes narrow an entry, and `*` does not"):
    val scoped = ModelPresets.of(
      List(
        entry("glm-5\\.4", provider = Some("zai"))(ModelConfig(displayName = Some("on zai"))),
        entry("glm-5\\.4", api = Some("openai"))(ModelConfig(reasoningSummary = None, maxTokens = None)),
      )
    )
    assertEquals(scoped(spec(provider = "zai")).settings.displayName, Some("on zai"))
    assertEquals(scoped(spec(provider = "openrouter")).settings.displayName, None)
    val starred = ModelPresets.of(
      List(entry("glm-5\\.4", provider = Some("*"))(ModelConfig(displayName = Some("anywhere"))))
    )
    assertEquals(starred(spec(provider = "openrouter")).settings.displayName, Some("anywhere"))

  test("an api scope accepts every spelling of its protocol"):
    val presets = ModelPresets.of(
      List(entry("glm-5\\.4", api = Some("claude"))(ModelConfig(efforts = Some(List("high")))))
    )
    assertEquals(presets(spec(api = "anthropic")).settings.efforts, Some(List("high")))
    assertEquals(presets(spec(api = "openai")).settings.efforts, None)

  // ---- merging ----

  test("matching entries merge field by field, the more specific winning each field"):
    val presets = ModelPresets.of(
      List(
        entry("glm-5\\.4")(ModelConfig(efforts = Some(List("low", "high", "max")), contextWindow = window(1000000))),
        entry("glm-5\\.4", provider = Some("openrouter"))(ModelConfig(contextWindow = window(128000))),
      )
    )
    val onZai = presets(spec(provider = "zai")).settings
    assertEquals(onZai.efforts, Some(List("low", "high", "max")))
    assertEquals(onZai.contextWindow.map(_.toInt), Some(1000000))
    // The narrow entry corrects only the window; the effort levels still come from the broad one.
    val onRouter = presets(spec(provider = "openrouter")).settings
    assertEquals(onRouter.efforts, Some(List("low", "high", "max")))
    assertEquals(onRouter.contextWindow.map(_.toInt), Some(128000))

  test("between entries of the same scope the one that spells out more of the id wins"):
    val presets = ModelPresets.of(
      List(
        entry("glm-4\\.7-flash")(ModelConfig(displayName = Some("flash"))),
        entry("glm-4\\.7")(ModelConfig(displayName = Some("plain"))),
      )
    )
    // Written in the less specific order on purpose: specificity is computed, not positional.
    assertEquals(presets(spec(modelId = "glm-4.7-flash")).settings.displayName, Some("flash"))
    assertEquals(presets(spec(modelId = "glm-4.7")).settings.displayName, Some("plain"))

  test("`only` drops the lower-priority entries that also match"):
    val presets = ModelPresets.layered(
      shipped = List(
        entry("glm-5\\.4")(ModelConfig(efforts = Some(List("low", "high", "max")), contextWindow = window(1000000)))
      ),
      own = List(entry("glm-5\\.4", only = true)(ModelConfig(efforts = Some(List("max"))))),
    )
    val settings = presets(spec()).settings
    assertEquals(settings.efforts, Some(List("max")))
    // The shipped window went with the entry it was written on.
    assertEquals(settings.contextWindow, None)

  test("an empty effort list survives merging: the model takes no effort setting"):
    val presets = ModelPresets.of(List(entry("glm-4\\.7")(ModelConfig(efforts = Some(Nil), thinking = Some(true)))))
    val settings = presets(spec(modelId = "glm-4.7")).settings
    assertEquals(settings.efforts, Some(Nil))
    assertEquals(settings.thinking, Some(true))

  // ---- precedence ----

  test("what the provider reports or the user configures wins over a preset"):
    val presets = ModelPresets.of(
      List(entry("glm-5\\.4")(ModelConfig(efforts = Some(List("low", "high", "max")), contextWindow = window(1000000))))
    )
    val reported = ModelConfig(contextWindow = window(200000), efforts = Some(List("high")))
    val settings = presets(spec(settings = reported)).settings
    assertEquals(settings.contextWindow.map(_.toInt), Some(200000))
    assertEquals(settings.efforts, Some(List("high")))

  test("a user entry outranks a shipped one however specific the shipped one is"):
    val presets = ModelPresets.layered(
      shipped = List(entry("glm-5\\.4", provider = Some("zai"))(ModelConfig(efforts = Some(List("low"))))),
      own = List(entry("glm-5\\.4")(ModelConfig(efforts = Some(List("max"))))),
    )
    assertEquals(presets(spec()).settings.efforts, Some(List("max")))

  // ---- robustness ----

  test("an entry that cannot be used is skipped, not fatal"):
    val presets = ModelPresets.of(
      List(
        entry("glm-5\\.4(")(ModelConfig(efforts = Some(List("low")))),
        entry("glm-5\\.4")(ModelConfig(efforts = Some(List("max")))),
      )
    )
    assertEquals(presets.size, 1)
    assertEquals(presets(spec()).settings.efforts, Some(List("max")))

  test("an entry that fills nothing in is dropped: a misspelled field is silently ignored by JSON"):
    // `"contextWindows"` is not a field, so the reader leaves the entry empty.
    val read = upickle.default.read[List[PresetEntry]](
      """[{"match": {"name": "glm-5\\.4"}, "metadata": {"contextWindows": 1000}}]"""
    )
    assert(ModelPresets.fillsNothing(read.head))
    assertEquals(ModelPresets.of(read).size, 0)

  test("a catalog cannot set a choice the user owns"):
    val metadata = ModelConfig(reasoning = Some("max"), webSearch = Some(true), maxTokens = Some(1000))
    assertEquals(ModelPresets.unsettable(metadata).sorted, List("maxTokens", "reasoning", "webSearch"))
    // Even if such an entry is loaded, filling never applies those fields.
    val presets = ModelPresets.of(List(entry("glm-5\\.4")(metadata.copy(efforts = Some(List("max"))))))
    val settings = presets(spec()).settings
    assertEquals(settings.efforts, Some(List("max")))
    assertEquals(settings.reasoning, None)
    assertEquals(settings.webSearch, None)
    assertEquals(settings.maxTokens, None)

  // ---- the catalog shipped with the release ----

  test("the shipped catalog is readable, and every entry of it is usable"):
    val presets = ModelPresets.builtin
    assert(presets.size > 0, "the build did not bundle /atc/models.json")
    val entries = upickle.default.read[List[PresetEntry]](Config.resource("/atc/models.json"))
    assertEquals(entries.size, presets.size, "some entry of the shipped catalog was skipped")
    for e <- entries do
      assert(!ModelPresets.fillsNothing(e), s"${e.when.name} fills nothing in; check its field names")
      assertEquals(ModelPresets.unsettable(e.metadata), Nil, s"${e.when.name} sets a field a catalog cannot set")

  test("the shipped catalog gives GLM-5.4 the three effort levels Z.ai honors"):
    val settings = ModelPresets.builtin(spec(modelId = "glm-5.4")).settings
    assertEquals(settings.efforts, Some(List("low", "high", "max")))
    assertEquals(settings.contextWindow.map(_.toInt), Some(1000000))

  test("the shipped catalog gives the GLM models that only switch thinking no effort levels"):
    assertEquals(ModelPresets.builtin(spec(modelId = "glm-4.7")).settings.efforts, Some(Nil))
    assertEquals(ModelPresets.builtin(spec(modelId = "glm-5")).settings.efforts, Some(Nil))

  test("the shipped catalog covers every model family it was built from"):
    // One id per vendor family, so regenerating the catalog cannot quietly drop one.
    val families = List(
      "glm-5.4" -> Some(List("low", "high", "max")),
      "glm-4.7" -> Some(Nil),
      "gpt-5.6" -> Some(List("none", "low", "medium", "high", "xhigh", "max")),
      "gpt-5.4-mini" -> Some(List("none", "low", "medium", "high", "xhigh")),
      "claude-opus-5-5" -> Some(List("low", "medium", "high", "xhigh", "max")),
      "grok-4.6" -> Some(List("low", "medium", "high", "xhigh")),
      "kimi-k3" -> Some(List("low", "high", "max")),
      "kimi-k2.6" -> Some(Nil),
      "moonshot-v1-32k" -> None,
      // Only a gateway's listing described this one, so it used to be scoped to that
      // route; collapsed to the model, it says what it says everywhere: a thinking
      // switch and no effort levels.
      "MiniMax-M2.7" -> Some(Nil),
      "deepseek-v4-pro" -> Some(List("low", "high", "max")),
      "qwen3.8-max" -> Some(List("low", "medium", "xhigh")),
      "qwen3.7-plus" -> Some(Nil),
      "mimo-v2.6-pro" -> Some(Nil),
      "codegeex-4" -> None,
      "charglm-4" -> None,
    )
    for (id, efforts) <- families do
      assertEquals(ModelPresets.builtin(spec(modelId = id)).settings.efforts, efforts, id)

  test("the shipped catalog knows a context window for the models whose provider reports none"):
    val windows = List(
      "glm-5.4" -> 1000000,
      "glm-4.5" -> 131072,
      "gpt-5.6" -> 1050000,
      "gpt-5.4-mini" -> 400000,
      "claude-haiku-4-5" -> 200000,
      "grok-4.6" -> 500000,
      "kimi-k3" -> 1048576,
      "k3-256k" -> 262144,
      "moonshot-v1-32k" -> 32768,
      "MiniMax-M2.5-highspeed" -> 204800,
      "qwen3-max" -> 262144,
      "mimo-v2-omni" -> 262144,
      "charglm-4" -> 8192,
    )
    for (id, tokens) <- windows do
      assertEquals(ModelPresets.builtin(spec(modelId = id)).settings.contextWindow.map(_.toInt), Some(tokens), id)

  test("an id a gateway lists under a vendor prefix is described by the same entry"):
    for (listed, bare) <- List(
        "z-ai/glm-5.4" -> "glm-5.4",
        "openai/gpt-5.6" -> "gpt-5.6",
        "x-ai/grok-4.6" -> "grok-4.6",
        "moonshotai/kimi-k3" -> "kimi-k3",
      )
    do
      val under = ModelPresets.builtin(spec(provider = "openrouter", api = "openai", modelId = listed)).settings
      val plain = ModelPresets.builtin(spec(provider = "openrouter", api = "openai", modelId = bare)).settings
      assertEquals(under.efforts, plain.efforts, listed)
      assertEquals(under.contextWindow.map(_.toInt), plain.contextWindow.map(_.toInt), listed)

  test("every shipped entry names a model and nothing else"):
    // The catalog describes models, not providers or endpoints: the same model
    // behind a vendor and behind a gateway gets the same description, and no
    // entry depends on what the user called a provider or where it points.
    val entries = upickle.default.read[List[PresetEntry]](Config.resource("/atc/models.json"))
    val scoped = entries.filter(e => e.when.provider.isDefined || e.when.api.isDefined)
    assertEquals(scoped.map(_.when.name), Nil, "a shipped entry is scoped to a provider or an api")

  test("a model is described the same however its provider is reached"):
    // Whatever provider name, protocol or address serves GLM-5.3, it is one model.
    val everywhere = List(
      spec(provider = "zai", api = "anthropic", modelId = "glm-5.3"),
      spec(provider = "mine", api = "openai", modelId = "glm-5.3"),
      spec(provider = "openrouter", api = "openai", modelId = "z-ai/glm-5.3"),
    )
    for s <- everywhere do
      val settings = ModelPresets.builtin(s.copy(baseUrl = Some("https://gw.example/v1"))).settings
      assertEquals(settings.efforts, Some(List("low", "high", "max")), s.toString)
      assertEquals(settings.contextWindow.map(_.toInt), Some(1000000), s.toString)

  test("a model OpenAI serves is given no thinking switch, which OpenAI rejects"):
    for id <- List("gpt-5.6", "gpt-5.4", "gpt-5.4-pro", "gpt-5.3-codex", "gpt-6-astra") do
      assertEquals(ModelPresets.builtin(spec(api = "openai-responses", modelId = id)).settings.thinking, None, id)

  // ---- wiring ----

  test("a listed model is enriched through the catalog, by name and in the model list"):
    val provider =
      ProviderConfig(api = Some("anthropic"), url = Some("https://api.z.ai/api/anthropic"), key = Some("k"))
    val config = Config(providers = Map("zai" -> provider))
    val listed = (p: ModelSpec) => List(p.listed("glm-5.4", p.settings))
    val catalog = ModelCatalog.from(config, discover = Some(listed), presets = ModelPresets.builtin)
    assertEquals(catalog.find("zai/glm-5.4").settings.efforts, Some(List("low", "high", "max")))
    assertEquals(catalog.models.map(_.settings.efforts), List(Some(List("low", "high", "max"))))

  test("an unknown id taken as given is enriched too"):
    val provider =
      ProviderConfig(api = Some("anthropic"), url = Some("https://api.z.ai/api/anthropic"), key = Some("k"))
    val config = Config(providers = Map("zai" -> provider))
    // No discovery, so `find` takes the id as given; the catalog still describes it.
    val catalog = ModelCatalog.from(config, presets = ModelPresets.builtin)
    assertEquals(catalog.find("zai/glm-5.4").settings.efforts, Some(List("low", "high", "max")))

  test("a stored model list keeps what the provider said, never a preset"):
    val dir = TestEnv.tempDir("atc-presets")
    val store = ModelListStore.in(dir)
    val provider =
      ProviderConfig(api = Some("anthropic"), url = Some("https://api.z.ai/api/anthropic"), key = Some("k"))
    val config = Config(providers = Map("zai" -> provider))
    val listed = (p: ModelSpec) => List(p.listed("glm-5.4", p.settings))
    val catalog =
      ModelCatalog.from(config, discover = Some(listed), store = Some(store), presets = ModelPresets.builtin)
    assertEquals(catalog.models.map(_.settings.efforts), List(Some(List("low", "high", "max"))))
    val saved = Files.readString(dir.resolve("model-lists.json")).nn
    assert(!saved.contains("efforts"), s"a preset reached the stored list: $saved")
    assert(!saved.contains("contextWindow"), s"a preset reached the stored list: $saved")
    // Read back, the stored list is still bare, and the catalog enriches it again.
    assertEquals(store.load(catalog.discoverable).values.flatten.map(_.settings.efforts).toList, List(None))

  test("a user catalog in the atc directory is layered over the shipped one"):
    val dir = TestEnv.tempDir("atc-presets")
    Files.writeString(
      dir.resolve(ModelPresets.FileName),
      """[{"match": {"name": "glm-5\\.4"}, "metadata": {"efforts": ["max"], "contextWindow": "128k"}}]""",
    )
    val settings = ModelPresets.load(dir)(spec(modelId = "glm-5.4")).settings
    assertEquals(settings.efforts, Some(List("max")))
    assertEquals(settings.contextWindow.map(_.toInt), Some(128000))

  test("a user entry refines a shipped one rather than replacing it"):
    val dir = TestEnv.tempDir("atc-presets")
    // Only the effort levels are corrected; the shipped window still applies.
    Files.writeString(
      dir.resolve(ModelPresets.FileName),
      """[{"match": {"name": "glm-5\\.4"}, "metadata": {"efforts": ["max"]}}]""",
    )
    val settings = ModelPresets.load(dir)(spec(modelId = "glm-5.4")).settings
    assertEquals(settings.efforts, Some(List("max")))
    assertEquals(settings.contextWindow.map(_.toInt), Some(1000000))

  test("an unreadable user catalog leaves the shipped one in place"):
    val dir = TestEnv.tempDir("atc-presets")
    Files.writeString(dir.resolve(ModelPresets.FileName), "{ not json")
    assertEquals(ModelPresets.load(dir)(spec(modelId = "glm-5.4")).settings.efforts, Some(List("low", "high", "max")))

  test("specificity ranks concrete model patterns above broad alternations and wildcards"):
    val dir = TestEnv.tempDir("atc-presets-spec")
    Files.writeString(
      dir.resolve(ModelPresets.FileName),
      """[
        |  {"match": {"name": "(?:deepseek-v4\\.1-flash|x)"}, "metadata": {"contextWindow": "64k"}},
        |  {"match": {"name": "deepseek-v4\\.1-flash"}, "metadata": {"contextWindow": "256k"}},
        |  {"match": {"name": "deepseek-.*"}, "metadata": {"contextWindow": "32k"}}
        |]""".stripMargin,
    )
    assertEquals(
      ModelPresets.load(dir)(spec(modelId = "deepseek-v4.1-flash")).settings.contextWindow.map(_.toInt),
      Some(256000),
    )
