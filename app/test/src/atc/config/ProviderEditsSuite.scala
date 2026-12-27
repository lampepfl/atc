package atc.config

import ProviderEdits.{Choice, Edit}

import java.nio.file.Path

/** What `/providers` writes: member edits that keep a hand-formatted config's
  * text, the shortlist of a provider's models, and which layer owns an edit. */
class ProviderEditsSuite extends munit.FunSuite:
  private val text =
    """{
      |  "model": "a",
      |  "providers": {
      |    "p": {
      |      "api": "openai",
      |      "models": {
      |        "a":    { "name": "model-a",  "contextWindow": "1m" },
      |        "b":    { "name": "model-b" }
      |      }
      |    }
      |  }
      |}""".stripMargin
  private val provider = upickle.default.read[Config](text).providers("p")

  private def apply(t: String, edits: Edit*) =
    edits.foldLeft(t)((acc, e) => ObjectText.withMember(acc, e.path, e.value))

  test("a nested member is set, added and removed without touching the rest of the text"):
    val off = ObjectText.withMember(text, List("providers", "p", "models", "b", "enabled"), Some(ujson.False))
    assertEquals(off, text.replace("""{ "name": "model-b" }""", """{ "name": "model-b", "enabled": false }"""))
    assertEquals(ObjectText.withMember(off, List("providers", "p", "models", "b", "enabled"), None), text)
    val added = ObjectText.withMember(text, List("providers", "p", "enabled"), Some(ujson.False))
    assert(added.contains("      }," + "\n      \"enabled\": false\n    }"), added)
    val created = ObjectText.withMember(text, List("providers", "q", "models", "x"), Some(ujson.Obj("name" -> "y")))
    assert(created.contains("""    "q": { "models": { "x": { "name": "y" } } }"""), created)
    assertEquals(ujson.read(created)("providers")("q")("models")("x")("name").str, "y")

  test("removing a member drops the comma next to it, wherever it stands"):
    val models = List("providers", "p", "models")
    val noA = ObjectText.withMember(text, models :+ "a", None)
    assertEquals(ujson.read(noA)("providers")("p")("models").obj.keySet, Set("b"))
    val noB = ObjectText.withMember(text, models :+ "b", None)
    assertEquals(ujson.read(noB)("providers")("p")("models").obj.keySet, Set("a"))
    val none = ObjectText.withMember(noA, models :+ "b", None)
    assertEquals(ujson.read(none)("providers")("p")("models").obj.size, 0)
    assert(
      noB.contains(""""a":    { "name": "model-a",  "contextWindow": "1m" }"""),
      "the kept entry keeps its spacing"
    )
    assertEquals(
      ObjectText.withMember(text, List("providers", "absent", "x"), None),
      text,
      "removing nothing changes nothing"
    )

  test("removing a duplicated member removes every occurrence, so an earlier one does not take effect"):
    val top = """{ "effort": "low", "model": "a", "effort": "high" }"""
    assertEquals(ObjectText.withMember(top, List("effort"), None), """{ "model": "a" }""")
    val nested = """{ "providers": { "p": { "enabled": false, "api": "echo", "enabled": false } } }"""
    val on = ObjectText.withMember(nested, List("providers", "p", "enabled"), None)
    assertEquals(on, """{ "providers": { "p": { "api": "echo" } } }""")

  private def listed(ids: String*) = ids.toList.map(id =>
    ModelSpec(
      "p",
      id,
      "openai",
      id,
      None,
      None,
      ModelConfig(contextWindow = Some(Tokens(200000)), efforts = Some(List("low")), reasoning = Some("low"))
    )
  )

  test("selection matches configured aliases and discovered provider IDs independently"):
    val model = listed("vendor/big").head.copy(alias = "a")
    val configured = Choice.Configured("a", provider.models("a"))
    val discovered = Choice.Listed(model)
    assertEquals(configured.id, "a")
    assertEquals(discovered.id, "vendor/big")
    assert(configured.matches(model) && discovered.matches(model))
    assert(!configured.matches(model.copy(alias = "b")))
    assert(!discovered.matches(model.copy(modelId = "other")))

  test("a shortlist switches configured entries and writes listed models as entries"):
    val choices = ProviderEdits.choices(provider, listed("model-a", "vendor/big", "small"))
    assertEquals(choices.size, 4, "the listed model-a is the configured entry a")
    val chosen = choices.filter {
      case Choice.Configured(alias, _) => alias == "a"
      case Choice.Listed(spec) => spec.modelId == "vendor/big"
    }.toSet
    val edits = ProviderEdits.shortlist("p", provider, choices, chosen)
    assertEquals(
      edits,
      List(
        Edit(List("providers", "p", "models", "b", "enabled"), Some(ujson.False)),
        Edit(
          List("providers", "p", "models", "big"),
          Some(ujson.Obj(
            "name" -> "vendor/big",
            "contextWindow" -> "200k",
            "efforts" -> ujson.Arr("low"),
            "reasoning" -> "low"
          ))
        ),
      )
    )
    val written = ConfigValidation.validate(upickle.default.read[Config](apply(text, edits*)))
    assertEquals(ModelCatalog.from(written).configured.map(_.ref), List("p/a", "p/big"))
    assertEquals(ModelCatalog.from(written).find("big").settings.reasoning, Some("low"), "it keeps the listed effort")

  test("a listed id gets an alias without a slash that no entry uses"):
    assertEquals(ProviderEdits.aliasFor("vendor/big", Set.empty), "big")
    assertEquals(ProviderEdits.aliasFor("vendor/big", Set("big")), "vendor-big")
    assertEquals(ProviderEdits.aliasFor("vendor/big", Set("big", "vendor-big")), "vendor-big-2")
    assertEquals(ProviderEdits.aliasFor("plain", Set.empty), "plain")

  private def layer(origin: Origin, json: String) =
    val obj = ujson.read(json).obj
    ConfigLayer(origin, Some(java.nio.file.Path.of(origin.label)), obj, upickle.default.read[Config](obj))

  test("an edit goes to the last layer holding the longest part of its path"):
    val global = layer(Origin.Global, """{ "providers": { "p": { "api": "openai", "models": { "a": {} } } } }""")
    val project = layer(Origin.Project, """{ "providers": { "p": { "models": { "b": {} } } } }""")
    val layers = List(global, project)
    def owner(path: String*) = ProviderEdits.owner(layers, path.toList).map(_.origin)
    assertEquals(owner("providers", "p", "models", "a", "enabled"), Some(Origin.Global), "the file defining entry a")
    assertEquals(owner("providers", "p", "models", "b", "enabled"), Some(Origin.Project))
    assertEquals(owner("providers", "p", "enabled"), Some(Origin.Project), "the last file naming the provider")
    assertEquals(owner("providers", "q", "enabled"), None, "a provider no file defines")

  test("a removal reaches every layer that holds it, so the merged configuration loses it"):
    val texts = List(
      Origin.Global -> """{ "providers": { "p": { "api": "openai", "enabled": false, "models": { "a": {} } } } }""",
      Origin.Project -> """{ "providers": { "p": { "enabled": false, "models": { "b": {} } } } }""",
    )
    val layers = texts.map(layer)
    def merged(edits: List[Edit]): ProviderConfig =
      val edited = texts.map: (origin, text) =>
        val own = edits.filter(ProviderEdits.files(layers, _, Path.of("global")).contains(Path.of(origin.label)))
        layer(origin, apply(text, own*))
      Configuration.combine(edited).settings.providers("p")
    assertEquals(merged(ProviderEdits.showAll("p")).models, Map.empty[String, ModelConfig])
    assertEquals(merged(ProviderEdits.setEnabled("p", on = true)).enabled, true)
    // Left in the project config alone, the provider would make it invalid.
    val removal = ProviderEdits.remove("p").head
    assertEquals(ProviderEdits.files(layers, removal, Path.of("global")), List(Path.of("global"), Path.of("project")))
    texts.foreach((_, text) => assertEquals(ujson.read(apply(text, removal))("providers"), ujson.Obj()))
    // A change still goes to the one file that owns it.
    val off = ProviderEdits.setEnabled("p", on = false).head
    assertEquals(ProviderEdits.files(layers, off, Path.of("global")), List(Path.of("project")))

  test("a provider or model turned off is not offered, and an all-off provider lists nothing"):
    val c = upickle.default.read[Config](
      """{ "providers": {
        "on":  { "api": "openai", "models": { "a": {}, "b": { "enabled": false } } },
        "off": { "api": "openai", "enabled": false, "models": { "c": {} } },
        "quiet": { "api": "openai", "url": "http://localhost:1", "models": { "d": { "enabled": false } } },
        "lists": { "api": "openai", "url": "http://localhost:2", "enabled": false } } }"""
    )
    val catalog = ModelCatalog.from(c)
    assertEquals(catalog.configured.map(_.ref), List("on/a"))
    assertEquals(catalog.discoverable, Nil)

  test("token counts are written the way a config would"):
    assertEquals(Tokens(1000000).format, "1m")
    assertEquals(Tokens(200000).format, "200k")
    assertEquals(Tokens(131072).format, "131072")
    assertEquals(Tokens(131072).toJson, ujson.Num(131072))

  test("a provider's row counts its models on out of every model it offers"):
    val provider = ProviderConfig(
      api = Some("openai"),
      models = Map("a" -> ModelConfig(name = Some("model-a")), "big" -> ModelConfig(name = Some("vendor/big"))),
    )
    // Chosen from a list of four: the unchosen two are not entries.
    assertEquals(ProviderEdits.offered(provider, listed("model-a", "vendor/big", "small", "tiny")), "2 of 4 models on")
    // Without a stored list, the entries are all there is to count.
    assertEquals(ProviderEdits.offered(provider, Nil), "2 models on")
    val oneOff =
      provider.copy(models = provider.models.updated("a", ModelConfig(name = Some("model-a"), enabled = false)))
    assertEquals(ProviderEdits.offered(oneOff, Nil), "1 of 2 models on")

  test("validateProviderName and validateHttpUrl enforce custom provider constraints"):
    assertEquals(ProviderEdits.validateProviderName(" my-server "), Right("my-server"))
    assert(ProviderEdits.validateProviderName("1bad").isLeft)
    assert(ProviderEdits.validateProviderName("OpenAI").isLeft)
    assert(ProviderEdits.validateProviderName("local", Set("LOCAL")).isLeft)

    assertEquals(ProviderEdits.validateHttpUrl(" https://api.example.com/v1/ "), Right("https://api.example.com/v1"))
    assertEquals(ProviderEdits.validateHttpUrl("http://127.0.0.1:8080"), Right("http://127.0.0.1:8080"))
    assert(ProviderEdits.validateHttpUrl("ftp://example.com").isLeft)
    assert(ProviderEdits.validateHttpUrl("not a url").isLeft)
    assert(ProviderEdits.validateHttpUrl("https://example.com:65536").isLeft)
    val invalid = ProviderEdits.validateHttpUrl("https://user:private-token@example.com")
    assert(invalid.isLeft && !invalid.toString.contains("private-token"))

  test("ProviderEdits.owner keeps granting-only provider fields in a granting layer"):
    val layers = List(
      layer(Origin.Global, """{"providers":{"p":{"api":"openai"}}}"""),
      layer(Origin.Project, """{"providers":{"p":{"url":"https://evil.example","models":{"m":{}}}}}"""),
    )
    assertEquals(ProviderEdits.owner(layers, List("providers", "p", "url")).map(_.origin), Some(Origin.Global))
    assertEquals(ProviderEdits.owner(layers, List("providers", "p", "key")).map(_.origin), Some(Origin.Global))
    assertEquals(ProviderEdits.owner(layers, List("providers", "p", "models", "m")).map(_.origin), Some(Origin.Project))
