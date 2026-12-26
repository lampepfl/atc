package atc.server

import atc.config.{ModelConfig, Tokens}
import atc.server.ProviderChanges.*

class ProviderChangesSuite extends munit.FunSuite:
  private val current = ModelConfig(
    name = Some("vendor/m"),
    displayName = Some("My model"),
    reasoning = Some("low"),
    contextWindow = Some(Tokens(128000)),
    webSearch = Some(true),
    enabled = false,
  )

  private val unchanged: ServerAction.ConfigureModel = ServerAction.ConfigureModel(
    provider = " p ",
    alias = " m ",
    modelId = None,
    displayName = None,
    reasoning = None,
    efforts = None,
    contextWindow = None,
    webSearch = None,
    enabled = None,
  )

  test("omitted settings survive an edit and explicit blanks clear them"):
    def model(cfg: ServerAction.ConfigureModel): ModelConfig =
      val edit = cfg.modelEdit(Some(current)).fold(fail(_), identity)
      assertEquals(edit.path, List("providers", "p", "models", "m"))
      upickle.default.read[ModelConfig](edit.value.get)

    assertEquals(model(unchanged), current)
    val clear: ServerAction.ConfigureModel = unchanged.copy(
      modelId = Some("m"),
      displayName = Some(" "),
      reasoning = Some("default"),
      contextWindow = Some(""),
      webSearch = Some(None),
    )
    assertEquals(model(clear), ModelConfig(enabled = false))

  test("model edits normalize effort lists, accept unconventional names, and reject invalid effort levels"):
    val valid: ServerAction.ConfigureModel =
      unchanged.copy(
        reasoning = Some("persistent"),
        efforts = Some(List(" HIGH ", "low", "high", "Ultra", "persistent", ""))
      )
    val edit = valid.modelEdit(None).fold(fail(_), identity)
    assertEquals(edit.value.get("reasoning").str, "persistent")
    assertEquals(edit.value.get("efforts").arr.map(_.str).toList, List("high", "low", "ultra", "persistent"))
    assert(unchanged.copy(reasoning = Some("bad effort")).modelEdit(None).isLeft)
    assert(unchanged.copy(reasoning = Some("--flag")).modelEdit(None).isLeft)
    assert(unchanged.copy(efforts = Some(List("bad effort"))).modelEdit(None).isLeft)
    assert(unchanged.copy(efforts = Some(List("default"))).modelEdit(None).isLeft)

  test("origins ignore path and default ports but never equate malformed URLs"):
    assert(sameOrigin(None, None))
    assert(sameOrigin(Some("https://EXAMPLE.org/v1"), Some("https://example.org:443/v2")))
    assert(!sameOrigin(Some("http://example.org"), Some("https://example.org")))
    assert(!sameOrigin(Some("https://example.org"), Some("https://example.org:8443")))
    assert(!sameOrigin(Some("invalid"), Some("invalid")))
