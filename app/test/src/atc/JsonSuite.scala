package atc

import atc.lib.Json

/** The agent-facing JSON type: parsing, navigation, errors, rendering. */
class JsonSuite extends munit.FunSuite:

  test("parse and render round-trip, whole numbers without a decimal point"):
    val text = """{"a":1,"b":[true,null,"s"],"c":{"d":1.5,"e":-2e3},"f":"q\"\\\n\u00e9"}"""
    val j = Json.parse(text)
    assertEquals(j("a").int, 1)
    assertEquals(j("b")(0).bool, true)
    assert(j("b")(1).isNull)
    assertEquals(j("b")(2).str, "s")
    assertEquals(j("c")("d").num, 1.5)
    assertEquals(j("c")("e").num, -2000.0)
    assertEquals(j("f").str, "q\"\\\n\u00e9")
    assertEquals(
      j.render,
      """{"a":1,"b":[true,null,"s"],"c":{"d":1.5,"e":-2000},"f":"q\"\\\né"}"""
    ) // only controls are escaped
    assertEquals(Json.parse(j.render), j)
    assertEquals(j.toString, j.render)

  test("nesting is bounded so bad input throws the documented exception, not a stack overflow"):
    assertEquals(Json.parse("[" * 500 + "]" * 500).render, "[" * 500 + "]" * 500)
    intercept[IllegalArgumentException](Json.parse("[" * 600 + "]" * 600))
    val deep = (1 to 600).foldLeft(Json.Null: Json)((inner, _) => Json.Arr(List(inner)))
    intercept[IllegalArgumentException](deep.render)

  test("missing keys and indices give Null so chains are safe; leaf readers throw on the wrong kind"):
    val j = Json.parse("""{"a": {"b": [10, 20]}}""")
    assert(j("x")("y")(3).isNull)
    assertEquals(j("a")("b")(1).int, 20)
    assert(j("a")("b")(2).isNull)
    val e = intercept[IllegalArgumentException](j("a").str)
    assert(e.getMessage.nn.contains("expected a string, got an object"), e.getMessage)
    intercept[IllegalArgumentException](j("a")("b")(0).bool)
    intercept[IllegalArgumentException](Json.Num(1.5).int)
    assertEquals(Json.Num(3.0).int, 3)
    assertEquals(Json.Num(Int.MinValue.toDouble).int, Int.MinValue)
    assertEquals(Json.Num(Int.MaxValue.toDouble).int, Int.MaxValue)
    assertEquals(j("a").keys, List("b"))
    assertEquals(j.keys, List("a"))
    assertEquals(Json.Str("x").keys, Nil)

  test("updated/removed edit objects in place, preserving field order"):
    val j = Json.parse("""{"name":"x","version":"1.0.0","deps":{}}""")
    assertEquals(j.updated("version", Json.Str("2.0.0")).render, """{"name":"x","version":"2.0.0","deps":{}}""")
    assertEquals(j.updated("new", Json.Bool(true)).keys, List("name", "version", "deps", "new"))
    assertEquals(j.removed("deps").render, """{"name":"x","version":"1.0.0"}""")
    intercept[IllegalArgumentException](Json.Arr(Nil).updated("k", Json.Null))
    assertEquals(Json.obj("a" -> Json.arr(Json.Num(1), Json.Null)).render, """{"a":[1,null]}""")

  test("pretty prints with two-space indentation"):
    val j = Json.parse("""{"a":[1,{"b":"c"}],"d":{},"e":[]}""")
    assertEquals(
      j.pretty,
      """{
        |  "a": [
        |    1,
        |    {
        |      "b": "c"
        |    }
        |  ],
        |  "d": {},
        |  "e": []
        |}""".stripMargin,
    )

  test("bad input throws with the offset; a trailing comma is tolerated"):
    val e = intercept[IllegalArgumentException](Json.parse("""{"a": 1,, "b": 2}"""))
    assert(e.getMessage.nn.contains("offset 8"), e.getMessage)
    intercept[IllegalArgumentException](Json.parse("""{"a": 1} trailing"""))
    intercept[IllegalArgumentException](Json.parse("""[1, 2"""))
    intercept[IllegalArgumentException](Json.parse("""{"a" 1}"""))
    intercept[IllegalArgumentException](Json.parse(""))
    assertEquals(Json.parse("""[1, 2, ]""").arr.length, 2)
    assertEquals(Json.parse("""{"a": 1, }""").keys, List("a"))

  test("numbers and strings otherwise follow JSON syntax"):
    for bad <- List("01", "-01", "1.", "-.1", "1e", "1e+", "1e400") do
      val e = intercept[IllegalArgumentException](Json.parse(bad))
      assert(e.getMessage.nn.contains("invalid JSON"), s"$bad: ${e.getMessage}")
    for bad <- List("\"raw\nnewline\"", "\"tab\tcharacter\"", "\"bell\u0007\"") do
      intercept[IllegalArgumentException](Json.parse(bad))
    assertEquals(Json.parse("-0.25e+2").num, -25.0)
    assertEquals(Json.parse("\"escaped\\nnewline\"").str, "escaped\nnewline")

  test("Unicode escapes require exactly four ASCII hexadecimal digits"):
    for hex <- List("+123", "-123", "１２３４", "12xz") do
      intercept[IllegalArgumentException](Json.parse("\"\\u" + hex + "\""))
    assertEquals(Json.parse("\"\\u00aF\"").str, "¯")

  test("control characters and non-finite numbers render as valid JSON"):
    assertEquals(Json.Str("tab\t bell\u0007").render, "\"tab\\t bell\\u0007\"")
    assertEquals(Json.Num(Double.NaN).render, "null")
    assertEquals(Json.Num(1e20).render, "1.0E20")
    assertEquals(Json.Num(-0.5).render, "-0.5")

  test("duplicate object keys return the last value on lookup and deduplicate on update"):
    val dup = Json.parse("""{"a":1,"b":2,"a":3}""")
    assertEquals(dup("a").int, 3)
    assertEquals(dup.updated("a", Json.Num(4)).render, """{"b":2,"a":4}""")

  test("renderPrefix matches full compact rendering prefix and bounds large inputs"):
    val huge = Json.Arr(List.fill(10_000)(Json.Str("abcdefghij")))
    val prefix = atc.lib.JsonCodec.renderPrefix(huge, 120)
    assertEquals(prefix.length, 120)
    assert(prefix.startsWith("[\"abcdefghij\",\"abcdefghij\","), prefix)
    val err = intercept[IllegalArgumentException](huge.str)
    assert(err.getMessage.nn.contains(prefix), err.getMessage)
    assertEquals(atc.lib.JsonCodec.renderPrefix(Json.Str("hi\nthere"), 5), "\"hi\\n")
    assertEquals(atc.lib.JsonCodec.renderPrefix(Json.Null, 120), "null")
    assertEquals(atc.lib.JsonCodec.renderPrefix(Json.Null, 0), "")

  test("negative array index returns Null and unescaped/escaped strings parse identically"):
    val arr = Json.parse("""["plain","with\"escape\\n\u0041"]""")
    assert(arr(-1).isNull)
    assertEquals(arr(0).str, "plain")
    assertEquals(arr(1).str, "with\"escape\\nA")
    assert(arr(2).isNull)
