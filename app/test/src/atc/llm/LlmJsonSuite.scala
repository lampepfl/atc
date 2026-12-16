package atc.llm

/** ujson ↔ plain Java values for the LLM SDKs ([[SdkJson]]): tool schemas out,
  * tool-call inputs back. */
class LlmJsonSuite extends munit.FunSuite:

  private def javaMap(kvs: (String, AnyRef | Null)*): java.util.Map[String, AnyRef | Null] =
    val m = new java.util.LinkedHashMap[String, AnyRef | Null]()
    kvs.foreach((k, v) => m.put(k, v))
    m

  test("integers round-trip without a decimal point; doubles stay doubles"):
    val m = javaMap(
      "n" -> java.lang.Integer.valueOf(5),
      "l" -> java.lang.Long.valueOf(-7L),
      "d" -> java.lang.Double.valueOf(1.5),
      "zero" -> java.lang.Integer.valueOf(0),
    )
    assertEquals(ujson.write(SdkJson.fromJava(m)), """{"n":5,"l":-7,"d":1.5,"zero":0}""")

  test("booleans, null, nested lists and maps survive"):
    val m = javaMap(
      "t" -> java.lang.Boolean.TRUE,
      "nil" -> null,
      "list" -> java.util.List.of(java.lang.Integer.valueOf(1), "two"),
      "obj" -> javaMap("a" -> java.lang.Double.valueOf(2.5)),
    )
    assertEquals(ujson.write(SdkJson.fromJava(m)), """{"t":true,"nil":null,"list":[1,"two"],"obj":{"a":2.5}}""")

  test("an unknown type becomes its toString"):
    val m = javaMap("x" -> new Object() { override def toString = "opaque" })
    assertEquals(ujson.write(SdkJson.fromJava(m)), """{"x":"opaque"}""")

  test("toJava and fromJava round-trip"):
    val v = ujson.read("""{"a":1,"b":[true,null],"c":"s"}""")
    assertEquals(SdkJson.fromJava(SdkJson.toJava(v)), v)

  test("parseObject is lenient: empty or malformed arguments become {}"):
    assertEquals(SdkJson.parseObject("").value.size, 0)
    assertEquals(SdkJson.parseObject("   ").value.size, 0)
    assertEquals(SdkJson.parseObject("{not json").value.size, 0)
    assertEquals(SdkJson.parseObject("[1,2]").value.size, 0)
    assertEquals(SdkJson.parseObject("""{"code":"1 + 1"}""").value("code").str, "1 + 1")

  test("provider fields preserve JSON null and ignore absent or mistyped values"):
    import SdkJson.*
    val json = ujson.read("""{"name":" x ","empty":" ","items":[1],"ok":false,"value":null}""")
    assertEquals(json.strField("name"), Some(" x "))
    assertEquals(json.trimmedField("name"), Some("x"))
    assertEquals(json.trimmedField("empty"), None)
    assertEquals(json.field("value"), Some(ujson.Null))
    assertEquals(json.field("missing"), None)
    assertEquals(json.numField("name"), None)
    assertEquals(json.boolField("ok"), Some(false))
    assertEquals(json.arrField("items"), Some(List(ujson.Num(1))))
    assertEquals(ujson.Null.strField("name"), None)

  test("toJava keeps 2^63 as Double instead of clamping to Long.MaxValue"):
    val big = 9223372036854775808.0 // 2^63, exact in IEEE 754 Double but above Long.MaxValue
    assertEquals(SdkJson.toJava(ujson.Num(big)), java.lang.Double.valueOf(big))
    assertEquals(
      SdkJson.toJava(ujson.Num(Long.MinValue.toDouble)),
      java.lang.Long.valueOf(Long.MinValue),
    )
