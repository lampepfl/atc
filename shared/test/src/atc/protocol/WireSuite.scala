package atc.protocol

/** The JSON both compilers derive for the protocol, which `vscode/src/protocol.ts` relies on. */
class WireSuite extends munit.FunSuite:
  test("a message is one object whose type names it"):
    assertEquals(ujson.write(Wire.encode(ServerEvent.Info("hi"))), """{"type":"info","message":"hi"}""")
    assertEquals(ujson.write(Wire.encode(ServerEvent.AssistantEnd())), """{"type":"assistant_end"}""")
    assertEquals(ujson.write(Wire.encode(ClientMessage.Cancel())), """{"type":"cancel"}""")

  test("an absent optional field is left out, and a nullable one is written as null"):
    assertEquals(ujson.write(Wire.encode(ServerEvent.Delta("a"))), """{"type":"delta","text":"a"}""")
    assertEquals(
      ujson.write(Wire.encode(ServerEvent.Delta("a", Some(12L)))),
      """{"type":"delta","text":"a","tokensPerSecond":12}""",
    )
    assertEquals(ujson.write(Wire.encode(ServerEvent.Suggestion(None))), """{"type":"suggestion","text":null}""")
    assertEquals(
      ujson.write(Wire.encode(ServerEvent.Success("ok"))),
      """{"type":"success","message":"ok"}""",
    )
    val skipped = ClientMessage.MenuResponse("req-1", None)
    assertEquals(ujson.write(Wire.encode(skipped)), """{"type":"menu_response","id":"req-1","selected":null}""")

  test("events read back, and fields a newer server adds are ignored"):
    val events = List(
      ServerEvent.TurnEnd("finished", "finished", 0, 1.5, 2, Usage(10, 20, 5), ContextInfo(100L, Some(1000))),
      ServerEvent.ToolStart(3, "run_scala", "\"é\u0000\"", List(ToolText("t", 2, Some("ab")))),
      ServerEvent.ToolEnd(3, success = false, 12L, "out", error = Some("boom")),
      ServerEvent.MenuRequest("req-1", "Pick", List("a", "b"), initial = 1),
      ServerEvent.TrustRequest("req-2", "w", "p", changed = true, List(List(DiffSpan("added", "+ x"))), Nil),
    )
    for event <- events do
      val json = Wire.encode(event)
      json("addedLater") = ujson.Obj("x" -> 1)
      assertEquals(Wire.decodeEvent(ujson.write(json)), Right(event))

  test("unknown events and broken lines are reported, not thrown"):
    assert(Wire.decodeEvent("""{"type":"from_the_future"}""").isLeft)
    assert(Wire.decodeEvent("""{"type":"delta"}""").isLeft)
    assert(Wire.decodeEvent("not json").isLeft)
    assert(Wire.decodeEvent("[]").isLeft)
