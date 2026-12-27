package atc.protocol

/** Verifies the JSON shape derived on both JVM and Scala Native, which `vscode/src/protocol.ts` relies on. */
class WireSuite extends munit.FunSuite:
  test("each message encodes as a single JSON object tagged by type"):
    assertEquals(ujson.write(Wire.encode(ServerEvent.Info("hi"))), """{"type":"info","message":"hi"}""")
    assertEquals(ujson.write(Wire.encode(ServerEvent.AssistantEnd())), """{"type":"assistant_end"}""")
    assertEquals(ujson.write(Wire.encode(ClientMessage.Cancel())), """{"type":"cancel"}""")

  test("defaulted optional fields are omitted and non-defaulted options encode as null"):
    assertEquals(ujson.write(Wire.encode(ServerEvent.Delta("a"))), """{"type":"delta","text":"a"}""")
    assertEquals(
      ujson.write(Wire.encode(ServerEvent.InputReturned("draft"))),
      """{"type":"input_returned","text":"draft"}""",
    )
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
    val perm = ServerEvent.PermissionRequest("p1", "file", "Read", "why", Nil, saveTarget = None)
    assertEquals(Wire.encode(perm)("saveTarget"), ujson.Null)

  test("server questions retain the original discriminator and response id"):
    import ServerEvent.*
    val questions: List[(String, Question)] = List(
      "permission_request" -> PermissionRequest("p", "file", "Read", "why", Nil, None),
      "skill_request" -> SkillRequest("s", "review", false, "dir", false, "", Nil, Nil),
      "ask_request" -> AskRequest("a", "Why?", Nil, false),
      "continue_request" -> ContinueRequest("c", 1, 2),
      "trust_request" -> TrustRequest("t", "config", "path", false, Nil, Nil),
      "menu_request" -> MenuRequest("m", "Choose", List("one")),
      "confirm_request" -> ConfirmRequest("ok", "Sure?"),
      "input_request" -> InputRequest("i", "Key?", secret = true),
    )
    for (tag, question) <- questions do
      val json = Wire.encode(question)
      assertEquals(json("type").str, tag)
      assertEquals(json("id").str, question.id)
      assertEquals(Wire.decodeEvent(ujson.write(json)), Right(question))

  test("Usage always serializes zero fields on turn_end"):
    val turnEnd = ServerEvent.TurnEnd("finished", "finished", 0, 1.0, 0, Usage(), ContextInfo(0L))
    assertEquals(
      ujson.write(Wire.encode(turnEnd)("usage")),
      """{"input":0,"output":0,"cacheRead":0}""",
    )

  test("events round-trip and ignore unknown fields added by a newer server"):
    val events = List(
      ServerEvent.InputReturned(
        "",
        Some(List(ImageInfo("draft.png", "image/png", 1, 1, 3, "data:image/png;base64,AAAA")))
      ),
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

  test("unknown events and malformed lines return Left without throwing"):
    assert(Wire.decodeEvent("""{"type":"from_the_future"}""").isLeft)
    assert(Wire.decodeEvent("""{"type":"delta"}""").isLeft)
    assert(Wire.decodeEvent("not json").isLeft)
    assert(Wire.decodeEvent("[]").isLeft)
