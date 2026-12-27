package atc.agent

import ContextManager.ModelContext
import atc.llm.{Msg, NativeTurn, ToolCall, ToolResult}

class ContextManagerSuite extends munit.FunSuite:
  test("context cuts retain task constraints alongside the latest request"):
    val manager = ContextManager()
    val model = ModelContext("m", "p", "m", Some(1000))
    val history = List(Msg.User("original goal"), Msg.Assistant("x" * 6000, Nil, None), Msg.User("continue"))
    val notes = "Goal: finish the change. Constraint: preserve the public API. Remaining: run tests."
    val result = manager.prepare(10, history, model, notes)
    assertEquals(result.history.size, 1)
    val text = result.history.head.asInstanceOf[Msg.User].text
    assert(text.contains(notes), text)
    assert(text.endsWith("continue"), text)
  private def user(text: String): Msg = Msg.User(text)
  private def assistant(text: String): Msg = Msg.Assistant(text, Nil, None)

  test("token estimation preserves message framing and model-native replay semantics"):
    assertEquals(ContextManager.estimateTokens(""), 0L)
    assertEquals(ContextManager.estimateTokens("a"), 1L)
    assertEquals(ContextManager.estimateTokens("abcd"), 1L)
    assertEquals(ContextManager.estimateTokens("abcde"), 2L)
    assertEquals(ContextManager.estimateTokens(user("abcd")), 5L)
    assertEquals(ContextManager.estimateTokens(Msg.Continuation("abcd")), 5L)
    assertEquals(
      ContextManager.estimateTokens(Msg.ToolResults(List(ToolResult("id", "abcd", isError = false)))),
      17L,
    )
    val call = ToolCall("id", "run_scala", "abcd")
    assertEquals(ContextManager.estimateTokens(Msg.Assistant("abcd", List(call), None)), 18L)

    val native = NativeTurn("anthropic", "anthropic/sonnet", "x" * 400)
    val message = Msg.Assistant("abcd", Nil, Some(native))
    assertEquals(ContextManager.estimateTokens(message), 104L)
    assertEquals(ContextManager.estimateTokens(message, "anthropic", "anthropic/sonnet"), 104L)
    assertEquals(ContextManager.estimateTokens(message, "openai", "openai/gpt"), 5L)

  test("fitToContext drops only whole exchanges and keeps the last real user message"):
    val history = List(
      user("q1"),
      assistant("a1"),
      Msg.ToolResults(List(ToolResult("id", "r1", isError = false))),
      Msg.Continuation("continue"),
      user("q2"),
      assistant("a2"),
    )
    val tenEach: Msg => Long = _ => 10L
    assertEquals(ContextManager.fitToContext(history, 60, tenEach), (history, 0))
    assertEquals(ContextManager.fitToContext(history, 35, tenEach), (history.drop(4), 4))
    assertEquals(ContextManager.fitToContext(history, 1, tenEach), (history.drop(4), 4))
    val withoutUser = List(assistant("a"), Msg.Continuation("continue"))
    assertEquals(ContextManager.fitToContext(withoutUser, 0, tenEach), (withoutUser, 0))
    assertEquals(ContextManager.fitToContext(Nil, 0, tenEach), (Nil, 0))
    // Only as many leading exchanges are dropped as the budget needs.
    val three = List(user("q1"), assistant("a1"), user("q2"), assistant("a2"), user("q3"), assistant("a3"))
    assertEquals(ContextManager.fitToContext(three, 45, tenEach), (three.drop(2), 2))
    assertEquals(ContextManager.fitToContext(three, 1, tenEach), (three.drop(4), 4))

  test("prepare leaves an unbounded model unchanged and reports its estimate"):
    val manager = ContextManager()
    val model = ModelContext("m", "p", "p/m")
    val history = List(user("abcd"), assistant("abcdefgh"))
    val prepared = manager.prepare(10, history, model, fail("a request that fits needs no retention snapshot"))
    assertEquals(prepared.history, history)
    assertEquals(prepared.estimatedInput, 21L)
    assertEquals(prepared.warnings, Nil)
    assertEquals(manager.contextUsage(10, history, model), ContextManager.ContextUsage(21, None))

  test("prepare drops old exchanges, inserts a cumulative notice and returns the warning"):
    val manager = ContextManager()
    val model = ModelContext("small", "p", "p/small", contextWindow = Some(400))
    val history = List(user("q1"), assistant("x" * 1600), user("q2"), assistant("done"))

    val first = manager.prepare(0, history, model, "")
    assertEquals(first.history.tail, history.drop(3))
    assertEquals(
      first.history.head,
      Msg.User(s"${AgentMessages.contextCutNotice(2)}\n\nq2"),
    )
    assertEquals(first.warnings, List(AgentMessages.contextDroppedWarning("small", 400, 2)))

    // A later cut reports the conversation-wide total, not merely this round's count.
    val second = manager.prepare(0, history, model, "")
    assertEquals(second.history.head, Msg.User(s"${AgentMessages.contextCutNotice(4)}\n\nq2"))

  test("a cut leaves room below the budget, so the next rounds keep the same prefix"):
    val manager = ContextManager()
    // 1000 tokens of window, 875 of them for the request: five exchanges of about 180 tokens.
    val model = ModelContext("m", "p", "p/m", contextWindow = Some(1000))
    val exchanges = (1 to 5).toList.flatMap(i => List(user(s"q$i"), assistant("x" * 700)))
    val cut = manager.prepare(0, exchanges, model, "")
    assertEquals(cut.history.tail, exchanges.drop(5), "down to three quarters of the budget, not just under it")
    val next = cut.history ++ List(user("q6"), assistant("x" * 700))
    assertEquals(manager.prepare(0, next, model, "").history, next)

  test("an unavoidable overflow warns at most once per user turn"):
    val manager = ContextManager()
    val model = ModelContext(
      "tiny",
      "p",
      "p/tiny",
      contextWindow = Some(1000),
      maxOutputTokens = Some(600),
    )
    val expected = AgentMessages.contextOverflowWarning(
      "tiny",
      1000,
      AgentMessages.ContextOverflowCause.FixedPrompt,
      500,
      400,
      600,
      Some(600),
    )
    assertEquals(manager.prepare(500, Nil, model, "").warnings, List(expected))
    assertEquals(manager.prepare(500, Nil, model, "").warnings, Nil)
    manager.beginTurn()
    assertEquals(manager.prepare(500, Nil, model, "").warnings, List(expected))

  test("calibration follows provider counts, clamps extremes, and resets for a model change"):
    val manager = ContextManager()
    val model = ModelContext("m", "p", "p/m")
    val history = List(user("abcd"))
    assertEquals(manager.contextUsage(5, history, model).tokens, 10L)

    manager.calibrate(inputTokens = ContextManager.CalibrationMinTokens - 1, estimatedInput = 10)
    assertEquals(manager.calibration, 1.0)
    manager.calibrate(inputTokens = 400, estimatedInput = 100)
    assertEquals(manager.calibration, 4.0)
    assertEquals(manager.contextUsage(5, history, model).tokens, 40L)

    manager.modelChanged()
    assertEquals(manager.calibration, 1.0)
    assertEquals(manager.contextUsage(5, history, model).tokens, 10L)
    manager.calibrate(inputTokens = 10_000, estimatedInput = 100)
    assertEquals(manager.calibration, 8.0)
    manager.calibrate(inputTokens = 200, estimatedInput = 10_000)
    assertEquals(manager.calibration, 0.25)

    manager.reset()
    assertEquals(manager.calibration, 1.0)

  test("compaction keeps the largest recent suffix within its token budget"):
    val first = List(user("old"), assistant("x" * 4000))
    val second = List(user("middle"), assistant("y" * 400))
    val last = List(user("latest"), assistant("z" * 40))
    val history = first ++ second ++ last
    val recent = second ++ last
    val budget = recent.map(ContextManager.estimateTokens).sum
    assertEquals(ContextManager.splitForCompaction(history, budget), (first, recent))
    assertEquals(ContextManager.splitForCompaction(history, budget - 1), (first ++ second, last))
    assertEquals(ContextManager.splitForCompaction(history, 0), (history, Nil))
    assertEquals(ContextManager.splitForCompaction(history, 100000), (Nil, history))
    assertEquals(ContextManager.splitForCompaction(Nil, 10), (Nil, Nil))

  test("compaction never splits tool exchanges or continuations to meet a retention budget"):
    val older = List(user("old"), assistant("done"))
    val recent = List(
      user("current"),
      Msg.Assistant("run", List(ToolCall("call", "run_scala", "{}")), None),
      Msg.ToolResults(List(ToolResult("call", "result", false))),
      assistant("partial"),
      Msg.Continuation("continue"),
      assistant("finished"),
    )
    val budget = recent.map(ContextManager.estimateTokens).sum
    assertEquals(ContextManager.splitForCompaction(older ++ recent, budget), (older, recent))
    assertEquals(ContextManager.splitForCompaction(older ++ recent, budget - 1), (older ++ recent, Nil))

  test(
    "contextBreakdown splits fixed prompt overhead from history, counts monitor messages, and reports output reserve"
  ):
    val manager = ContextManager()
    val model = ModelContext("m", "p", "p/m", contextWindow = Some(100000), maxOutputTokens = Some(8192))
    val history = List(user("abcd"), Msg.Monitor("abcdefgh"), assistant("done"))
    val breakdown = manager.contextBreakdown(fixedTokens = 500, history = history, model = model)
    assertEquals(breakdown.fixedTokens, 500L)
    assertEquals(breakdown.historyTokens, breakdown.tokens - breakdown.fixedTokens)
    assertEquals(breakdown.window, Some(100000))
    assertEquals(breakdown.outputReserve, Some(12500L))
    val largerOutput = model.copy(maxOutputTokens = Some(20000))
    assertEquals(manager.contextBreakdown(500, history, largerOutput).outputReserve, Some(20000L))
    assertEquals(ContextManager.estimateTokens(Msg.Monitor("abcdefgh")), 6L)

  test("context estimation accounts for images and context cuts preserve images on retained head messages"):
    val img = atc.llm.ImageInput("image/png", "AAAA", label = "ui.png", width = 1500, height = 1000, byteSize = 3)
    assertEquals(img.estimatedTokens, 1600L) // (1500*1000)/750 = 2000 -> clamped to 1600
    val msgWithImg = Msg.User("look", List(img))
    assertEquals(ContextManager.estimateTokens(msgWithImg), ContextManager.estimateTokens(Msg.User("look")) + 1600L)
    val toolWithImg = Msg.ToolResults(List(ToolResult("c1", "ok", isError = false, images = List(img))))
    assertEquals(
      ContextManager.estimateTokens(toolWithImg),
      ContextManager.estimateTokens(Msg.ToolResults(List(ToolResult("c1", "ok", isError = false)))) + 1600L,
    )

    val manager = ContextManager()
    val model = ModelContext("m", "p", "p/m", contextWindow = Some(3000))
    val history = List(
      Msg.User("old"),
      assistant("x" * 12000),
      msgWithImg,
    )
    val prepared = manager.prepare(fixedTokens = 100, history = history, model = model, retained = "")
    prepared.history.head match
      case Msg.User(text, images) =>
        assert(text.contains("dropped"), text)
        assertEquals(images, List(img))
      case other => fail(s"expected Msg.User, got $other")

  test("compactionBudget, transcriptFits, and shouldAutoCompact enforce output reserve and retry threshold"):
    val manager = ContextManager()
    val model = ModelContext("m", "p", "p/m", contextWindow = Some(10000), maxOutputTokens = Some(2000))
    // Input allowance = 10000 - 2000 = 8000; usable history = 8000 - 1000 = 7000; 20% = 1400.
    assertEquals(manager.compactionBudget(fixedTokens = 1000, model = model, keepRatio = 0.2), 1400L)
    assertEquals(
      manager.compactionBudget(fixedTokens = 1000, model = model.copy(contextWindow = None), keepRatio = 0.2),
      0L,
    )

    assert(manager.transcriptFits(promptTokens = 500, transcriptTokens = 7500, model = model).isRight)
    val overflow = manager.transcriptFits(promptTokens = 500, transcriptTokens = 7501, model = model)
    assert(overflow.isLeft)
    assert(overflow.left.exists(_.contains("input allowance")))

    // Threshold 0.9 exceeds allowance (8000/10000 = 0.8), so min(9000, 8000) = 8000 triggers.
    val full = ContextManager.ContextUsage(8000, Some(10000))
    val under = ContextManager.ContextUsage(7999, Some(10000))
    assert(manager.shouldAutoCompact(full, model, threshold = 0.9, retryAt = 0))
    assert(!manager.shouldAutoCompact(under, model, threshold = 0.9, retryAt = 0))
    assert(!manager.shouldAutoCompact(full, model, threshold = 0.9, retryAt = 8001))
    assert(!manager.shouldAutoCompact(full, model, threshold = 0.0, retryAt = 0))
