package atc

import atc.agent.{ContextManager, TurnOutcome}
import atc.host.FileChange
import atc.llm.TokenUsage
import atc.sandbox.ExecutionResult

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

class JsonReporterSuite extends munit.FunSuite:

  test("headless turns emit startup warnings after start and decline unapproved writes"):
    val cwd = TestEnv.tempDir("atc-json-project")
    val globalDir = TestEnv.tempDir("atc-json-global")
    Files.writeString(
      globalDir.resolve("config.json"),
      """{"providers":{"echo":{"api":"echo","models":{"echo":{}}}},"model":"echo","classifiedModel":"missing"}""",
    )
    val prompt = """run: requestFiles("note.txt", Access.Write, "save") { write("note.txt", "hello") }"""
    val args = Cli.Args(cwd = cwd, prompt = Some(prompt), output = Cli.OutputFormat.Json)
    val buffer = ByteArrayOutputStream()
    val reporter = JsonReporter(PrintStream(buffer, true, UTF_8))
    val exitCode = HeadlessRun(args, reporter, PrintStream(ByteArrayOutputStream()), globalDir)
    val events = buffer.toString(UTF_8).linesIterator.map(ujson.read(_)).toList
    assertEquals(events.head("type").str, "start")
    assert(events.exists(e => e("type").str == "warn" && e("message").str.contains("classifiedModel")))
    assert(!Files.exists(cwd.resolve("note.txt")))
    assert(events.exists(e => e("type").str == "tool_end" && !e("success").bool))
    val result = events.last
    assertEquals(result("type").str, "result")
    assertEquals(result("exitCode").num.toInt, exitCode)
    assert(result("text").str.contains("non-interactive run cannot ask"), result)
    assertEquals(result("usage")("input").num.toInt, 2)

  test("emits well-formed JSONL events covering the full turn lifecycle"):
    val buffer = ByteArrayOutputStream()
    val reporter = JsonReporter(PrintStream(buffer, true, UTF_8))

    reporter.start("0.1.0", "openai/gpt-5", "full", "/work")
    reporter.status("waiting for model")
    reporter.thinkingDelta("checking files")
    reporter.toolStart("println(1)", List("notes" -> "hello"))
    reporter.fileChanged(FileChange("README.md", "updated (+1 -0)", ""))
    reporter.toolEnd(ExecutionResult(true, "1\n"), 42L)
    reporter.assistantDelta("Done ")
    reporter.assistantDelta("now.")
    reporter.assistantNote("web search")
    reporter.info("info note")
    reporter.warn("warn note")
    reporter.error("err note")
    reporter.result(
      TurnOutcome.Finished,
      1.25,
      1,
      TokenUsage(input = 100, output = 25, cacheRead = 40),
      ContextManager.ContextUsage(tokens = 3200, window = Some(128000)),
    )

    val events = buffer.toString(UTF_8).linesIterator.filter(_.nonEmpty).map(ujson.read(_)).toList
    assertEquals(
      events.map(_("type").str),
      List(
        "start",
        "status",
        "thinking",
        "tool_start",
        "file_changed",
        "tool_end",
        "delta",
        "delta",
        "note",
        "info",
        "warn",
        "error",
        "result",
      ),
    )

    val start = events.head
    assertEquals(start("version").str, "0.1.0")
    assertEquals(start("model").str, "openai/gpt-5")
    assertEquals(start("mode").str, "full")

    val toolStart = events(3)
    assertEquals(toolStart("code").str, "println(1)")
    assertEquals(toolStart("texts").arr.map(_.str).toList, List("notes"))

    val fileChanged = events(4)
    assertEquals(fileChanged("path").str, "README.md")
    assertEquals(fileChanged("summary").str, "updated (+1 -0)")

    val result = events.last
    assertEquals(result("outcome").str, "finished")
    assertEquals(result("exitCode").num.toInt, 0)
    assertEquals(result("text").str, "Done now.")
    assertEquals(result("toolCalls").num.toInt, 1)
    assertEquals(result("usage")("cacheRead").num.toLong, 40L)
    assertEquals(result("context")("tokens").num.toLong, 3200L)
    assertEquals(result("context")("window").num.toInt, 128000)

  test("maps every TurnOutcome explicitly to its expected wire name"):
    val expected = List(
      TurnOutcome.Finished -> "finished",
      TurnOutcome.Interrupted -> "interrupted",
      TurnOutcome.Blocked -> "blocked",
      TurnOutcome.LimitReached -> "limitreached",
      TurnOutcome.Failed -> "failed",
    )
    for (outcome, wire) <- expected do
      val buffer = ByteArrayOutputStream()
      val reporter = JsonReporter(PrintStream(buffer, true, UTF_8))
      reporter.result(outcome, 0.1, 0, TokenUsage(), ContextManager.ContextUsage(0, None))
      val ev = ujson.read(buffer.toString(UTF_8).trim)
      assertEquals(ev("outcome").str, wire)
      assertEquals(ev("exitCode").num.toInt, outcome.exitCode)

  test("inserts a paragraph break between multi-round assistant responses in result.text"):
    val buffer = ByteArrayOutputStream()
    val reporter = JsonReporter(PrintStream(buffer, true, UTF_8))
    reporter.assistantDelta("Round one.")
    reporter.assistantEnd()
    reporter.assistantDelta("Round two.")
    reporter.assistantEnd()
    reporter.result(TurnOutcome.Finished, 0.5, 1, TokenUsage(), ContextManager.ContextUsage(0, None))
    val result = buffer.toString(UTF_8).linesIterator.filter(_.nonEmpty).map(ujson.read(_)).toList.last
    assertEquals(result("text").str, "Round one.\n\nRound two.")
