package atc.llm

import LocalServer.withServer
import atc.agent.{Agent, AgentEnvironment, AgentMessages, RecordingUI, ToolRunner, TurnOutcome}
import atc.config.{Config, ModelConfig, ModelSpec, ProviderConfig, ReasoningStyle}
import atc.perms.{Decision, Policy}

import java.util.concurrent.atomic.AtomicInteger

class ProviderRequestSuite extends munit.FunSuite:
  private val answer =
    """{"id":"one","object":"chat.completion","created":1,"model":"test","choices":[{"index":0,"message":{"role":"assistant","content":"done"},"finish_reason":"stop"}],"usage":{"prompt_tokens":42,"completion_tokens":2,"total_tokens":44}}"""

  private val streamedDone =
    List(
      """{"id":"one","object":"chat.completion.chunk","created":1,"model":"m","choices":[{"index":0,"delta":{"role":"assistant","content":"done"},"finish_reason":"stop"}]}""",
      "[DONE]",
    ).map(frame => s"data: $frame\n\n").mkString

  /** Web search goes only with a request that offers tools. */
  private val someTool = List(ToolSpec("run_scala", "Run Scala.", """{"type":"object","properties":{}}"""))

  private def withModel(response: ujson.Value => (String, String))(test: (ChatModel, () => ujson.Value) => Unit): Unit =
    withModel(None)(response)(test)

  private def withModel(style: Option[ReasoningStyle])(response: ujson.Value => (String, String))(
    test: (ChatModel, () => ujson.Value) => Unit
  ): Unit =
    withServer { request =>
      val (contentType, body) = response(request.json)
      (200, contentType, body)
    } { (url, requests) =>
      val model = ChatModel.create(ModelSpec(
        "test",
        "test",
        "openai",
        "test",
        Some(url),
        Some("test"),
        ModelConfig(maxTokens = Some(1234), temperature = Some(0.25)),
        reasoningStyle = style,
      ))
      try test(model, () => requests().last.json)
      finally model.close()
    }

  test("chat streams request usage and return it for cost and context accounting"):
    withModel { request =>
      val event =
        """{"id":"one","object":"chat.completion.chunk","created":1,"model":"test","choices":[{"index":0,"delta":{"role":"assistant","content":"done"},"finish_reason":"stop"}]}"""
      val usage =
        """{"id":"one","object":"chat.completion.chunk","created":1,"model":"test","choices":[],"usage":{"prompt_tokens":42,"completion_tokens":2,"total_tokens":44}}"""
      val includeUsage = request.obj.get("stream_options").exists(_.obj.get("include_usage").contains(ujson.Bool(true)))
      val frames = List(event) ++ Option.when(includeUsage)(usage) :+ "[DONE]"
      "text/event-stream" -> frames.map(frame => s"data: $frame\n\n").mkString
    } { (model, request) =>
      val completion =
        model.complete("test", List(Msg.User("hello")), Nil, StreamSink(_ => ()), () => false)
      assertEquals(completion.text, "done")
      assertEquals(completion.usage, TokenUsage(42, 2))
      assertEquals(request()("max_completion_tokens").num, 1234.0)
    }

  test("auxiliary chat calls honor configured output and sampling settings"):
    withModel(_ => "application/json" -> answer): (model, request) =>
      for thinking <- List(false, true) do
        assertEquals(model.simple(None, "hello", thinking).text, "done")
        assertEquals(request()("max_completion_tokens").num, 1234.0)
        assertEquals(request()("temperature").num, 0.25)
        assert(!request().obj.contains("stream_options"))

  test("Responses keeps token counts when cache details are omitted"):
    for cached <- List(None, Some(17)) do
      val usage = ujson.Obj("input_tokens" -> 42, "output_tokens" -> 2, "total_tokens" -> 44)
      cached.foreach(n => usage("input_tokens_details") = ujson.Obj("cached_tokens" -> n))
      val reply = ujson.Obj("status" -> "completed", "output" -> ujson.Arr(), "usage" -> usage)
      withServer(_ => (200, "application/json", ujson.write(reply))): (url, _) =>
        val model = ChatModel.create(endpoint("openai-responses", url).copy(alias = "m", modelId = "m"))
        try assertEquals(model.simple(None, "hi").usage, TokenUsage(42, 2, cached.getOrElse(0).toLong))
        finally model.close()

  private def chunk(delta: ujson.Obj, finish: ujson.Value = ujson.Null): String = ujson.write(ujson.Obj(
    "id" -> "one",
    "object" -> "chat.completion.chunk",
    "created" -> 1,
    "model" -> "test",
    "choices" -> ujson.Arr(ujson.Obj("index" -> 0, "delta" -> delta, "finish_reason" -> finish)),
  ))

  private def events(chunks: String*): (String, String) =
    "text/event-stream" -> chunks.map(value => s"data: $value\n\n").mkString

  test("reasoning in a mixed chunk precedes answer text and empty deltas stay invisible"):
    withModel(_ =>
      events(
        chunk(ujson.Obj("role" -> "assistant", "reasoning_content" -> "First thought", "content" -> "")),
        chunk(ujson.Obj("reasoning_content" -> "last thought", "content" -> "Yes,")),
        chunk(ujson.Obj("reasoning_content" -> "", "content" -> " it works.")),
        chunk(ujson.Obj(), ujson.Str("stop")),
        "[DONE]",
      )
    ) { (model, _) =>
      val shown = collection.mutable.ListBuffer[(String, String)]()
      val sink = StreamSink(text => shown += "answer" -> text, onThinking = text => shown += "thinking" -> text)
      val result = model.complete("test", List(Msg.User("hello")), Nil, sink, () => false)
      assertEquals(result.text, "Yes, it works.")
      assertEquals(
        shown.toList,
        List(
          "thinking" -> "First thought",
          "thinking" -> "last thought",
          "answer" -> "Yes,",
          "answer" -> " it works."
        )
      )
    }

  test("empty primary reasoning falls back to the alternate field without duplicating reasoning"):
    withModel(_ =>
      events(
        chunk(ujson.Obj("reasoning_content" -> "", "reasoning" -> "thought")),
        chunk(ujson.Obj("reasoning_content" -> "next", "reasoning" -> "next")),
        chunk(ujson.Obj("content" -> "done"), ujson.Str("stop")),
        "[DONE]",
      )
    ) { (model, _) =>
      val thoughts = StringBuilder()
      model.complete(
        "test",
        List(Msg.User("hello")),
        Nil,
        StreamSink(_ => (), onThinking = thoughts.append(_)),
        () => false
      )
      assertEquals(thoughts.toString, "thoughtnext")
    }

  for ending <- List("", "data: [DONE]\n\n") do
    test(s"missing finish marker preserves text and resumes safely (done=${ending.nonEmpty})"):
      val requests = AtomicInteger()
      withModel { _ =>
        if requests.incrementAndGet() == 1 then
          val first = events(chunk(ujson.Obj("role" -> "assistant", "content" -> "Partial answer")))
          first._1 -> (first._2 + ending)
        else events(chunk(ujson.Obj("content" -> "Finished answer"), ujson.Str("stop")), "[DONE]")
      } { (model, request) =>
        val ui = RecordingUI()
        val agent = Agent(
          Config(),
          AgentEnvironment("/test", "test"),
          Policy(Nil, Nil, Nil, _ => Decision.Deny),
          ui,
          model,
          None,
          None
        )
        val runner = new ToolRunner:
          val tools = Nil
          def run(call: ToolCall): ToolResult = fail("An incomplete stream must not execute tools")
        assertEquals(agent.runTurn(runner, "hello", () => false), TurnOutcome.Finished)
        assertEquals(requests.get, 2)
        assert(agent.history.contains(Msg.Assistant("Partial answer", Nil, None)))
        assert(agent.history.contains(Msg.Continuation(AgentMessages.truncationContinuation)))
        assertEquals(request()("messages").arr.last("content").str, AgentMessages.truncationContinuation)
        assert(ui.warnings.exists(_.contains("finish marker")))
      }

  test("tool calls streamed whole without an index, as Gemini sends them, are kept apart"):
    def call(id: String, code: String) = ujson.Obj(
      "id" -> id,
      "type" -> "function",
      "function" -> ujson.Obj("name" -> "run_scala", "arguments" -> ujson.write(ujson.Obj("code" -> code))),
    )
    withModel(_ =>
      events(
        chunk(ujson.Obj("role" -> "assistant", "tool_calls" -> ujson.Arr(call("a", "1 + 1")))),
        chunk(ujson.Obj("tool_calls" -> ujson.Arr(call("b", "2 + 2"))), ujson.Str("tool_calls")),
        "[DONE]",
      )
    ): (model, _) =>
      val result = model.complete("test", List(Msg.User("hello")), Nil, StreamSink(_ => ()), () => false)
      assertEquals(
        result.toolCalls.map(c => (c.id, c.name, ujson.read(c.arguments))),
        List(
          ("a", "run_scala", ujson.Obj("code" -> "1 + 1")),
          ("b", "run_scala", ujson.Obj("code" -> "2 + 2")),
        )
      )

  test("a Gemini tool call is sent back without null text and with its thought signature"):
    val signature = ujson.Obj("google" -> ujson.Obj("thought_signature" -> "sig"))
    val call = ujson.Obj(
      "id" -> "a",
      "type" -> "function",
      "function" -> ujson.Obj("name" -> "run_scala", "arguments" -> "{\"code\":\"6 * 7\"}"),
      "extra_content" -> signature,
    )
    withModel(request =>
      if request("messages").arr.exists(_("role").str == "tool") then
        events(chunk(ujson.Obj("role" -> "assistant", "content" -> "42"), ujson.Str("stop")), "[DONE]")
      else
        events(
          chunk(ujson.Obj("role" -> "assistant", "tool_calls" -> ujson.Arr(call)), ujson.Str("tool_calls")),
          "[DONE]"
        )
    ): (model, request) =>
      val sink = StreamSink(_ => ())
      val first = model.complete("test", List(Msg.User("hello")), Nil, sink, () => false)
      val history = List(
        Msg.User("hello"),
        Msg.Assistant(first.text, first.toolCalls, first.native),
        Msg.ToolResults(List(ToolResult("a", "42", isError = false))),
      )
      assertEquals(model.complete("test", history, Nil, sink, () => false).text, "42")
      val replayed = request()("messages").arr.find(_("role").str == "assistant").get
      assert(!replayed.obj.contains("content"), replayed)
      assert(!replayed.obj.contains("refusal"), replayed)
      assertEquals(replayed("tool_calls")(0)("extra_content"), signature)

  test("a reasoning style replaces reasoning_effort, and its tagged reasoning streams as thinking"):
    val style = ReasoningStyle(
      request = Some(ujson.Obj("extra_body" -> ujson.Obj("level" -> ReasoningStyle.Effort, "thoughts" -> true))),
      requestOff = Some(ujson.Obj("extra_body" -> ujson.Obj("level" -> "low"))),
      tags = Some(List("<thought>", "</thought>")),
    )
    withModel(Some(style))(request =>
      if request.obj.contains("stream") then
        events(
          chunk(ujson.Obj("role" -> "assistant", "content" -> "<thought>Plan")),
          chunk(ujson.Obj("content" -> " it.</thought>The answer")),
          chunk(ujson.Obj("content" -> " is 42."), ujson.Str("stop")),
          "[DONE]",
        )
      else "application/json" -> answer
    ): (model, request) =>
      model.effort = Some("high")
      val shown = collection.mutable.ListBuffer[(String, String)]()
      val sink = StreamSink(text => shown += "answer" -> text, onThinking = text => shown += "thinking" -> text)
      val result = model.complete("test", List(Msg.User("hello")), Nil, sink, () => false)
      assert(!request().obj.contains("reasoning_effort"), request())
      assertEquals(request()("extra_body"), ujson.Obj("level" -> "high", "thoughts" -> true))
      assertEquals(
        shown.toList,
        List("thinking" -> "Plan", "thinking" -> " it.", "answer" -> "The answer", "answer" -> " is 42.")
      )
      assertEquals(result.text, "The answer is 42.")
      model.complete(
        "test",
        List(Msg.User("hello"), Msg.Assistant(result.text, Nil, result.native), Msg.User("again")),
        Nil,
        sink,
        () => false
      )
      assertEquals(request()("messages").arr.find(_("role").str == "assistant").get("content").str, "The answer is 42.")
      model.simple(None, "guess", thinking = false)
      assertEquals(request()("extra_body"), ujson.Obj("level" -> "low"))
      assert(!request().obj.contains("reasoning_effort"), request())

  test("a cut-off tool call is discarded even when its arguments are valid JSON"):
    val calls = ujson.Arr(ujson.Obj(
      "index" -> 0,
      "id" -> "call-one",
      "type" -> "function",
      "function" -> ujson.Obj("name" -> "run_scala", "arguments" -> "{\"code\":\"println(1)\"}")
    ))
    withModel(_ => events(chunk(ujson.Obj("role" -> "assistant", "tool_calls" -> calls)), "[DONE]")): (model, _) =>
      val result = model.complete("test", List(Msg.User("hello")), Nil, StreamSink(_ => ()), () => false)
      assertEquals(result.stop, CompletionStop.Incomplete)
      assertEquals(result.toolCalls, Nil)
      assertEquals(result.native, None)

  test("incomplete streams retain reported usage and do not turn reasoning into answer text"):
    val usage =
      """{"id":"one","object":"chat.completion.chunk","created":1,"model":"test","choices":[],"usage":{"prompt_tokens":42,"completion_tokens":2,"total_tokens":44}}"""
    withModel(_ => events(chunk(ujson.Obj("reasoning_content" -> "unfinished thought")), usage)): (model, _) =>
      val result = model.complete("test", List(Msg.User("hello")), Nil, StreamSink(_ => ()), () => false)
      assertEquals(result.stop, CompletionStop.Incomplete)
      assertEquals(result.text, "")
      assertEquals(result.usage, TokenUsage(42, 2))

  test("deltas after the finish chunk cannot add stray answer or thinking blocks"):
    withModel(_ =>
      events(
        chunk(ujson.Obj("content" -> "done"), ujson.Str("stop")),
        chunk(ujson.Obj("content" -> "stray answer", "reasoning_content" -> "stray thought")),
        "[DONE]",
      )
    ) { (model, _) =>
      val shown = collection.mutable.ListBuffer[String]()
      val result = model.complete(
        "test",
        List(Msg.User("hello")),
        Nil,
        StreamSink(shown += _, onThinking = shown += _),
        () => false
      )
      assertEquals(result.text, "done")
      assertEquals(shown.toList, List("done"))
    }

  private def endpoint(api: String, url: String) = ModelSpec("p", "", api, "", Some(url), Some("test"), ModelConfig())

  test("an OpenAI-compatible provider's models are listed with the context window they report"):
    val list =
      """{"object":"list","data":[
        {"id":"vendor/big","object":"model","created":1,"owned_by":"x","name":"Big","context_length":262144},
        {"id":"local","object":"model","created":1,"owned_by":"x","max_model_len":32768},
        {"id":"plain","object":"model","created":1,"owned_by":"x"},
        {"id":"models/gemini-x","object":"model","created":1,"owned_by":"google"},
        {"id":"deep","object":"model","owned_by":"deepseek","name":"Deep","context_window":1048576,
         "max_output_tokens":393216,"effort":{"supported_levels":["low","high","max","ultra","custom_depth"],
         "default_level":"high"}}]}"""
    withServer(_ => (200, "application/json", list)): (url, requests) =>
      val models = ChatModel.listModels(endpoint("openai", url))
      assertEquals(requests().map(r => s"${r.method} ${r.path}"), List("GET /models"))
      assertEquals(models.map(_.ref), List("p/vendor/big", "p/local", "p/plain", "p/gemini-x", "p/deep"))
      assertEquals(
        models.map(_.settings.contextWindow.map(_.toInt)),
        List(Some(262144), Some(32768), None, None, Some(1048576)),
      )
      assertEquals(models.map(_.displayName), List(Some("Big"), None, None, None, Some("Deep")))
      val deep = models.last.settings
      assertEquals(
        (deep.efforts, deep.reasoning, deep.maxTokens),
        (Some(List("low", "high", "max", "ultra", "custom_depth")), Some("high"), None)
      )
      assertEquals(models.head.settings.efforts, None)
      assertEquals(models.head.baseUrl, Some(url))

  test("models that say they do not answer in text are left out of the list"):
    def model(id: String, output: String) =
      s"""{"id":"$id","object":"model","created":1,"owned_by":"x","architecture":{"output_modalities":[$output]}}"""
    val list = List(
      model("vendor/chat", "\"text\""),
      model("vendor/draws-and-chats", "\"image\",\"text\""),
      model("vendor/draws", "\"image\""),
      model("vendor/embeds", "\"embeddings\""),
      """{"id":"plain","object":"model","created":1,"owned_by":"x"}""",
    ).mkString("""{"object":"list","data":[""", ",", "]}")
    withServer(_ => (200, "application/json", list)): (url, _) =>
      assertEquals(
        ChatModel.listModels(endpoint("openai", url)).map(_.modelId),
        List("vendor/chat", "vendor/draws-and-chats", "plain")
      )

  test("an Anthropic provider's models come with their input limit, effort levels and thinking support"):
    def support(on: Boolean) = s"""{"supported":$on}"""
    def capabilities(effort: String, adaptive: Boolean) =
      s"""{"batch":${support(true)},"citations":${support(true)},"code_execution":${support(true)},
         "context_management":{"supported":false,"clear_thinking_20251015":null,"clear_tool_uses_20250919":null,"compact_20260112":null},
         "effort":$effort,"image_input":${support(true)},"pdf_input":${support(true)},
         "structured_outputs":${support(true)},
         "thinking":{"supported":true,"types":{"adaptive":${support(adaptive)},"enabled":${support(true)}}}}"""
    val effort =
      s"""{"supported":true,"low":${support(true)},"medium":${support(true)},"high":${support(true)},"max":${support(
          false
        )},"ultra":${support(true)}}"""
    val list =
      s"""{"data":[
        {"id":"claude-new","type":"model","display_name":"Claude New","created_at":"2026-01-01T00:00:00Z",
         "max_input_tokens":1000000,"max_tokens":128000,"capabilities":${capabilities(effort, adaptive = true)}},
        {"id":"claude-old","type":"model","display_name":"Claude Old","created_at":"2024-01-01T00:00:00Z",
         "capabilities":${capabilities(
          """{"supported":false,"low":{"supported":false},"medium":{"supported":false},"high":{"supported":false},"max":{"supported":false}}""",
          adaptive = false
        )}},
        {"id":"claude-bare","type":"model","display_name":"Bare","created_at":"2024-01-01T00:00:00Z"}],
        "has_more":false,"first_id":"claude-new","last_id":"claude-bare"}"""
    withServer(_ => (200, "application/json", list)): (url, requests) =>
      val models = ChatModel.listModels(endpoint("anthropic", url))
      assertEquals(requests().map(r => s"${r.method} ${r.path}"), List("GET /v1/models"))
      assertEquals(models.map(_.modelId), List("claude-new", "claude-old", "claude-bare"))
      assertEquals(models.map(_.displayName), List(Some("Claude New"), Some("Claude Old"), Some("Bare")))
      assertEquals(models.map(_.settings.contextWindow.map(_.toInt)), List(Some(1000000), None, None))
      assertEquals(models.map(_.settings.efforts), List(Some(List("low", "medium", "high", "ultra")), Some(Nil), None))
      assertEquals(models.map(_.settings.thinking), List(None, Some(false), None))
      assertEquals(ChatModel.create(models.head).efforts, List("low", "medium", "high", "ultra"))

  test("Z.ai's model list, without capabilities and with camelCase paging, is read in one request"):
    // As https://api.z.ai/api/anthropic/v1/models answered (trimmed to three models).
    val list =
      """{"data":[
        {"created_at":"2025-07-28T00:00:00Z","display_name":"GLM-4.5-Air","id":"glm-4.5-air","type":"model"},
        {"created_at":"2026-08-14T00:00:00Z","display_name":"GLM-5.3-Flash","id":"glm-5.3-flash","type":"model"},
        {"created_at":"2026-11-23T12:00:00Z","display_name":"GLM-5.4","id":"glm-5.4","type":"model"}],
        "firstId":"glm-4.5-air","hasMore":false,"lastId":"glm-5.4"}"""
    withServer(_ => (200, "application/json", list)): (url, requests) =>
      val models = ChatModel.listModels(endpoint("anthropic", url))
      assertEquals(requests().map(r => s"${r.method} ${r.path}"), List("GET /v1/models"))
      assertEquals(requests().head.headers.get("authorization"), Some("Bearer test"))
      assertEquals(models.map(_.modelId), List("glm-4.5-air", "glm-5.3-flash", "glm-5.4"))
      assertEquals(models.map(_.displayName), List(Some("GLM-4.5-Air"), Some("GLM-5.3-Flash"), Some("GLM-5.4")))
      assertEquals(models.map(_.settings.contextWindow), List(None, None, None))
      assertEquals(models.map(_.settings.efforts), List(None, None, None))
      assertEquals(models.map(_.settings.thinking), List(None, None, None))

  test("an Anthropic provider at a custom url without a key never gets the environment's key"):
    var envLookups = 0
    val fakeEnv: String => Option[String] = name =>
      envLookups += 1
      Map("anthropic.apiKey" -> "from-the-environment", "ANTHROPIC_API_KEY" -> "from-the-environment").get(name)
    withServer(_ => (200, "application/json", """{"data":[],"has_more":false}""")): (url, requests) =>
      val model = AnthropicModel(endpoint("anthropic", url).copy(apiKey = None), fakeEnv)
      try
        assertEquals(model.listModels(), Nil)
        val sent = requests().head.headers
        // Since anthropic-java 3.0 the SDK sends every static key as a bearer token.
        assertEquals(sent.get("authorization"), Some("Bearer none"))
        assertEquals(sent.get("x-api-key"), None)
        assertEquals(envLookups, 0)
      finally model.close()

  test("every request carries the provider's headers and the user agent, model lists included"):
    val headers = Map("x-test" -> "v", "x-session" -> ProviderConfig.SessionRef)
    val message =
      """{"id":"m1","type":"message","role":"assistant","model":"m","content":[{"type":"text","text":"done"}],
         "stop_reason":"end_turn","stop_sequence":null,"usage":{"input_tokens":1,"output_tokens":1}}"""
    for (api, list, reply) <- List(
        ("openai", """{"object":"list","data":[]}""", answer),
        ("anthropic", """{"data":[],"has_more":false}""", message),
      )
    do
      withServer(r => (200, "application/json", if r.method == "GET" then list else reply)): (url, requests) =>
        val provider = endpoint(api, url).copy(headers = headers)
        assertEquals(ChatModel.listModels(provider), Nil)
        val model = ChatModel.create(provider.copy(alias = "m", modelId = "m"))
        try assertEquals(model.simple(None, "hi").text, "done")
        finally model.close()
        assertEquals(requests().size, 2, api)
        for r <- requests() do
          assertEquals(r.headers.get("x-test"), Some("v"), s"$api ${r.path}")
          assertEquals(r.headers.get("x-session"), Some(Providers.conversation), s"$api ${r.path}")
          assertEquals(r.headers.get("user-agent"), Some(Providers.UserAgent), s"$api ${r.path}")

  test("a switched effort applies to the next request"):
    withServer(_ => (200, "application/json", answer)): (url, requests) =>
      val spec =
        endpoint("openai", url).copy(alias = "m", modelId = "m", settings = ModelConfig(reasoning = Some("low")))
      val model = ChatModel.create(spec)
      try
        assertEquals(model.efforts, ModelConfig.ReasoningEfforts)
        assertEquals(model.effort, Some("low"))
        model.simple(None, "one")
        model.effort = Some("high")
        model.simple(None, "two")
        model.effort = None
        model.simple(None, "three")
        val efforts = requests().map(_.json.obj.get("reasoning_effort").map(_.str))
        assertEquals(efforts, List(Some("low"), Some("high"), None))
      finally model.close()

  private def searching(url: String) =
    endpoint("openai", url).copy(alias = "m", modelId = "m", settings = ModelConfig(webSearch = Some(true)))

  test("a header HTTP does not allow fails the request it was for"):
    withServer(_ => (200, "text/event-stream", streamedDone)): (url, requests) =>
      val spec = endpoint("openai", url).copy(alias = "m", modelId = "m", headers = Map("x-test" -> "two\nlines"))
      val model = ChatModel.create(spec)
      try
        val e = intercept[Exception](model.complete("s", List(Msg.User("hi")), Nil, StreamSink(_ => ()), () => false))
        val messages = atc.Debug.causes(e).map(c => String.valueOf(c.getMessage)).toList
        assert(messages.exists(_.contains("The provider header x-test is not valid HTTP")), messages.toString)
        assertEquals(requests(), Nil)
      finally model.close()

  test("a header HTTP does not allow is refused by name, without its value, for every api"):
    // The value is often a key; the HTTP library's own refusal would quote it.
    for api <- List("openai", "anthropic") do
      withServer(_ => (200, "text/event-stream", streamedDone)): (url, requests) =>
        val spec =
          endpoint(api, url).copy(alias = "m", modelId = "m", headers = Map("x-api-key" -> "sk-secret-\u00e9"))
        val model = ChatModel.create(spec)
        try
          val e = intercept[Exception](model.complete("s", List(Msg.User("hi")), Nil, StreamSink(_ => ()), () => false))
          val messages = atc.Debug.causes(e).map(c => String.valueOf(c.getMessage)).toList
          assert(messages.exists(_.contains("The provider header x-api-key is not valid HTTP")), s"$api: $messages")
          assert(!messages.exists(_.contains("sk-secret")), s"$api: $messages")
          assertEquals(requests(), Nil)
        finally model.close()

  test("a provider that rejects web search gets the request again without it, and never again with it"):
    val rejection =
      """{"error":{"message":"Unrecognized request argument supplied: web_search_options","type":"invalid_request_error"}}"""
    withServer { r =>
      if r.body.contains("web_search_options") then (400, "application/json", rejection)
      else (200, "text/event-stream", streamedDone)
    } { (url, requests) =>
      val model = ChatModel.create(searching(url))
      try
        assert(model.webSearch)
        def ask() = model.complete("s", List(Msg.User("hi")), someTool, StreamSink(_ => ()), () => false).text
        assertEquals(ask(), "done")
        assert(!model.webSearch, "web search is off for the rest of the session")
        assertEquals(ask(), "done")
        assertEquals(requests().map(_.body.contains("web_search_options")), List(true, false, false))
      finally model.close()
    }

  test("an unrelated bad request is not retried and keeps web search on"):
    val rejection = """{"error":{"message":"messages: bad role","type":"invalid_request_error"}}"""
    withServer(_ => (400, "application/json", rejection)): (url, requests) =>
      val model = ChatModel.create(searching(url))
      try
        intercept[Exception](model.complete("s", List(Msg.User("hi")), someTool, StreamSink(_ => ()), () => false))
        assert(model.webSearch)
        assertEquals(requests().size, 1)
      finally model.close()

  test("a request that offers no tools, such as compaction, carries no web search"):
    withServer(_ => (200, "text/event-stream", streamedDone)): (url, requests) =>
      val model = ChatModel.create(searching(url))
      try
        assertEquals(model.complete("s", List(Msg.User("hi")), Nil, StreamSink(_ => ()), () => false).text, "done")
        assertEquals(model.complete("s", List(Msg.User("hi")), someTool, StreamSink(_ => ()), () => false).text, "done")
        assertEquals(requests().map(_.body.contains("web_search_options")), List(false, true))
      finally model.close()

  test("Anthropic and OpenAI adapters coalesce consecutive assistant messages and keep alternating roles"):
    val anthropicReply = ujson.write(ujson.Obj(
      "id" -> "m1",
      "type" -> "message",
      "role" -> "assistant",
      "model" -> "m",
      "content" -> ujson.Arr(ujson.Obj("type" -> "text", "text" -> "ok")),
      "stop_reason" -> "end_turn",
      "stop_sequence" -> ujson.Null,
      "usage" -> ujson.Obj("input_tokens" -> 5, "output_tokens" -> 2),
    ))
    val anthropicStream = List(
      s"event: message_start\ndata: {\"type\":\"message_start\",\"message\":$anthropicReply}\n\n",
      "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n",
    ).mkString
    val history = List(
      Msg.User("first"),
      Msg.Assistant("", Nil, None), // empty paused turn after session restore / model switch
      Msg.User("second"),
      Msg.Assistant("searching...", Nil, None),
      Msg.Assistant("calling tool", List(ToolCall("c1", "run_scala", """{"code":"1"}""")), None),
      Msg.ToolResults(List(ToolResult("c1", "1", isError = false))),
    )
    withServer(_ => (200, "text/event-stream", anthropicStream)): (url, requests) =>
      val model = ChatModel.create(endpoint("anthropic", url).copy(alias = "m", modelId = "m"))
      try
        model.complete("sys", history, someTool, StreamSink(_ => ()), () => false)
        val roles = requests().last.json("messages").arr.map(_("role").str).toList
        assertEquals(roles, List("user", "assistant", "user", "assistant", "user"))
        assertEquals(requests().last.json("messages")(1)("content")(0)("text").str, "[paused]")
        val merged = requests().last.json("messages")(3)("content").arr.toList
        assertEquals(merged.map(_("type").str), List("text", "text", "tool_use"))
      finally model.close()

    withServer(_ => (200, "text/event-stream", streamedDone)): (url, requests) =>
      val model = ChatModel.create(endpoint("openai", url).copy(alias = "m", modelId = "m"))
      try
        model.complete("sys", history.drop(2), someTool, StreamSink(_ => ()), () => false)
        val roles = requests().last.json("messages").arr.map(_("role").str).toList
        assertEquals(roles, List("system", "user", "assistant", "tool"))
        val merged = requests().last.json("messages")(2)
        assertEquals(merged("content").str, "searching...\n\ncalling tool")
        assertEquals(merged("tool_calls").arr.size, 1)
      finally model.close()

  test("Anthropic, OpenAI Responses, and OpenAI Chat serialize user and tool-result images"):
    val sample = ImageInput("image/png", "iVBORw0KGgo=", label = "ui.png", width = 10, height = 10, byteSize = 8)
    val history = List(
      Msg.User("describe this", List(sample)),
      Msg.Assistant("", List(ToolCall("c1", "run_scala", """{"code":"viewImage(\"ui.png\")"}""")), None),
      Msg.ToolResults(List(ToolResult("c1", "attached", isError = false, images = List(sample)))),
    )

    val anthropicReply = ujson.write(ujson.Obj(
      "id" -> "m1",
      "type" -> "message",
      "role" -> "assistant",
      "model" -> "m",
      "content" -> ujson.Arr(ujson.Obj("type" -> "text", "text" -> "ok")),
      "stop_reason" -> "end_turn",
      "stop_sequence" -> ujson.Null,
      "usage" -> ujson.Obj("input_tokens" -> 5, "output_tokens" -> 2),
    ))
    val anthropicStream = List(
      s"event: message_start\ndata: {\"type\":\"message_start\",\"message\":$anthropicReply}\n\n",
      "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n",
    ).mkString
    withServer(_ => (200, "text/event-stream", anthropicStream)): (url, requests) =>
      val model = ChatModel.create(endpoint("anthropic", url).copy(alias = "m", modelId = "m"))
      try
        model.complete("sys", history, someTool, StreamSink(_ => ()), () => false)
        val msgs = requests().last.json("messages").arr
        val userBlocks = msgs(0)("content").arr
        assertEquals(userBlocks.map(_("type").str).toList, List("image", "text"))
        assertEquals(userBlocks(0)("source")("media_type").str, "image/png")
        assertEquals(userBlocks(0)("source")("data").str, "iVBORw0KGgo=")
        val toolResultContent = msgs(2)("content")(0)("content").arr
        assertEquals(toolResultContent.map(_("type").str).toList, List("text", "image"))
        assertEquals(toolResultContent(1)("source")("data").str, "iVBORw0KGgo=")
      finally model.close()

    val responsesReply = ujson.write(ujson.Obj(
      "id" -> "r1",
      "object" -> "response",
      "created_at" -> 1,
      "status" -> "completed",
      "model" -> "m",
      "output" -> ujson.Arr(ujson.Obj(
        "id" -> "msg1",
        "type" -> "message",
        "role" -> "assistant",
        "status" -> "completed",
        "content" -> ujson.Arr(ujson.Obj("type" -> "output_text", "text" -> "ok", "annotations" -> ujson.Arr())),
      )),
      "usage" -> ujson.Obj(
        "input_tokens" -> 10,
        "output_tokens" -> 2,
        "total_tokens" -> 12,
        "input_tokens_details" -> ujson.Obj("cached_tokens" -> 0),
        "output_tokens_details" -> ujson.Obj("reasoning_tokens" -> 0),
      ),
    ))
    val responsesStream =
      s"event: response.completed\ndata: {\"type\":\"response.completed\",\"sequence_number\":0,\"response\":$responsesReply}\n\n"
    withServer(_ => (200, "text/event-stream", responsesStream)): (url, requests) =>
      val model = ChatModel.create(endpoint("openai-responses", url).copy(alias = "m", modelId = "m"))
      try
        model.complete("sys", history, someTool, StreamSink(_ => ()), () => false)
        val input = requests().last.json("input").arr
        val userParts = input(0)("content").arr
        assertEquals(userParts.map(_("type").str).toList, List("input_text", "input_image"))
        assertEquals(userParts(1)("image_url").str, sample.dataUri)
        val toolOut = input(2)("output").arr
        assertEquals(toolOut.map(_("type").str).toList, List("input_text", "input_image"))
        assertEquals(toolOut(1)("image_url").str, sample.dataUri)
      finally model.close()

    withServer(_ => (200, "text/event-stream", streamedDone)): (url, requests) =>
      val model = ChatModel.create(endpoint("openai", url).copy(alias = "m", modelId = "m"))
      try
        model.complete("sys", history, someTool, StreamSink(_ => ()), () => false)
        val msgs = requests().last.json("messages").arr
        assertEquals(msgs.map(_("role").str).toList, List("system", "user", "assistant", "tool", "user"))
        val userParts = msgs(1)("content").arr
        assertEquals(userParts.map(_("type").str).toList, List("text", "image_url"))
        assertEquals(userParts(1)("image_url")("url").str, sample.dataUri)
        val toolImgParts = msgs(4)("content").arr
        assertEquals(toolImgParts.map(_("type").str).toList, List("text", "image_url"))
        assertEquals(toolImgParts(1)("image_url")("url").str, sample.dataUri)
      finally model.close()

  test("Providers.headers rejects non-RFC-9110 header names such as colons or parentheses"):
    for bad <- List("Bad:Name", "Bad Name", "X(bad)", "") do
      val spec = endpoint("openai", "http://127.0.0.1:1").copy(alias = "m", modelId = "m", headers = Map(bad -> "v"))
      intercept[java.io.IOException](Providers.headers(spec))

  test("incomplete streams in Anthropic and OpenAI Responses preserve block separators between text blocks"):
    val anthropicPartial = List(
      """event: message_start
        |data: {"type":"message_start","message":{"id":"m1","type":"message","role":"assistant","model":"m","content":[],"stop_reason":null,"stop_sequence":null,"usage":{"input_tokens":5,"output_tokens":0}}}
        |
        |""".stripMargin,
      """event: content_block_start
        |data: {"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}
        |
        |""".stripMargin,
      """event: content_block_delta
        |data: {"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"First block"}}
        |
        |""".stripMargin,
      """event: content_block_start
        |data: {"type":"content_block_start","index":1,"content_block":{"type":"text","text":""}}
        |
        |""".stripMargin,
      """event: content_block_delta
        |data: {"type":"content_block_delta","index":1,"delta":{"type":"text_delta","text":"Second block"}}
        |
        |""".stripMargin,
    ).mkString
    withServer(_ => (200, "text/event-stream", anthropicPartial)): (url, _) =>
      val model = ChatModel.create(endpoint("anthropic", url).copy(alias = "m", modelId = "m"))
      try
        val c = model.complete("sys", List(Msg.User("hi")), Nil, StreamSink(_ => ()), () => false)
        assertEquals(c.stop, CompletionStop.Incomplete)
        assertEquals(c.stopReason, "stream_incomplete")
        assertEquals(c.text, "First block\n\nSecond block")
      finally model.close()

    val responsesPartial = List(
      """event: response.output_item.added
        |data: {"type":"response.output_item.added","sequence_number":0,"output_index":0,"item":{"id":"m1","type":"message","role":"assistant","status":"in_progress","content":[]}}
        |
        |""".stripMargin,
      """event: response.output_text.delta
        |data: {"type":"response.output_text.delta","sequence_number":1,"item_id":"m1","output_index":0,"content_index":0,"delta":"Part one"}
        |
        |""".stripMargin,
      """event: response.output_item.added
        |data: {"type":"response.output_item.added","sequence_number":2,"output_index":1,"item":{"id":"m2","type":"message","role":"assistant","status":"in_progress","content":[]}}
        |
        |""".stripMargin,
      """event: response.output_text.delta
        |data: {"type":"response.output_text.delta","sequence_number":3,"item_id":"m2","output_index":1,"content_index":0,"delta":"Part two"}
        |
        |""".stripMargin,
    ).mkString
    withServer(_ => (200, "text/event-stream", responsesPartial)): (url, _) =>
      val model = ChatModel.create(endpoint("openai-responses", url).copy(alias = "m", modelId = "m"))
      try
        val c = model.complete("sys", List(Msg.User("hi")), Nil, StreamSink(_ => ()), () => false)
        assertEquals(c.stop, CompletionStop.Incomplete)
        assertEquals(c.stopReason, "stream_incomplete")
        assertEquals(c.text, "Part one\n\nPart two")
      finally model.close()
