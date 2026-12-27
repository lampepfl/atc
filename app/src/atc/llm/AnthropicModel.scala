package atc.llm

import atc.Debug
import atc.config.{ModelSpec, Tokens}

import com.anthropic.backends.AnthropicBackend
import com.anthropic.core.{ClientOptions, JsonValue, RequestOptions, Timeout}
import com.anthropic.core.http.{HttpClient, HttpRequest}
import com.anthropic.helpers.MessageAccumulator
import com.anthropic.models.messages.*
import com.anthropic.models.models.ModelListParams
import com.anthropic.services.async.{MessageServiceAsync, MessageServiceAsyncImpl}
import com.anthropic.services.blocking.{MessageService, MessageServiceImpl, ModelService, ModelServiceImpl}

import java.io.IOException
import java.util.Locale
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

/** Anthropic Messages API adapter (official Java SDK), streaming, with the
  * server-side web-search tool when enabled. */
final class AnthropicModel private[llm] (
  spec: ModelSpec,
  envLookup: String => Option[String],
) extends SpecModel(spec, AnthropicModel.Efforts):
  def this(spec: ModelSpec) = this(spec, AnthropicModel.defaultEnvLookup)

  val providerKey: String = "anthropic"
  private val maxTokens: Int = settings.maxTokens.getOrElse(AnthropicModel.DefaultMaxTokens)
  /** What the request asks for: the context fitter reserves exactly this. */
  override val maxOutputTokens: Option[Int] = Some(maxTokens)

  // Build official SDK services directly from `ClientOptions` rather than `AnthropicClientImpl`
  // so ProGuard can prune unused SDK endpoint trees (`beta`, `organization`, `skills`, ...).
  private final case class Connection(options: ClientOptions, transport: HttpClient)
  private val connections = Providers.LazyClient(openConnection, _.options.close())

  private def openConnection(): Connection =
    val backendBuilder = AnthropicBackend.builder()
    Providers.key(spec) match
      case Some(k) => backendBuilder.apiKey(k)
      case None =>
        envLookup("anthropic.apiKey").orElse(envLookup("ANTHROPIC_API_KEY")) match
          case Some(k) => backendBuilder.apiKey(k)
          case None =>
            envLookup("anthropic.authToken").orElse(envLookup("ANTHROPIC_AUTH_TOKEN")) match
              case Some(t) => backendBuilder.authToken(t)
              case None => backendBuilder.fromEnv()
    spec.baseUrl.foreach(backendBuilder.baseUrl)
    val backend = backendBuilder.build()
    val timeout = Timeout.builder().request(Providers.RequestTimeout).build()
    // The SDK builds and owns the OkHttp client (since 2.63 its transport takes no outside one);
    // cancellation goes through `ModelRequest.scopedTransport` instead of an OkHttp event listener.
    val transport =
      withHeaders(com.anthropic.client.okhttp.OkHttpClient.builder().timeout(timeout).backend(backend).build())
    val options = ClientOptions.builder().httpClient(transport)
      .baseUrl(backend.baseUrl()).timeout(Providers.RequestTimeout)
    backend.applyCredentials(transport, options)
    Connection(options.build(), transport)

  private def clientOptions: ClientOptions = connections.get().options
  private def streamingClientOptions: ClientOptions =
    val current = connections.get()
    current.options.toBuilder()
      .httpClient(ModelRequest.scopedTransport(current.transport))
      .timeout(AnthropicModel.StreamTimeout)
      .build()

  override def close(): Unit = connections.close()

  /** `base` with the provider's headers and redirects disabled on every request, model lists included. */
  private def withHeaders(base: HttpClient): HttpClient =
    def headed(request: HttpRequest): HttpRequest =
      val b = request.toBuilder()
      for (name, value) <- Providers.headers(spec) do
        try b.replaceHeaders(name, value)
        catch case _: IllegalArgumentException => throw IOException(s"The provider header $name is not valid HTTP")
      b.build()
    def noRedirects(options: RequestOptions): RequestOptions =
      options.toBuilder().followRedirects(false).build()
    new HttpClient:
      def execute(request: HttpRequest, options: RequestOptions) =
        base.execute(headed(request), noRedirects(options))
      def executeAsync(request: HttpRequest, options: RequestOptions) =
        base.executeAsync(headed(request), noRedirects(options))
      def close(): Unit = base.close()

  private def functionTool(t: ToolSpec): Tool =
    val schema = t.parameters.value
    val props = Tool.InputSchema.Properties.builder()
    for properties <- schema.get("properties"); (k, v) <- properties.obj do
      props.putAdditionalProperty(k, JsonValue.from(SdkJson.toJava(v)))
    val input = Tool.InputSchema.builder().properties(props.build())
    schema.get("required").foreach(r => input.required(r.arr.map(_.str).toList.asJava))
    // The rest of the schema (`additionalProperties: false`, ...) as the OpenAI adapters send it.
    for (k, v) <- schema if k != "type" && k != "properties" && k != "required" do
      input.putAdditionalProperty(k, JsonValue.from(SdkJson.toJava(v)))
    Tool.builder().name(t.name).description(t.description).inputSchema(input.build()).build()

  private def params(system: SystemPrompt, history: List[Msg], tools: List[ToolSpec]): MessageCreateParams =
    // Two cache breakpoints: the system prompt, which is large and the same for the
    // whole session, and the last user-role message of the history, so each round
    // reads the previous round's prefix from the cache and writes only what was added.
    val cache = CacheControlEphemeral.builder().build()
    val systemBlock = TextBlockParam.builder().text(system).cacheControl(cache).build()
    val b = MessageCreateParams.builder()
      .model(modelId)
      .maxTokens(maxTokens.toLong)
      .systemOfTextBlockParams(List(systemBlock).asJava)
    configuredThinking(b)
    // `temperature` is not applied: current Anthropic models reject sampling parameters.
    tools.foreach(t => b.addTool(functionTool(t)))
    if searches(tools) then
      settings.webSearchVersion.getOrElse("20260209") match
        case "20250305" => b.addTool(ToolUnion.ofWebSearchTool20250305(WebSearchTool20250305.builder().build()))
        case _ => b.addTool(ToolUnion.ofWebSearchTool20260209(WebSearchTool20260209.builder().build()))
    def imageBlock(img: ImageInput, mark: Boolean): ImageBlockParam =
      val mediaType = img.mediaType match
        case "image/png" => Base64ImageSource.MediaType.IMAGE_PNG
        case "image/jpeg" => Base64ImageSource.MediaType.IMAGE_JPEG
        case "image/gif" => Base64ImageSource.MediaType.IMAGE_GIF
        case "image/webp" => Base64ImageSource.MediaType.IMAGE_WEBP
        case other => Base64ImageSource.MediaType.of(other)
      val source = Base64ImageSource.builder().mediaType(mediaType).data(img.data).build()
      val ib = ImageBlockParam.builder().source(source)
      if mark then ib.cacheControl(cache)
      ib.build()
    def addUserContent(text: String, images: List[ImageInput], mark: Boolean): Unit =
      if images.isEmpty then
        val block = TextBlockParam.builder().text(text)
        if mark then block.cacheControl(cache)
        b.addUserMessageOfContentBlockParams(List(ContentBlockParam.ofText(block.build())).asJava)
      else
        val blocks = List.newBuilder[ContentBlockParam]
        val hasText = text.nonEmpty
        images.zipWithIndex.foreach: (img, idx) =>
          val markHere = mark && !hasText && idx == images.length - 1
          blocks += ContentBlockParam.ofImage(imageBlock(img, markHere))
        if hasText then
          val tb = TextBlockParam.builder().text(text)
          if mark then tb.cacheControl(cache)
          blocks += ContentBlockParam.ofText(tb.build())
        b.addUserMessageOfContentBlockParams(blocks.result().asJava)
    // Only a user-role block can carry the breakpoint, and a round resumed after a
    // server-side pause re-sends a history that ends with an assistant message.
    val last = AnthropicModel.cacheBreakpoint(history)
    def assistantBlocks(msg: Msg.Assistant): List[ContentBlockParam] =
      replay[List[ContentBlockParam]](msg.native).getOrElse:
        val out = List.newBuilder[ContentBlockParam]
        if msg.text.nonEmpty then out += ContentBlockParam.ofText(msg.text)
        msg.toolCalls.foreach: c =>
          val input = ToolUseBlockParam.Input.builder()
          SdkJson.parseObject(c.arguments).value
            .foreach((k, v) => input.putAdditionalProperty(k, JsonValue.from(SdkJson.toJava(v))))
          out += ContentBlockParam.ofToolUse(
            ToolUseBlockParam.builder().id(c.id).name(c.name).input(input.build()).build()
          )
        out.result()
    @tailrec
    def append(remaining: List[(Msg, Int)]): Unit = remaining match
      case Nil => ()
      case (Msg.User(text, images), i) :: rest =>
        addUserContent(text, images, i == last)
        append(rest)
      case (msg: (Msg.Continuation | Msg.Monitor), i) :: rest =>
        msg.userText.foreach(addUserContent(_, Nil, i == last))
        append(rest)
      case (Msg.ToolResults(results), i) :: rest =>
        val mark = i == last
        val blocks = results.zipWithIndex.map: (r, j) =>
          val block = ToolResultBlockParam.builder().toolUseId(r.callId).isError(r.isError)
          if r.images.isEmpty then block.content(r.output)
          else
            val parts = List.newBuilder[ToolResultBlockParam.Content.Block]
            if r.output.nonEmpty then parts += ToolResultBlockParam.Content.Block.ofText(r.output)
            r.images.foreach(img => parts += ToolResultBlockParam.Content.Block.ofImage(imageBlock(img, mark = false)))
            block.contentOfBlocks(parts.result().asJava)
          if mark && j == results.length - 1 then block.cacheControl(cache)
          ContentBlockParam.ofToolResult(block.build())
        b.addUserMessageOfContentBlockParams(blocks.asJava)
        append(rest)
      case (first: Msg.Assistant, _) :: rest =>
        // Coalesce consecutive assistant turns (e.g. a server-paused `pause_turn` followed
        // by its resumed turn) so roles strictly alternate between `user` and `assistant`.
        val (more, after) = rest.span { case (_: Msg.Assistant, _) => true; case _ => false }
        val content = (first :: more.collect { case (next: Msg.Assistant, _) => next }).flatMap(assistantBlocks)
        val nonEmpty = if content.nonEmpty then content else List(ContentBlockParam.ofText("[paused]"))
        b.addMessage(MessageParam.ofAssistantOfContentBlockParams(nonEmpty.asJava))
        append(after)
    append(history.zipWithIndex)
    b.build()

  private def extract(m: Message): Completion =
    val text = StringBuilder()
    val calls = List.newBuilder[ToolCall]
    m.content().asScala.foreach: block =>
      block.text().toScala.foreach(t => Providers.appendBlock(text, t.text()))
      block.toolUse().toScala.foreach: tu =>
        val json =
          try
            Option(tu._input().convert(classOf[java.util.Map[String, AnyRef]]))
              .map(m => ujson.write(SdkJson.fromJava(m)))
              .getOrElse("{}")
          catch case NonFatal(_) => "{}"
        calls += ToolCall(tu.id(), tu.name(), json)
    val stop = m.stopReason().toScala.map(_.toString).getOrElse("end_turn").toLowerCase(Locale.ROOT)
    val toolCalls = calls.result()
    val lastBlock = m.content().asScala.lastOption
    val paused = toolCalls.isEmpty &&
      lastBlock.exists(b => b.serverToolUse().isPresent || b.webSearchToolResult().isPresent)
    val status = CompletionStop.fromReason(stop, paused)
    val paramBlocks = m.content().asScala.map(_.toParam()).toList
    Completion(text.toString, toolCalls, Some(NativeTurn(providerKey, ref, paramBlocks)), usageOf(m), stop, status)

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    withWebSearchFallback(tools, sink): sink =>
      val acc = MessageAccumulator.create()
      val streamed = StringBuilder()
      var newBlock = true
      var partialUsage = TokenUsage()
      val messages: MessageServiceAsync = MessageServiceAsyncImpl(streamingClientOptions)
      val stream = messages.createStreaming(params(system, history, tools))
      ModelRequest.awaitStream(() => stream.close()):
        val subscribed = stream.subscribe: ev =>
          if cancelled() then throw CancelledException()
          acc.accumulate(ev)
          ev.messageStart().toScala.foreach: start =>
            partialUsage = usageOf(start.message())
          ev.messageDelta().toScala.foreach: delta =>
            val out = delta.usage().outputTokens()
            if out > partialUsage.output then partialUsage = partialUsage.copy(output = out)
          ev.contentBlockStart().toScala.foreach: start =>
            val block = start.contentBlock()
            if block.serverToolUse().isPresent then sink.note("web search")
            else if block.text().isPresent then
              newBlock = true
              sink.note("") // a new text block
          ev.contentBlockDelta().toScala.foreach: d =>
            d.delta().text().toScala.map(_.text()).filter(_.nonEmpty).foreach: chunk =>
              if newBlock then
                Providers.appendBlock(streamed, chunk)
                newBlock = false
              else streamed.append(chunk)
              sink.text(chunk)
            d.delta().thinking().toScala.map(_.thinking()).filter(_.nonEmpty).foreach(sink.thinking)
        subscribed.onCompleteFuture()
      val message =
        try Some(acc.message())
        catch case _: IllegalStateException => None
      message match
        case None => Completion.incomplete(streamed.toString, partialUsage)
        case Some(m) =>
          Debug.log:
            val blocks = m.content().asScala.map(_.toString.takeWhile(_ != '{'))
            s"anthropic stop=${m.stopReason().toScala} blocks=${blocks.mkString(",")}"
          extract(m)

  /** Thinking and effort as the model is configured (adaptive thinking unless
    * `"thinking": false`, `output_config.effort` from the current [[effort]]). */
  private def configuredThinking(b: MessageCreateParams.Builder): Unit =
    if settings.thinking.getOrElse(true) then b.thinking(ThinkingConfigAdaptive.builder().build())
    effort.foreach: e =>
      b.outputConfig(OutputConfig.builder().effort(OutputConfig.Effort.of(e)).build())

  /** `input` is the whole prompt (Anthropic reports the uncached part, the
    * cache reads and the cache writes separately; OpenAI's `prompt_tokens`
    * already includes cached tokens), so the two providers read alike. */
  private def usageOf(m: Message): TokenUsage =
    val u = m.usage()
    val cacheRead = u.cacheReadInputTokens().toScala.map(_.longValue).getOrElse(0L)
    val cacheWrite = u.cacheCreationInputTokens().toScala.map(_.longValue).getOrElse(0L)
    TokenUsage(u.inputTokens() + cacheRead + cacheWrite, u.outputTokens(), cacheRead)

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    val b = MessageCreateParams.builder().model(modelId)
      .maxTokens(settings.maxTokens.getOrElse(AnthropicModel.SimpleMaxTokens).toLong).addUserMessage(prompt)
    system.foreach(b.system)
    if thinking then configuredThinking(b)
    else if settings.thinking.getOrElse(true) then b.thinking(ThinkingConfigDisabled.builder().build())
    val messages: MessageService = MessageServiceImpl(clientOptions)
    val m = messages.create(b.build())
    Reply(Providers.joinBlocks(m.content().asScala.flatMap(_.text().toScala).map(_.text())), usageOf(m))

  /** `GET /v1/models`, with the display name, input limit, effort levels and
    * whether adaptive thinking is supported (the only kind this adapter asks for).
    * Capabilities a response leaves out are left to the defaults. */
  private[atc] def listModels(): List[ModelSpec] =
    val options = RequestOptions.builder().timeout(Providers.ListTimeout).build()
    val params = ModelListParams.builder().limit(1000L).build()
    def optional[T](read: => T): Option[T] = Try(read).toOption
    val models: ModelService = ModelServiceImpl(clientOptions)
    models.list(params, options).autoPager().asScala.toList.map: info =>
      val capabilities = optional(info.capabilities().toScala).flatten
      val efforts = capabilities.flatMap: c =>
        optional(c.effort()).map: e =>
          if !optional(e.supported()).getOrElse(false) then Nil
          else
            val levels = List(
              "low" -> optional(e.low()),
              "medium" -> optional(e.medium()),
              "high" -> optional(e.high()),
              "xhigh" -> optional(e.xhigh().toScala).flatten,
              "max" -> optional(e.max()),
            ).collect { case (level, Some(s)) if optional(s.supported()).getOrElse(false) => level }
            val extra = optional(e._additionalProperties().asScala.toList).getOrElse(Nil).collect {
              case (key, value)
                  if value.asObject().toScala.flatMap(o => Option(o.get("supported"))).flatMap(_.asBoolean().toScala)
                    .contains(true) =>
                key
            }
            Providers.validEfforts(levels ++ extra).getOrElse(Nil)
      val adaptive =
        capabilities.flatMap(c => optional(c.thinking().supported() && c.thinking().types().adaptive().supported()))
      spec.listed(
        info.id(),
        spec.settings.copy(
          efforts = efforts,
          thinking = adaptive.filterNot(identity),
          contextWindow = info.maxInputTokens().toScala.flatMap(n => Tokens.from(n)),
          displayName = optional(info.displayName()).flatMap(Providers.singleLine),
        ),
      )

private[atc] object AnthropicModel:
  /** The efforts Claude models take, lowest first. */
  val Efforts: List[String] = List("low", "medium", "high", "xhigh", "max")
  private[llm] def defaultEnvLookup(name: String): Option[String] =
    sys.props.get(name).orElse(sys.env.get(name))
  private val DefaultMaxTokens = 32000
  /** As `Providers.StreamTimeout`, in this SDK's type. */
  val StreamTimeout: Timeout = Timeout.builder().read(Providers.RequestTimeout).write(Providers.RequestTimeout)
    .request(java.time.Duration.ZERO).build()
  /** The output limit of a one-shot call whose model configures none. */
  private val SimpleMaxTokens = 16000

  /** Where the second cache breakpoint goes: the index of the last user-role
    * message (a request, a continuation or tool results), or `-1` when the
    * history holds none. The system block carries the first breakpoint. */
  def cacheBreakpoint(history: List[Msg]): Int =
    history.lastIndexWhere:
      case _: Msg.Assistant => false
      case _ => true
