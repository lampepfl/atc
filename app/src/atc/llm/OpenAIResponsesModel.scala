package atc.llm

import atc.Debug
import atc.config.ModelSpec

import com.openai.helpers.ResponseAccumulator
import com.openai.models.{Reasoning, ReasoningEffort}
import com.openai.models.responses.*
import com.openai.services.async.{ResponseServiceAsync, ResponseServiceAsyncImpl}
import com.openai.services.blocking.{ResponseService, ResponseServiceImpl}

import java.io.IOException
import java.util.Locale
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

/** OpenAI Responses API (official Java SDK), streaming, with the built-in
  * `web_search` tool when enabled. */
class OpenAIResponsesModel(spec: ModelSpec) extends OpenAIShapedModel(spec):
  val providerKey: String = "openai-responses"

  /** The reasoning summary asked for when a model configures none. */
  protected def defaultReasoningSummary: Option[String] = None

  /** The `reasoning` block for a call: the effort, and the summary when the
    * call thinks. */
  private def reasoning(thinking: Boolean): Option[Reasoning] =
    val effort = requestEffort(thinking)
    val summary = settings.reasoningSummary.orElse(defaultReasoningSummary).filter(_ => thinking)
    Option.when(effort.isDefined || summary.isDefined):
      val r = Reasoning.builder()
      effort.foreach(e => r.effort(ReasoningEffort.of(e)))
      summary.foreach(s => r.summary(Reasoning.Summary.of(s.toLowerCase(Locale.ROOT))))
      r.build()

  private def functionTool(t: ToolSpec): Tool =
    val params = FunctionTool.Parameters.builder().putAllAdditionalProperties(schema(t)).build()
    Tool.ofFunction(
      FunctionTool.builder().name(t.name).description(t.description).parameters(params).strict(false).build()
    )

  private def outputItemsToInput(items: java.util.List[ResponseOutputItem]): List[ResponseInputItem] =
    items.asScala.toList.flatMap: it =>
      if it.isMessage then Some(ResponseInputItem.ofResponseOutputMessage(it.asMessage()))
      else if it.isFunctionCall then Some(ResponseInputItem.ofFunctionCall(it.asFunctionCall()))
      else if it.isWebSearchCall then Some(ResponseInputItem.ofWebSearchCall(it.asWebSearchCall()))
      else if it.isReasoning then Some(ResponseInputItem.ofReasoning(it.asReasoning()))
      else None

  private def message(role: EasyInputMessage.Role, text: String): ResponseInputItem =
    ResponseInputItem.ofEasyInputMessage(EasyInputMessage.builder().role(role).content(text).build())

  private def userMessage(text: String, images: List[ImageInput]): ResponseInputItem =
    if images.isEmpty then message(EasyInputMessage.Role.USER, text)
    else
      val parts = List.newBuilder[ResponseInputContent]
      if text.nonEmpty then
        parts += ResponseInputContent.ofInputText(ResponseInputText.builder().text(text).build())
      images.foreach: img =>
        parts += ResponseInputContent.ofInputImage(
          ResponseInputImage.builder()
            .detail(ResponseInputImage.Detail.AUTO)
            .imageUrl(img.dataUri)
            .build()
        )
      ResponseInputItem.ofEasyInputMessage(
        EasyInputMessage.builder()
          .role(EasyInputMessage.Role.USER)
          .contentOfResponseInputMessageContentList(parts.result().asJava)
          .build()
      )

  private def params(system: SystemPrompt, history: List[Msg], tools: List[ToolSpec]): ResponseCreateParams =
    val b = ResponseCreateParams.builder().model(modelId).instructions(system).store(false)
    // Stateless (store(false)) replay must carry the reasoning between calls: ask
    // for the encrypted reasoning content, or the replayed reasoning items are
    // invalid (backends answer HTTP 400 invalid_encrypted_content).
    b.addInclude(ResponseIncludable.REASONING_ENCRYPTED_CONTENT)
    configure(b, thinking = true, reasoning(thinking = true))
    tools.foreach(t => b.addTool(functionTool(t)))
    if searches(tools) then
      b.addTool(Tool.ofWebSearch(WebSearchTool.builder().`type`(WebSearchTool.Type.WEB_SEARCH).build()))
    val input = List.newBuilder[ResponseInputItem]
    history.foreach:
      case Msg.User(text, images) => input += userMessage(text, images)
      case Msg.Continuation(text) => input += message(EasyInputMessage.Role.USER, text)
      case Msg.Monitor(text) => input += message(EasyInputMessage.Role.USER, text)
      case Msg.Assistant(text, calls, native) =>
        replay[java.util.List[ResponseOutputItem]](native) match
          case Some(items) => input ++= outputItemsToInput(items)
          case None =>
            if text.nonEmpty then input += message(EasyInputMessage.Role.ASSISTANT, text)
            calls.foreach: c =>
              input += ResponseInputItem.ofFunctionCall(
                ResponseFunctionToolCall.builder().callId(c.id).name(c.name).arguments(c.arguments).build()
              )
      case Msg.ToolResults(results) =>
        results.foreach: r =>
          val fb = ResponseInputItem.FunctionCallOutput.builder().callId(r.callId)
          if r.images.isEmpty then fb.output(r.output)
          else
            val items = List.newBuilder[ResponseFunctionCallOutputItem]
            if r.output.nonEmpty then
              items += ResponseFunctionCallOutputItem.ofInputText(
                ResponseInputTextContent.builder().text(r.output).build()
              )
            r.images.foreach: img =>
              items += ResponseFunctionCallOutputItem.ofInputImage(
                ResponseInputImageContent.builder()
                  .detail(ResponseInputImageContent.Detail.AUTO)
                  .imageUrl(img.dataUri)
                  .build()
              )
            fb.outputOfResponseFunctionCallOutputItemList(items.result().asJava)
          input += ResponseInputItem.ofFunctionCallOutput(fb.build())
    b.inputOfResponse(input.result().asJava)
    b.build()

  /** The configured output limit and sampling of a request. */
  protected def requestSettings(b: ResponseCreateParams.Builder): Unit =
    settings.maxTokens.foreach(n => b.maxOutputTokens(n.toLong))
    settings.temperature.foreach(b.temperature)

  /** What `params` and `simple` both set: the [[requestSettings]], the `reasoning` block and the
    * `thinking` switch. */
  private def configure(b: ResponseCreateParams.Builder, thinking: Boolean, reasoning: Option[Reasoning]): Unit =
    requestSettings(b)
    reasoning.foreach(b.reasoning)
    thinkingSwitch(thinking).foreach(b.putAdditionalBodyProperty("thinking", _))

  /** Send a one-shot request. */
  protected def send(params: ResponseCreateParams): Response =
    val responses: ResponseService = ResponseServiceImpl(clientOptions)
    responses.create(params)

  private def messageText(r: Response): String =
    Providers.joinBlocks:
      for
        item <- r.outputOrThrow().asScala if item.isMessage
        part <- item.asMessage().contentOrThrow().asScala
        t <- part.outputText().toScala.map(_.textOrThrow()).orElse(part.refusal().toScala.map(_.refusalOrThrow()))
      yield t

  private def incompleteReason(r: Response): Option[String] =
    r.incompleteDetails().toScala.flatMap(_.reason().toScala).map(_.asString())

  private def extract(r: Response): Completion =
    val output = r.outputOrThrow()
    val calls = List.newBuilder[ToolCall]
    output.asScala.foreach: it =>
      if it.isFunctionCall then
        val fc = it.asFunctionCall()
        calls += ToolCall(fc.callIdOrThrow(), fc.nameOrThrow(), fc.argumentsOrThrow())
    // `status=incomplete` alone loses why generation stopped. Preserve the
    // reason so max-output truncation can resume while a content filter cannot.
    val stop =
      incompleteReason(r).orElse(r.status().toScala.map(_.toString)).getOrElse("completed").toLowerCase(Locale.ROOT)
    // A response whose last item is a server-side tool call (web search) was
    // cut off by the server; the model has not produced its answer yet.
    val toolCalls = calls.result()
    val lastItem = output.asScala.lastOption
    val paused = toolCalls.isEmpty && lastItem.exists(i => !i.isMessage && !i.isFunctionCall && !i.isReasoning)
    // An incomplete response whose reason is missing or unknown was cut where nobody said: its
    // calls may be partial, so it must not count as complete.
    val incomplete = r.status().toScala.exists(_.toString.equalsIgnoreCase("incomplete"))
    val status = CompletionStop.fromReason(stop, paused) match
      case CompletionStop.Complete if incomplete => CompletionStop.Incomplete
      case other => other
    Completion(messageText(r), toolCalls, Some(NativeTurn(providerKey, ref, output)), usageOf(r), stop, status)

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    withWebSearchFallback(tools, sink): sink =>
      val acc = OpenAIResponsesModel.Accumulator()
      val streamed = StringBuilder()
      var newBlock = true
      var summaryStreamed = false
      def appendStreamed(chunk: String): Unit =
        if newBlock then
          Providers.appendBlock(streamed, chunk)
          newBlock = false
        else streamed.append(chunk)
      val responses: ResponseServiceAsync = ResponseServiceAsyncImpl(streamingClientOptions)
      val stream = responses.createStreaming(params(system, history, tools))
      ModelRequest.awaitStream(() => stream.close()):
        val subscribed = stream.subscribe: ev =>
          if cancelled() then throw CancelledException()
          acc.accumulate(ev)
          ev.outputItemAdded().toScala.foreach: added =>
            val item = added.itemOrThrow()
            if item.isWebSearchCall then sink.note("web search")
            else if item.isMessage then
              newBlock = true
              sink.note("")
          ev.outputTextDelta().toScala.map(_.deltaOrThrow()).filter(_.nonEmpty).foreach: chunk =>
            appendStreamed(chunk)
            sink.text(chunk)
          ev.refusalDelta().toScala.map(_.deltaOrThrow()).filter(_.nonEmpty).foreach: chunk =>
            appendStreamed(chunk)
            sink.text(chunk)
          ev.reasoningTextDelta().toScala.map(_.deltaOrThrow()).filter(_.nonEmpty).foreach(sink.thinking)
          ev.reasoningSummaryTextDelta().toScala.map(_.deltaOrThrow()).filter(_.nonEmpty).foreach: chunk =>
            summaryStreamed = true
            sink.thinking(chunk)
          ev.reasoningSummaryPartDone().toScala.foreach: _ =>
            if summaryStreamed then
              sink.thinking("\n\n")
              summaryStreamed = false
          OpenAIResponsesModel.failOn(ev)
        subscribed.onCompleteFuture()
      val response =
        try Some(acc.response())
        catch case _: IllegalStateException => None
      response match
        case None => Completion.incomplete(streamed.toString)
        case Some(r) =>
          Debug.log:
            val kinds = r.outputOrThrow().asScala.map: i =>
              if i.isMessage then "message"
              else if i.isFunctionCall then "function_call"
              else if i.isWebSearchCall then "web_search"
              else if i.isReasoning then "reasoning"
              else "other"
            val incomplete = r.incompleteDetails().toScala.map(_.toString)
            s"responses status=${r.status().toScala} incomplete=$incomplete items=${kinds.mkString(",")}"
          val extracted = extract(r)
          if extracted.text.isEmpty && streamed.nonEmpty &&
            (extracted.stop == CompletionStop.Incomplete || extracted.stop == CompletionStop.Truncated)
          then extracted.copy(text = streamed.toString)
          else extracted

  private def usageOf(r: Response): TokenUsage =
    r.usage().toScala.fold(TokenUsage()): u =>
      val cached = u.inputTokensDetails().toScala.flatMap(_.cachedTokens().toScala).map(_.longValue).getOrElse(0L)
      TokenUsage(u.inputTokensOrThrow(), u.outputTokensOrThrow(), cached)

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    def request(reasoning: Option[Reasoning]): Response =
      // A list, not a bare string: the ChatGPT backend takes no other input.
      val b = ResponseCreateParams.builder().model(modelId)
        .inputOfResponse(List(message(EasyInputMessage.Role.USER, prompt)).asJava).store(false)
      system.foreach(b.instructions)
      configure(b, thinking, reasoning)
      send(b.build())
    val r = withEffortFallback(thinking, reasoning(thinking))(request)
    // A one-shot answer has no continuation: a failed, cancelled, or cut-short response is an error.
    val status = r.status().toScala
    if status.contains(ResponseStatus.FAILED) then
      throw IOException(s"OpenAI response failed: ${OpenAIResponsesModel.failure(r)}")
    if status.contains(ResponseStatus.CANCELLED) then
      throw IOException("The OpenAI response was cancelled")
    if status.contains(ResponseStatus.INCOMPLETE) then
      val reason = incompleteReason(r).getOrElse("unknown")
      throw IOException(s"The OpenAI response is incomplete ($reason)")
    Reply(messageText(r), usageOf(r))

object OpenAIResponsesModel:
  /** Throw the failure a stream event reports: an `error` event, or a `response.failed`. */
  def failOn(ev: ResponseStreamEvent): Unit =
    ev.error().toScala.foreach(e => throw IOException(s"OpenAI stream error: ${e.messageOrThrow()}"))
    ev.failed().toScala.foreach(f => throw IOException(s"OpenAI response failed: ${failure(f.responseOrThrow())}"))

  private def failure(r: Response): String = r.error().toScala.flatMap(_.message().toScala).getOrElse("unknown")

  /** The SDK's accumulator, keeping the finished output items as well: the
    * ChatGPT backend streams them but ends with a `response.completed` whose
    * `output` is empty, as Codex expects. */
  final class Accumulator:
    private val acc = ResponseAccumulator.create()
    private val done = mutable.TreeMap[Long, ResponseOutputItem]()

    def accumulate(ev: ResponseStreamEvent): Unit =
      acc.accumulate(ev)
      ev.outputItemDone().toScala.foreach(d => done(d.outputIndexOrThrow()) = d.itemOrThrow())

    def response(): Response =
      val r = acc.response()
      if !r.outputOrThrow().isEmpty || done.isEmpty then r else r.toBuilder().output(done.values.toList.asJava).build()
