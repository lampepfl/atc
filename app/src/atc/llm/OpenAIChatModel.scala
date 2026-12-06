package atc.llm

import atc.config.{ModelSpec, ReasoningStyle}

import com.openai.core.{JsonField, JsonMissing, JsonValue}
import com.openai.helpers.ChatCompletionAccumulator
import com.openai.models.{FunctionDefinition, FunctionParameters, ReasoningEffort}
import com.openai.models.chat.completions.*
import com.openai.models.completions.CompletionUsage
import com.openai.services.async.chat.{ChatCompletionServiceAsync, ChatCompletionServiceAsyncImpl}
import com.openai.services.blocking.chat.{ChatCompletionService, ChatCompletionServiceImpl}

import java.util.Locale
import scala.annotation.{nowarn, tailrec}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

/** OpenAI Chat Completions API. Also the adapter for any OpenAI-compatible
  * server (Ollama, vLLM, LM Studio, OpenRouter, ...) reached through `baseUrl`. */
final class OpenAIChatModel(spec: ModelSpec) extends OpenAIShapedModel(spec):
  val providerKey: String = "openai"

  /** The provider's `reasoningStyle` fragment for a call, which then goes in place of
    * `reasoning_effort`: `request` when the call reasons, `requestOff` when it does not. */
  private def styleFragment(thinking: Boolean): Option[ujson.Value] =
    spec.reasoningStyle.flatMap(s => if thinking then s.request else s.requestOff)
      .map(ReasoningStyle.withEffort(_, if thinking then requestEffort(thinking) else None))

  /** What `params` and `simple` both set: the output limit, the sampling, the reasoning (the
    * style fragment, else `effort`) and the `thinking` switch. */
  private def configure(
    b: ChatCompletionCreateParams.Builder,
    thinking: Boolean,
    fragment: Option[ujson.Value],
    effort: Option[ReasoningEffort],
  ): Unit =
    settings.maxTokens.foreach(n => b.maxCompletionTokens(n.toLong))
    settings.temperature.foreach(b.temperature)
    for f <- fragment; (key, value) <- f.obj do
      b.putAdditionalBodyProperty(key, JsonValue.from(SdkJson.toJava(value)))
    effort.foreach(b.reasoningEffort)
    thinkingSwitch(thinking).foreach(b.putAdditionalBodyProperty("thinking", _))

  /** The reasoning tags of the provider's `reasoningStyle`, when it writes reasoning into the text. */
  private val tags: Option[(String, String)] =
    spec.reasoningStyle.flatMap(_.tags).collect { case List(open, close) => (open, close) }

  /** `text` without the reasoning between the provider's tags. */
  private def answer(text: String): String = tags.fold(text)((open, close) => OpenAIChatModel.answer(text, open, close))

  private def functionTool(t: ToolSpec): ChatCompletionFunctionTool =
    val params = FunctionParameters.builder().putAllAdditionalProperties(schema(t)).build()
    ChatCompletionFunctionTool.builder()
      .function(FunctionDefinition.builder().name(t.name).description(t.description).parameters(params).build())
      .build()

  private def params(system: SystemPrompt, history: List[Msg], tools: List[ToolSpec]): ChatCompletionCreateParams =
    val b = ChatCompletionCreateParams.builder().model(modelId).addSystemMessage(system)
    b.streamOptions(ChatCompletionStreamOptions.builder().includeUsage(true).build())
    val fragment = styleFragment(thinking = true)
    val effort = if fragment.isDefined then None else requestEffort(thinking = true).map(ReasoningEffort.of)
    configure(b, thinking = true, fragment, effort)
    tools.foreach(t => b.addTool(functionTool(t)))
    if searches(tools) then b.webSearchOptions(ChatCompletionCreateParams.WebSearchOptions.builder().build())
    def addUserContent(text: String, images: List[ImageInput]): Unit =
      if images.isEmpty then b.addUserMessage(text)
      else
        val parts = List.newBuilder[ChatCompletionContentPart]
        if text.nonEmpty then
          parts += ChatCompletionContentPart.ofText(ChatCompletionContentPartText.builder().text(text).build())
        images.foreach: img =>
          parts += ChatCompletionContentPart.ofImageUrl(
            ChatCompletionContentPartImage.builder()
              .imageUrl(ChatCompletionContentPartImage.ImageUrl.builder().url(img.dataUri).build())
              .build()
          )
        b.addMessage(
          ChatCompletionUserMessageParam.builder().contentOfArrayOfContentParts(parts.result().asJava).build()
        )
    @tailrec
    def append(remaining: List[Msg]): Unit = remaining match
      case Nil => ()
      case Msg.User(text, images) :: rest =>
        addUserContent(text, images)
        append(rest)
      case (msg: (Msg.Continuation | Msg.Monitor)) :: rest =>
        msg.userText.foreach(b.addUserMessage)
        append(rest)
      case Msg.ToolResults(results) :: rest =>
        results.foreach: r =>
          b.addMessage(ChatCompletionToolMessageParam.builder().toolCallId(r.callId).content(r.output).build())
        val toolImages = results.flatMap(_.images)
        if toolImages.isEmpty then append(rest)
        else
          // Chat Completions `tool` messages accept text only; follow the tool batch with a
          // user message carrying the inspected images (coalescing with an immediately following
          // user-role message when present to keep role alternation clean on strict gateways).
          val header = "[Attached image(s) from the tool call above]"
          rest match
            case Msg.User(nextText, nextImages) :: after =>
              addUserContent(List(header, nextText).filter(_.nonEmpty).mkString("\n\n"), toolImages ++ nextImages)
              append(after)
            case (next: (Msg.Continuation | Msg.Monitor)) :: after =>
              val nextText = next.userText.getOrElse("")
              addUserContent(List(header, nextText).filter(_.nonEmpty).mkString("\n\n"), toolImages)
              append(after)
            case _ =>
              addUserContent(header, toolImages)
              append(rest)
      case (first: Msg.Assistant) :: rest =>
        replay[ChatCompletionAssistantMessageParam](first.native) match
          case Some(turn) =>
            b.addMessage(turn)
            append(rest)
          case None =>
            val (more, after) = rest.span:
              case Msg.Assistant(_, _, n) => replay[ChatCompletionAssistantMessageParam](n).isEmpty
              case _ => false
            val batch = first :: more.collect { case next: Msg.Assistant => next }
            val fullText = Providers.joinBlocks(batch.map(_.text))
            val allCalls = batch.flatMap(_.toolCalls)
            val ab = ChatCompletionAssistantMessageParam.builder()
            if fullText.nonEmpty then ab.content(fullText)
            allCalls.foreach: c =>
              val function =
                ChatCompletionMessageFunctionToolCall.Function.builder().name(c.name).arguments(c.arguments).build()
              ab.addToolCall(ChatCompletionMessageFunctionToolCall.builder().id(c.id).function(function).build())
            // A resumed pause leaves an empty assistant turn behind; without its native
            // form (a restored session) there is nothing to send for it.
            if fullText.nonEmpty || allCalls.nonEmpty then b.addMessage(ab.build())
            append(after)
    append(history)
    b.build()

  private def messageText(msg: Option[ChatCompletionMessage]): String =
    answer(msg.flatMap(m => m.content().toScala.filter(_.nonEmpty).orElse(m.refusal().toScala)).getOrElse(""))

  private def extract(c: ChatCompletion, extras: Map[Long, JsonValue]): Completion =
    val choice = c.choicesOrThrow().asScala.headOption
    val msg = choice.map(_.messageOrThrow())
    val text = messageText(msg)
    val calls = msg.flatMap(_.toolCalls().toScala).map(_.asScala.toList).getOrElse(Nil).flatMap: tc =>
      tc.function().toScala.map: f =>
        val function = f.functionOrThrow()
        ToolCall(f.idOrThrow(), function.nameOrThrow(), function.argumentsOrThrow())
    val stop = choice.map(_.finishReasonOrThrow().toString.toLowerCase(Locale.ROOT)).getOrElse("stop")
    val native = msg.map(m => NativeTurn(providerKey, ref, OpenAIChatModel.replayable(m.toParam(), text, extras)))
    Completion(text, calls, native, usageOf(c), stop, CompletionStop.fromReason(stop))

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    withWebSearchFallback(tools, sink): sink =>
      val feed = OpenAIChatModel.ChunkFeed()
      val split = tags.map((open, close) => OpenAIChatModel.TagSplitter(open, close))
      def show(parts: List[(Boolean, String)]) =
        parts.foreach((thinking, t) => if thinking then sink.thinking(t) else sink.text(t))
      val completions: ChatCompletionServiceAsync = ChatCompletionServiceAsyncImpl(streamingClientOptions)
      val stream = completions.createStreaming(params(system, history, tools))
      ModelRequest.awaitStream(() => stream.close()):
        val subscribed = stream.subscribe: chunk =>
          if cancelled() then throw CancelledException()
          if feed.accumulate(chunk) then
            chunk.choicesOrThrow().asScala.headOption.foreach: choice =>
              val delta = choice.deltaOrThrow()
              // Reasoning is not part of the official schema: DeepSeek sends `reasoning_content`,
              // OpenRouter `reasoning`. A mixed chunk ends reasoning before starting the answer.
              OpenAIChatModel.reasoningDelta(delta).foreach(sink.thinking)
              delta.content().toScala.filter(_.nonEmpty).foreach: text =>
                split.fold(sink.text(text))(s => show(s.push(text)))
              delta.refusal().toScala.filter(_.nonEmpty).foreach(sink.text)
        subscribed.onCompleteFuture()
      split.foreach(s => show(s.finish()))
      feed.partialCompletion.map(c => c.copy(text = answer(c.text)))
        .getOrElse(extract(feed.completion(), feed.toolExtras))

  private def usageOf(c: ChatCompletion): TokenUsage =
    OpenAIChatModel.usageOf(c.usage().toScala)

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    val fragment = styleFragment(thinking)
    val initialEffort = if fragment.isDefined then None else requestEffort(thinking).map(ReasoningEffort.of)
    def request(effort: Option[ReasoningEffort]): ChatCompletion =
      val b = ChatCompletionCreateParams.builder().model(modelId)
      system.foreach(b.addSystemMessage)
      b.addUserMessage(prompt)
      configure(b, thinking, fragment, effort)
      val completions: ChatCompletionService = ChatCompletionServiceImpl(clientOptions)
      completions.create(b.build())
    val c = withEffortFallback(thinking, initialEffort)(request)
    Reply(messageText(c.choicesOrThrow().asScala.headOption.map(_.messageOrThrow())), usageOf(c))

object OpenAIChatModel:
  private val ReasoningFields = List("reasoning_content", "reasoning")

  private def reasoningDelta(delta: ChatCompletionChunk.Choice.Delta): Option[String] =
    val props = delta._allProperties()
    var found: Option[String] = None
    var remaining = ReasoningFields
    while found.isEmpty && remaining.nonEmpty do
      val raw = props.get(remaining.head)
      if raw != null then found = raw.asString().toScala.filter(_.nonEmpty)
      remaining = remaining.tail
    found
  /** An assistant turn as it is sent again: its answer `text`, without reasoning written
    * between tags. A turn of only tool calls has no text, and the SDK writes absent fields
    * as `null`, which Gemini refuses where it expects a string: they are left out. Each call
    * gets back the `extra_content` its stream carried (Gemini's thought signature, which
    * Gemini requires with the call). */
  private[atc] def replayable(
    turn: ChatCompletionAssistantMessageParam,
    text: String,
    extras: Map[Long, JsonValue],
  ): ChatCompletionAssistantMessageParam =
    def absent[T]: JsonField[T] = JsonMissing.of().asInstanceOf[JsonField[T]]
    val b = turn.toBuilder()
    if text.nonEmpty then b.content(text) else b.content(absent)
    if turn._refusal().isNull then b.refusal(absent)
    if turn._audio().isNull then b.audio(absent)
    // The SDK deprecates the legacy `function_call` field but still copies it from a response as `null`.
    (if turn._functionCall().isNull then b.functionCall(absent)): @nowarn("cat=deprecation")
    turn.toolCalls().toScala.foreach: calls =>
      val restored = calls.asScala.toList.zipWithIndex.map: (call, i) =>
        val withExtra =
          for extra <- extras.get(i.toLong); f <- call.function().toScala
          yield ChatCompletionMessageToolCall.ofFunction(f.toBuilder().putAdditionalProperty(
            "extra_content",
            extra
          ).build())
        withExtra.getOrElse(call)
      b.toolCalls(restored.asJava)
    b.build()

  private def usageOf(usage: Option[CompletionUsage]): TokenUsage =
    usage.fold(TokenUsage()): u =>
      val cached = u.promptTokensDetails().toScala.flatMap(_.cachedTokens().toScala).map(_.longValue).getOrElse(0L)
      TokenUsage(u.promptTokensOrThrow(), u.completionTokensOrThrow(), cached)

  /** Splits streamed text into reasoning, between `open` and `close`, and answer. A tag
    * may arrive split across chunks, so a tail that could begin one waits for the next. */
  private[atc] final class TagSplitter(open: String, close: String):
    require(open.nonEmpty && close.nonEmpty, "Reasoning tags must be non-empty")
    private var inside = false
    private var held = ""

    /** The parts of the text so far that are decided, each `true` when it is reasoning. */
    def push(text: String): List[(Boolean, String)] =
      val parts = List.newBuilder[(Boolean, String)]
      val combined = if held.isEmpty then text else held + text
      var pos = 0
      var more = true
      while more do
        val tag = if inside then close else open
        val at = combined.indexOf(tag, pos)
        if at >= 0 then
          if at > pos then parts += inside -> combined.substring(pos, at)
          pos = at + tag.length
          inside = !inside
        else
          val remaining = combined.length - pos
          var keep = (tag.length - 1).min(remaining)
          while keep > 0 && !combined.regionMatches(combined.length - keep, tag, 0, keep) do
            keep -= 1
          val emitEnd = combined.length - keep
          if emitEnd > pos then parts += inside -> combined.substring(pos, emitEnd)
          held = if keep == 0 then "" else combined.substring(emitEnd)
          more = false
      parts.result()

    /** What was held back, once the stream has ended. */
    def finish(): List[(Boolean, String)] =
      val last = Option.when(held.nonEmpty)(inside -> held).toList
      held = ""
      last

  /** The answer in `text`: what is not between `open` and `close`. */
  private[atc] def answer(text: String, open: String, close: String): String =
    val split = TagSplitter(open, close)
    (split.push(text) ++ split.finish()).collect { case (false, part) => part }.mkString

  /** Feeds a stream's chunks to the SDK accumulator, which takes the finish chunk and then at
    * most one choice-less chunk, carrying the usage. Providers put the usage on the finish chunk,
    * in a later chunk or in both, so the last usage seen is fed once, when the completion is
    * taken, and chunks the accumulator would refuse are dropped. One choice per completion is
    * assumed (the request never sets `n`). Tool-call fragments without an `index` (Gemini's)
    * are numbered ([[numbered]]). */
  private[atc] final class ChunkFeed:
    private val acc = ChatCompletionAccumulator.create()
    private var finished = false
    private var usageApplied = false
    private var usage: Option[CompletionUsage] = None
    private var last: Option[ChatCompletionChunk] = None
    private val text = StringBuilder()
    /** The tool calls the stream has numbered so far. */
    private var calls = 0L
    private val extras = mutable.Map[Long, JsonValue]()

    /** Whether this chunk contributes a delta; ignored chunks must not reach the display either. */
    def accumulate(chunk: ChatCompletionChunk): Boolean =
      val reported = chunk.usage().toScala
      reported.foreach(u => usage = Some(u))
      val choices = chunk.choicesOrThrow().asScala
      if choices.nonEmpty && !finished then
        last = Some(chunk)
        val delta = choices.head.deltaOrThrow()
        delta.content().toScala.foreach(text.append(_))
        delta.refusal().toScala.foreach(text.append(_))
        // The usage is fed to the accumulator once, after the choices; a chunk without it is passed as it is.
        val fragments = numbered(chunk)
        acc.accumulate(
          if reported.isEmpty then fragments
          else fragments.toBuilder().usage(java.util.Optional.empty[CompletionUsage]()).build()
        )
        finished = choices.exists(_.finishReason().isPresent)
        true
      else false

    /** `chunk` with every tool-call fragment numbered: one without an `index` starts the
      * next call when it has an id, and continues the last one otherwise. Each call's
      * `extra_content` is kept on the way ([[toolExtras]]). */
    private def numbered(chunk: ChatCompletionChunk): ChatCompletionChunk =
      val rawChoices = chunk.choicesOrThrow()
      var hasToolCalls = false
      var idx = 0
      while idx < rawChoices.size() && !hasToolCalls do
        val tc = rawChoices.get(idx).deltaOrThrow().toolCalls()
        if tc.isPresent && !tc.get().isEmpty then hasToolCalls = true
        idx += 1
      if !hasToolCalls then chunk
      else
        // `asKnown`: Gemini's fragments may lack the field or carry it as null.
        def index(f: ChatCompletionChunk.Choice.Delta.ToolCall) = f._index().asKnown().toScala
        val choices = rawChoices.asScala.toList
        val renumbered = choices.map: choice =>
          val delta = choice.deltaOrThrow()
          val fragments = delta.toolCalls().toScala.map(_.asScala.toList).getOrElse(Nil)
          val fixed = fragments.map: f =>
            val (i, numberedFragment) = index(f) match
              case Some(i) => (i.longValue, f)
              case None =>
                if f.id().isPresent || calls == 0 then calls += 1
                (calls - 1, f.toBuilder().index(calls - 1).build())
            calls = calls.max(i + 1)
            Option(f._allProperties().get("extra_content")).filterNot(_.isNull).foreach(extra => extras(i) = extra)
            numberedFragment
          if fragments.lazyZip(fixed).forall(_ eq _) then choice
          else choice.toBuilder().delta(delta.toBuilder().toolCalls(fixed.asJava).build()).build()
        if choices.lazyZip(renumbered).forall(_ eq _) then chunk
        else chunk.toBuilder().choices(renumbered.asJava).build()

    /** Each call's `extra_content`, by number: Gemini's thought signature, which the
      * accumulator drops and Gemini requires back with the call. */
    def toolExtras: Map[Long, JsonValue] = extras.toMap

    /** A clean EOF or [DONE] without finish_reason does not confirm that any tool call is complete. */
    def partialCompletion: Option[Completion] =
      Option.when(!finished)(Completion.incomplete(text.toString, usageOf(usage)))

    /** The accumulated completion, with the usage if any was reported; throws when the
      * stream ended before its finish chunk. */
    def completion(): ChatCompletion =
      if finished && !usageApplied then
        usageApplied = true
        for u <- usage; c <- last do
          acc.accumulate(c.toBuilder().choices(java.util.List.of[ChatCompletionChunk.Choice]()).usage(u).build())
      acc.chatCompletion()
