package atc.llm

import atc.{Debug, Main}
import atc.config.{ModelSpec, ProviderConfig}

import com.openai.client.{OpenAIClient, OpenAIClientImpl}
import com.openai.core.{ClientOptions, JsonValue, RequestOptions, Timeout}
import com.openai.core.http.{HttpClient, HttpRequest}

import java.io.IOException
import java.time.Duration
import java.util.{Locale, UUID}

/** Settings and client construction shared by the provider adapters. */
private[atc] object Providers:
  /** Generous, because a reasoning model with tools can take many minutes. */
  val RequestTimeout: Duration = Duration.ofMinutes(15)

  /** A streamed answer may take longer than [[RequestTimeout]] in all, so a streaming request has
    * no limit on the whole call. Connecting, and each wait for the next bytes, stay bounded, and
    * Ctrl-C cancels the call. */
  val StreamTimeout: Timeout =
    Timeout.builder().read(RequestTimeout).write(RequestTimeout).request(Duration.ZERO).build()

  /** For listing a provider's models, which a user waits for. */
  val ListTimeout: Duration = Duration.ofSeconds(20)

  /** The instructions of a one-shot call that has none, for the providers that require them. */
  val DefaultInstructions = "Answer the request."

  /** How ATC identifies itself; a configured `User-Agent` header replaces it. */
  lazy val UserAgent: String = s"atc/${Main.Version}"

  /** A random id of the current conversation, what `${ATC_SESSION}` in a
    * provider header stands for. */
  @volatile private var conversationId: String = newId()
  private def newId(): String = UUID.randomUUID().toString

  /** The current conversation id. */
  def conversation: String = conversationId

  /** Start a new conversation id (`/new`, or a resumed session). */
  def newConversation(): Unit = conversationId = newId()

  /** The headers of one request to `spec`'s provider: the user agent, then the
    * configured ones with the conversation id filled in. */
  def headers(spec: ModelSpec): Map[String, String] =
    val defaults =
      if spec.headers.keysIterator.exists(_.equalsIgnoreCase("User-Agent")) then Map.empty[String, String]
      else Map("User-Agent" -> UserAgent)
    val configured = spec.headers.map: (name, value) =>
      name -> (if value == ProviderConfig.SessionRef then conversationId else value)
    // Refused here, by name only. The HTTP library refuses the same ones, but its message
    // quotes the value, which is often a key, and the message goes to the screen and into
    // the conversation.
    for (name, value) <- configured do
      val validName = name.nonEmpty && name.forall(c => c > ' ' && c < 0x7f)
      if !validName || !value.forall(c => c == '\t' || (c >= ' ' && c < 0x7f)) then
        throw IOException(s"The provider header $name is not valid HTTP")
    defaults ++ configured

  private val WebSearchMarkers = List("web_search", "web search", "websearch", "web-search")

  /** Append a distinct assistant text block to `sb`, inserting a blank-line separator
    * when a non-empty block follows an earlier block without an intervening newline. */
  def appendBlock(sb: StringBuilder, block: String): Unit =
    if block.nonEmpty then
      if sb.nonEmpty && sb.charAt(sb.length - 1) != '\n' && block.charAt(0) != '\n' then sb.append("\n\n")
      sb.append(block)

  /** Join distinct assistant text blocks with [[appendBlock]]. */
  def joinBlocks(blocks: IterableOnce[String]): String =
    val sb = StringBuilder()
    blocks.iterator.foreach(appendBlock(sb, _))
    sb.toString

  /** Ends a CLI session when a cancelled request closes it before it finished. */
  private[llm] final class CancelGuard(onCancel: () => Unit) extends AutoCloseable:
    @volatile var finished = false
    def close(): Unit = if !finished then onCancel()

  /** The first message of a new CLI session: the request itself, or the history as a transcript
    * followed by the latest user message. */
  private[atc] def transcript(history: List[Msg]): String = transcriptWithImages(history)._1

  /** As [[transcript]], also returning any live images from the latest user message (or trailing
    * tool results) so a freshly started CLI session still sees them visually, while older images
    * remain in the transcript as compact metadata placeholders. */
  private[atc] def transcriptWithImages(history: List[Msg]): (String, List[ImageInput]) = history match
    case List(Msg.User(text, images)) => (text, images)
    case List(message) => (message.userText.getOrElse(formatTranscript(history)), Nil)
    case _ =>
      val liveImages = history.lastOption match
        case Some(Msg.User(_, images)) => images
        case Some(Msg.ToolResults(results)) => results.flatMap(_.images)
        case _ => Nil
      (formatTranscript(history, omitLastToolImagePlaceholders = liveImages.nonEmpty), liveImages)

  private def withImagePlaceholders(text: String, images: List[ImageInput]): String =
    if images.isEmpty then text
    else List(text, images.map(_.placeholder).mkString("\n")).filter(_.nonEmpty).mkString("\n\n")

  private def formatTranscript(history: List[Msg], omitLastToolImagePlaceholders: Boolean = false): String =
    val latest = history.lastOption.flatMap(_.userText)
    val earlier = if latest.isDefined then history.init else history
    val lastIdx = earlier.length - 1
    val entries = earlier.zipWithIndex.flatMap: (msg, idx) =>
      msg match
        case Msg.User(text, images) => List(s"[user]\n${withImagePlaceholders(text, images)}")
        case Msg.Continuation(text) => List(s"[user]\n$text")
        case Msg.Monitor(text) => List(s"[monitor]\n$text")
        case Msg.Assistant(text, calls, _) =>
          Option.when(text.nonEmpty)(s"[assistant]\n$text").toList ++
            calls.map(c => s"[tool call ${c.name}, id ${c.id}]\n${c.arguments}")
        case Msg.ToolResults(results) =>
          val includePlaceholders = !(omitLastToolImagePlaceholders && idx == lastIdx)
          results.map: r =>
            val body = if includePlaceholders then withImagePlaceholders(r.output, r.images) else r.output
            s"[tool result, id ${r.callId}${if r.isError then ", error" else ""}]\n$body"
    val ending = latest match
      case Some(text) if text.nonEmpty => s"[user, the latest message]\n$text"
      case Some(_) => "[user, the latest message]\n[See attached image(s)]"
      case None => "Continue from where the transcript ends."
    (TranscriptIntro :: (entries :+ ending)).mkString("\n\n")

  private val TranscriptIntro =
    "This conversation continues from an earlier session, whose transcript follows. The tool calls in it " +
      "have run and their results are shown; do not run them again."

  /** Lazy, thread-safe holder for a provider client or HTTP pool that is created
    * on first use and released idempotently on [[close]]. */
  private[llm] final class LazyClient[A](open: () => A, shutdown: A => Unit) extends AutoCloseable:
    private var opened: Option[A] = None
    private var closed = false

    def get(): A = synchronized:
      if closed then throw IllegalStateException("Client has been closed")
      opened.getOrElse:
        val created = open()
        opened = Some(created)
        created

    def close(): Unit =
      val current = synchronized:
        closed = true
        val existing = opened
        opened = None
        existing
      current.foreach(shutdown)

  def httpClient(connect: Duration, read: Duration, write: Duration, request: Duration): okhttp3.OkHttpClient =
    okhttp3.OkHttpClient.Builder().retryOnConnectionFailure(false)
      .followRedirects(false).followSslRedirects(false)
      .connectTimeout(connect).readTimeout(read).writeTimeout(write).callTimeout(request).build()

  /** Release an OkHttp client's dispatcher executor, connection pool, and optional cache. */
  def closeOkHttp(client: okhttp3.OkHttpClient): Unit =
    client.dispatcher.executorService.shutdown()
    client.connectionPool.evictAll()
    Option(client.cache).foreach(_.close())

  /** First non-empty trimmed line of a provider-reported display name. */
  def singleLine(text: String): Option[String] =
    text.linesIterator.nextOption().map(_.trim).filter(_.nonEmpty)

  /** Normalize provider-reported effort levels against `allowed`, preserving order. */
  def validEfforts(levels: IterableOnce[String], allowed: Set[String]): Option[List[String]] =
    val normalized = levels.iterator.map(_.trim.toLowerCase(Locale.ROOT)).filter(allowed.contains).distinct.toList
    Option.when(normalized.nonEmpty)(normalized)

  /** Normalize a provider-reported default effort level so it belongs to `efforts` (or `allowed`). */
  def validDefaultEffort(
    level: Option[String],
    efforts: Option[List[String]],
    allowed: Set[String],
  ): Option[String] =
    level.map(_.trim.toLowerCase(Locale.ROOT)).filter(e => efforts.fold(allowed.contains(e))(_.contains(e)))

  /** Request clients share the model's connection pool and executor. SDK cleanup, including
    * garbage collection, must not close these resources; the model owns their lifetime. */
  def borrowed(transport: HttpClient): HttpClient =
    new HttpClient:
      def execute(request: HttpRequest, options: RequestOptions) = transport.execute(request, options)
      def executeAsync(request: HttpRequest, options: RequestOptions) = transport.executeAsync(request, options)
      def close(): Unit = ()

  /** Whether a 400 or 422 specifically rejects the guessed reasoning-effort setting.
    * Arbitrary bad requests are not retried: that duplicates traffic and can
    * permanently misclassify a model as not supporting effort. */
  def isReasoningEffortRejection(param: Option[String], message: String): Boolean =
    def mentions(value: String): Boolean =
      val s = value.trim.toLowerCase(Locale.ROOT)
      s.contains("reasoning_effort") || s.contains("reasoning.effort") || s.contains("reasoning effort")
    param.exists(p => p.trim.equalsIgnoreCase("reasoning") || mentions(p)) || mentions(message)

  /** Whether a failed request is the provider refusing its web search tool or
    * parameter: a 400 or 422 whose message names it. */
  def isWebSearchRejection(error: Throwable): Boolean =
    Debug.causes(error).exists:
      case e: com.anthropic.errors.AnthropicServiceException => rejectsWebSearch(e.statusCode(), e.getMessage)
      case e: com.openai.errors.OpenAIServiceException => rejectsWebSearch(e.statusCode(), e.getMessage)
      case _ => false

  private def rejectsWebSearch(status: Int, message: String | Null): Boolean =
    val text = Option(message).getOrElse("").toLowerCase(Locale.ROOT)
    (status == 400 || status == 422) && WebSearchMarkers.exists(text.contains)

  /** The body of a `thinking` switch: `{"type": "enabled"}` / `{"type": "disabled"}`. */
  def thinkingSwitch(on: Boolean): JsonValue =
    JsonValue.from(java.util.Map.of("type", if on then "enabled" else "disabled"))

  /** The lowest `reasoning_effort` an OpenAI model accepts, for a call that
    * should not think: `none` from GPT-5.1 on, `minimal` for the GPT-5 family
    * before it, `low` for the o-series and for anything else the config says
    * takes an effort at all. `None` when the model is not known to reason
    * (sending the parameter to such a model is an error). */
  def lowestEffort(modelId: String, configuredEffort: Boolean): Option[String] =
    val id = modelId.toLowerCase(Locale.ROOT)
    if id.matches("^(o[1-9]|.*/o[1-9]).*") then Some("low")
    else if id.matches("^(.*/)?gpt-5\\.[1-9].*") then Some("none")
    else if id.matches("^(.*/)?gpt-5(-.*)?$") then Some("minimal")
    else if configuredEffort then Some("low")
    else None

  /** The key a client is built with: the configured one, else, against a custom `url` (Ollama,
    * vLLM, LM Studio, ...), a placeholder that such servers ignore. The environment's
    * credentials are for the provider's own API, so the SDK reads them (`None`) only for its
    * default endpoint. `KeyBindings.variables` follows the same rule. */
  def key(spec: ModelSpec): Option[String] = spec.apiKey.orElse(spec.baseUrl.map(_ => "none"))

  /** A client for the two OpenAI-shaped providers, with the [[key]] of `spec`. */
  private[llm] def openAiClient(spec: ModelSpec, transport: HttpClient): OpenAIClient =
    val b = ClientOptions.builder().httpClient(transport).timeout(RequestTimeout)
    key(spec).fold(b.fromEnv())(b.apiKey)
    spec.baseUrl.foreach(b.baseUrl)
    OpenAIClientImpl(b.build())
