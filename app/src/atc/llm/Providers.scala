package atc.llm

import atc.{Debug, Main}
import atc.concurrent.Locks.withLock
import atc.config.{ConfigValidation, ModelConfig, ModelSpec, ProviderConfig}

import com.openai.core.{RequestOptions, Timeout}
import com.openai.core.http.{HttpClient, HttpRequest}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration
import java.util.{Locale, UUID}
import java.util.concurrent.locks.ReentrantLock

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
      if !ConfigValidation.isValidHeaderName(name) || !value.forall(c => c == '\t' || (c >= ' ' && c < 0x7f)) then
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
    * remain in the transcript as compact metadata placeholders. With `maxBytes`, the text stays
    * within that many UTF-8 bytes: the oldest transcript entries are left out first (with a note
    * saying how many), and the latest message keeps its start and end. */
  private[atc] def transcriptWithImages(
    history: List[Msg],
    maxBytes: Option[Int] = None,
  ): (String, List[ImageInput]) = history match
    case List(Msg.User(text, images)) => (fitPrompt(text, maxBytes), images)
    case List(message) =>
      (message.userText.map(fitPrompt(_, maxBytes)).getOrElse(formatTranscript(history, maxBytes)), Nil)
    case _ =>
      val liveImages = history.lastOption match
        case Some(Msg.User(_, images)) => images
        case Some(Msg.ToolResults(results)) => results.flatMap(_.images)
        case _ => Nil
      (formatTranscript(history, maxBytes, omitLastToolImagePlaceholders = liveImages.nonEmpty), liveImages)

  /** `text`, cut in the middle when it exceeds `maxBytes` UTF-8 bytes. */
  private[atc] def fitPrompt(text: String, maxBytes: Option[Int]): String =
    maxBytes.fold(text)(truncateMiddle(text, _))

  /** `text` within `maxBytes` UTF-8 bytes, keeping its start and end around a note of what was left out. */
  private[atc] def truncateMiddle(text: String, maxBytes: Int): String =
    val total = utf8Bytes(text)
    if total <= maxBytes then text
    else
      val room = maxBytes - MarkerReserve
      if room <= 0 then prefixWithin(text, maxBytes.max(0))._1
      else
        val (head, headBytes) = prefixWithin(text, room / 2)
        val (tail, tailBytes) = suffixWithin(text, room - headBytes)
        val omitted = total - headBytes - tailBytes
        s"$head\n\n[... $omitted bytes omitted to fit the prompt size limit ...]\n\n$tail"

  /** Room for the note [[truncateMiddle]] and [[formatTranscript]] insert. */
  private val MarkerReserve = 120

  /** Below this many bytes of room, an older entry is left out rather than cut to a fragment. */
  private val MinPartialEntry = 2000

  private def utf8Bytes(text: String): Int =
    var bytes = 0
    var i = 0
    val n = text.length
    while i < n do
      val cp = text.codePointAt(i)
      bytes += utf8Length(cp)
      i += Character.charCount(cp)
    bytes

  private def utf8Length(codePoint: Int): Int =
    if codePoint < 0x80 then 1 else if codePoint < 0x800 then 2 else if codePoint < 0x10000 then 3 else 4

  /** The longest prefix of `text` within `maxBytes` UTF-8 bytes (and its byte count), never splitting a code point. */
  private def prefixWithin(text: String, maxBytes: Int): (String, Int) =
    var end = 0
    var used = 0
    var full = false
    while !full && end < text.length do
      val cp = text.codePointAt(end)
      val n = utf8Length(cp)
      if used + n > maxBytes then full = true
      else
        used += n
        end += Character.charCount(cp)
    (text.substring(0, end).nn, used)

  /** The longest suffix of `text` within `maxBytes` UTF-8 bytes (and its byte count), never splitting a code point. */
  private def suffixWithin(text: String, maxBytes: Int): (String, Int) =
    var start = text.length
    var used = 0
    var full = false
    while !full && start > 0 do
      val cp = text.codePointBefore(start)
      val n = utf8Length(cp)
      if used + n > maxBytes then full = true
      else
        used += n
        start -= Character.charCount(cp)
    (text.substring(start).nn, used)

  private def formatTranscript(
    history: List[Msg],
    maxBytes: Option[Int] = None,
    omitLastToolImagePlaceholders: Boolean = false,
  ): String =
    val latest = history.lastOption.flatMap(_.userText)
    val earlier = if latest.isDefined then history.init else history
    val lastIdx = earlier.length - 1
    val entries = earlier.zipWithIndex.flatMap: (msg, idx) =>
      msg match
        case Msg.User(text, images) => List(s"[user]\n${ImageInput.withPlaceholders(text, images)}")
        case Msg.Continuation(text) => List(s"[user]\n$text")
        case Msg.Monitor(text) => List(s"[monitor]\n$text")
        case Msg.Assistant(text, calls, _) =>
          Option.when(text.nonEmpty)(s"[assistant]\n$text").toList ++
            calls.map(c => s"[tool call ${c.name}, id ${c.id}]\n${c.arguments}")
        case Msg.ToolResults(results) =>
          val includePlaceholders = !(omitLastToolImagePlaceholders && idx == lastIdx)
          results.map: r =>
            val body = if includePlaceholders then ImageInput.withPlaceholders(r.output, r.images) else r.output
            s"[tool result, id ${r.callId}${if r.isError then ", error" else ""}]\n$body"
    val ending = latest match
      case Some(text) if text.nonEmpty => s"[user, the latest message]\n$text"
      case Some(_) => "[user, the latest message]\n[See attached image(s)]"
      case None => "Continue from where the transcript ends."
    val full = (TranscriptIntro :: (entries :+ ending)).mkString("\n\n")
    maxBytes match
      case Some(limit) if utf8Bytes(full) > limit => fitTranscript(entries, ending, limit)
      case _ => full

  /** The transcript within `maxBytes`: the intro, a note of how many older entries were left out,
    * the newest entries that fit (the oldest of them possibly cut in the middle), and the ending,
    * which holds the latest message and comes first. Some CLIs (`agy`) silently cut an over-long
    * prompt's end, which would drop the recent history and the latest message instead. */
  private def fitTranscript(entries: List[String], ending: String, maxBytes: Int): String =
    val sep = 2
    val frame = utf8Bytes(TranscriptIntro) + sep + MarkerReserve + sep
    val fittedEnding = truncateMiddle(ending, maxBytes - frame)
    @scala.annotation.tailrec
    def keep(older: List[String], kept: List[String], room: Int): List[String] = older match
      case newest :: rest =>
        val size = utf8Bytes(newest) + sep
        if size <= room then keep(rest, newest :: kept, room - size)
        else if room - sep >= MinPartialEntry then truncateMiddle(newest, room - sep) :: kept
        else kept
      case Nil => kept
    val kept = keep(entries.reverse, Nil, maxBytes - frame - utf8Bytes(fittedEnding))
    val omitted = entries.size - kept.size
    val note = Option.when(omitted > 0):
      s"[$omitted earlier transcript entries were omitted to fit the prompt size limit]"
    (TranscriptIntro :: note.toList ++ (kept :+ fittedEnding)).mkString("\n\n")

  private val TranscriptIntro =
    "This conversation continues from an earlier session, whose transcript follows. The tool calls in it " +
      "have run and their results are shown; do not run them again."

  /** Lazy, thread-safe holder for a provider client or HTTP pool that is created
    * on first use and released idempotently on [[close]]. */
  private[llm] final class LazyClient[A](open: () => A, shutdown: A => Unit) extends AutoCloseable:
    private val lock = ReentrantLock()
    private var opened: Option[A] = None
    private var closed = false

    def get(): A = lock.withLock:
      if closed then throw IllegalStateException("Client has been closed")
      opened.getOrElse:
        val created = open()
        opened = Some(created)
        created

    def close(): Unit =
      val current = lock.withLock:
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

  /** Normalize provider-reported effort levels, accepting known and unconventional
    * valid effort names while preserving provider order. */
  def validEfforts(levels: IterableOnce[String]): Option[List[String]] =
    val normalized = levels.iterator.flatMap(ModelConfig.normalizeEffort).distinct.toList
    Option.when(normalized.nonEmpty)(normalized)

  /** Normalize a provider-reported default effort level so it is valid and belongs to
    * `efforts` when `efforts` is present. */
  def validDefaultEffort(
    level: Option[String],
    efforts: Option[List[String]],
  ): Option[String] =
    level.flatMap(ModelConfig.normalizeEffort).filter(e => efforts.forall(_.contains(e)))

  /** Request clients share the model's connection pool and executor. SDK cleanup, including
    * garbage collection, must not close these resources; the model owns their lifetime. */
  def borrowed(transport: HttpClient): HttpClient =
    new HttpClient:
      def execute(request: HttpRequest, options: RequestOptions) = transport.execute(request, options)
      def executeAsync(request: HttpRequest, options: RequestOptions) = transport.executeAsync(request, options)
      def close(): Unit = ()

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

  /** The key a client is built with: the configured one, else, against a custom `url` (Ollama,
    * vLLM, LM Studio, ...), a placeholder that such servers ignore. The environment's
    * credentials are for the provider's own API, so the SDK reads them (`None`) only for its
    * default endpoint. `KeyBindings.variables` follows the same rule. */
  def key(spec: ModelSpec): Option[String] = spec.apiKey.orElse(spec.baseUrl.map(_ => "none"))
