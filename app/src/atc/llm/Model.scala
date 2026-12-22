package atc.llm

import atc.config.{ModelSpec, ProviderConfig}

import java.util.Locale

import scala.util.Using

/** A tool the model may call. `parametersJson` is a JSON Schema object. */
final case class ToolSpec(name: String, description: String, parametersJson: String):
  /** Parsed JSON Schema object, cached across rounds so provider encoders do not re-parse every turn. */
  lazy val parameters: ujson.Obj = ujson.read(parametersJson).obj

final case class ToolCall(id: String, name: String, arguments: String)

/** An image attached to a user message or returned by a tool call.
  * `data` is raw base64 (without a `data:` URI prefix); `mediaType` is one of
  * `image/png`, `image/jpeg`, `image/gif`, or `image/webp`. */
final case class ImageInput(
  mediaType: String,
  data: String,
  label: String = "",
  width: Int = 0,
  height: Int = 0,
  byteSize: Int = 0,
):
  /** `data:<mediaType>;base64,<data>` URI for OpenAI APIs and webview previews. */
  def dataUri: String = s"data:$mediaType;base64,$data"

  /** Compact metadata description used in saved sessions, compaction transcripts, and notices
    * (never embeds raw base64 bytes). */
  def placeholder: String =
    val parts = List(
      Option(label).map(_.trim).filter(_.nonEmpty),
      Some(mediaType),
      Option.when(width > 0 && height > 0)(s"${width}x${height}"),
    ).flatten
    s"[image: ${parts.mkString(", ")}]"

  /** Label, media type, dimensions, and byte size, as `/image` lists a staged image and the
    * agent's `Image` values print. */
  def description: String =
    val dims = if width > 0 && height > 0 then s", ${width}x${height}" else ""
    val size = if byteSize > 0 then s", ${Images.formatBytes(byteSize.toLong)}" else ""
    s"$label ($mediaType$dims$size)"

  /** Rough vision token estimate for context window accounting (~`(w * h) / 750`, bounded to
    * `[85, 1600]`, or `1000` when dimensions are unknown). */
  def estimatedTokens: Long =
    if width > 0 && height > 0 then ((width.toLong * height.toLong + 749L) / 750L).max(85L).min(1600L)
    else 1000L

object ImageInput:
  /** Combine `text` with metadata placeholders for `images`, omitting empty parts. */
  def withPlaceholders(
    text: String,
    images: List[ImageInput],
    separator: String = "\n\n",
    imageSeparator: String = "\n",
  ): String =
    if images.isEmpty then text
    else
      val summary = images.map(_.placeholder).mkString(imageSeparator)
      if text.isEmpty then summary else s"$text$separator$summary"

final case class ToolResult(
  callId: String,
  output: String,
  isError: Boolean,
  /** Local scheduling flag: return to the model before executing more calls from this batch. */
  needsReplan: Boolean = false,
  /** Images inspected by the tool (e.g. via `viewImage`), sent alongside `output`. */
  images: List[ImageInput] = Nil,
)

/** Provider-native replay data for an assistant turn (e.g. Anthropic content
  * blocks including server web-search results, OpenAI Responses output
  * items). Reused only by the exact model endpoint that produced it; another
  * model using the same wire protocol rebuilds the turn from the neutral
  * fields. This matters for model-bound data such as encrypted reasoning. */
final case class NativeTurn(providerKey: String, modelRef: String, payload: Any):
  def isFor(key: String, ref: String): Boolean = providerKey == key && modelRef == ref

  /** Cache the rendered size of `payload`. The context-window estimator revisits
    * every retained message before each request, and a Responses reasoning payload
    * can be tens of kilobytes. Rendering it on every round would make estimation
    * quadratic over a session; the immutable payload makes this cached value exact. */
  lazy val payloadChars: Int = String.valueOf(payload).length

/** Provider-neutral conversation history. */
enum Msg:
  case User(text: String, images: List[ImageInput] = Nil)
  case Assistant(text: String, toolCalls: List[ToolCall], native: Option[NativeTurn])
  case ToolResults(results: List[ToolResult])
  /** Internal user-role message asking a provider to continue a response that
    * hit its output limit. Kept distinct from real user input for prediction,
    * context-cut boundaries and transcript accounting. */
  case Continuation(text: String)
  /** Background monitor message delivered as a user-role turn. Kept distinct
    * from [[User]] so untrusted monitor data never fuses with user steering,
    * feeds next-input prediction as `User:`, or forms a user-exchange boundary. */
  case Monitor(text: String)

  /** The text of a user-role message (`User`, `Continuation`, or `Monitor`), or `None` for assistant/tool messages. */
  def userText: Option[String] = this match
    case Msg.User(text, _) => Some(text)
    case Msg.Continuation(text) => Some(text)
    case Msg.Monitor(text) => Some(text)
    case _ => None

  /** Images attached to a [[User]] message, or empty for all other message kinds. */
  def userImages: List[ImageInput] = this match
    case Msg.User(_, images) => images
    case _ => Nil

final case class TokenUsage(input: Long = 0, output: Long = 0, cacheRead: Long = 0):
  def +(o: TokenUsage): TokenUsage = TokenUsage(input + o.input, output + o.output, cacheRead + o.cacheRead)

/** Why a provider stopped producing the current assistant turn.
  *
  * Tool calls are orthogonal: a [[Complete]] response may contain calls for the
  * agent to run. [[Resume]] means the provider paused after server-side work;
  * [[Truncated]] means an output limit cut the response and a user-role bridge
  * is needed before resuming. Calls on resumable or blocked responses are not
  * safe to execute. [[Incomplete]] means the stream ended without a finish marker;
  * its partial text may be continued, but it cannot authorize tool execution. */
enum CompletionStop:
  case Complete
  case Resume
  case Truncated
  case Incomplete
  case Blocked

object CompletionStop:
  private val ResumeReasons = Set("pause_turn")
  /** `model_context_window_exceeded` (Anthropic, Claude Code) cuts the answer where the
    * context window ends, as an output limit does. */
  private val TruncatedReasons = Set("length", "max_tokens", "max_output_tokens", "model_context_window_exceeded")
  private val BlockedReasons = Set("content_filter", "refusal")

  /** Normalize a provider's raw reason at the adapter boundary. */
  def fromReason(reason: String): CompletionStop =
    val normalized = reason.trim.toLowerCase(Locale.ROOT).replace('-', '_')
    if ResumeReasons.contains(normalized) then CompletionStop.Resume
    else if TruncatedReasons.contains(normalized) then CompletionStop.Truncated
    else if BlockedReasons.contains(normalized) then CompletionStop.Blocked
    else CompletionStop.Complete

  /** As [[fromReason]], where the adapter also identified a server-side pause from the
    * response's shape (it ended in a server tool call): a complete-looking stop is a pause. */
  def fromReason(reason: String, paused: Boolean): CompletionStop = fromReason(reason) match
    case CompletionStop.Complete if paused => CompletionStop.Resume
    case other => other

final case class Completion(
  text: String,
  toolCalls: List[ToolCall],
  native: Option[NativeTurn],
  usage: TokenUsage,
  stopReason: String,
  stop: CompletionStop,
  /** Single-request context input tokens for calibration when `usage.input` aggregates multiple
    * internal rounds (such as multi-search or multi-tool CLI turns). `None` uses `usage.input`. */
  contextInput: Option[Long] = None,
  /** Whether `calibrationInput` reflects a single request's context size and should update
    * context-window calibration (set `false` when `usage.input` is a cumulative multi-round total). */
  calibrateContext: Boolean = true,
):
  def calibrationInput: Option[Long] = Option.when(calibrateContext)(contextInput.getOrElse(usage.input))

object Completion:
  /** A completion whose provider stream ended without a terminal finish marker; partial text
    * is retained for continuation, while any partial tool calls are discarded. */
  def incomplete(text: String, usage: TokenUsage = TokenUsage()): Completion =
    Completion(text, Nil, None, usage, "stream_incomplete", CompletionStop.Incomplete)

type SystemPrompt = String

/** What a one-shot [[ChatModel.simple]] call returned, with what it cost. */
final case class Reply(text: String, usage: TokenUsage)

/** Thrown when the user cancels a streaming completion. */
final class CancelledException extends RuntimeException("cancelled")

/** Where a streaming completion reports progress. */
trait StreamSink:
  /** A piece of the answer text. */
  def text(delta: String): Unit
  /** Out-of-band note ("web search"); the empty string marks a new text block. */
  def note(text: String): Unit
  /** A piece of the model's reasoning, when the provider streams it. */
  def thinking(delta: String): Unit

object StreamSink:
  def apply(
    onText: String => Unit,
    onNote: String => Unit = _ => (),
    onThinking: String => Unit = _ => ()
  ): StreamSink =
    new StreamSink:
      def text(delta: String): Unit = onText(delta)
      def note(t: String): Unit = onNote(t)
      def thinking(delta: String): Unit = onThinking(delta)

trait ChatModel extends AutoCloseable:
  /** Release provider resources when the application closes. */
  override def close(): Unit = ()
  /** Alias from the config. */
  def alias: String
  /** The name that identifies this model unambiguously (`provider/alias`). */
  def ref: String = alias
  def modelId: String
  /** The wire protocol, matched together with [[ref]] against [[NativeTurn]]
    * when replaying a turn. */
  def providerKey: String
  def webSearch: Boolean
  /** Turn the provider's web search on or off for later requests, when the
    * config's setting changes during the session. */
  def useWebSearch(on: Boolean): Unit = ()
  /** The context window in tokens, when the config states it (`contextWindow`). */
  def contextWindow: Option[Int] = None
  /** Configured maximum output tokens, when the adapter sends one. Context
    * fitting reserves at least this much room for the answer. */
  def maxOutputTokens: Option[Int] = None
  /** The efforts [[effort]] may be set to; empty when the model takes no effort parameter. */
  def efforts: List[String] = Nil
  /** The effort the model's config sets (`reasoning`); `None` sends no effort. */
  def defaultEffort: Option[String] = None
  /** The reasoning effort later requests ask for, one of [[efforts]]; `None`
    * sends no effort. Starts as [[defaultEffort]]; `/effort` switches it. */
  @volatile var effort: Option[String] = None
  /** Whether this model supports next-input prediction (disabled for synthetic test models). */
  def supportsPrediction: Boolean = true

  /** One agent step. Streams text, notes and reasoning to `sink`;
    * `cancelled` is polled between events. */
  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion

  /** One-shot completion without tools or streaming. `thinking = false` asks
    * the model not to reason (Anthropic: thinking disabled; OpenAI: the lowest
    * reasoning effort the model accepts), for small side questions such as the
    * next-input prediction where speed matters more than depth; `true` uses
    * the model's configured settings. */
  def simple(system: Option[String], prompt: String, thinking: Boolean = true): Reply

object ChatModel:
  /** Re-evaluate hidden names at process launch as cached clients can survive a config reload. */
  def create(spec: ModelSpec, hiddenEnv: => Set[String] = Set.empty): ChatModel =
    ProviderConfig.canonicalApi(spec.api) match
      case Some("anthropic") => AnthropicModel(spec)
      case Some("openai-responses") => OpenAIResponsesModel(spec)
      case Some("openai") => OpenAIChatModel(spec)
      case Some("chatgpt") => ChatGPTModel(spec, ChatGPTAuth.default)
      case Some("claude-code") => ClaudeCodeModel(spec, hiddenEnv)
      case Some("antigravity") => AntigravityModel(spec, hiddenEnv)
      case Some("echo") => EchoModel(spec.alias, spec.ref, spec.settings.contextWindow.map(_.toInt))
      case _ => throw IllegalArgumentException(
          s"Unknown api '${spec.api.trim}' for provider '${spec.provider}' (expected ${ProviderConfig.apiNames})"
        )

  /** The models a provider's endpoint lists (`provider` has an empty alias and
    * model id), each as a spec named by its model id. */
  def listModels(provider: ModelSpec, hiddenEnv: Set[String] = Set.empty): List[ModelSpec] =
    Using.resource(create(provider, hiddenEnv)):
      case m: SpecModel => m.listModels()
      case _ => Nil
