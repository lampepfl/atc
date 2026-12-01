package atc.llm

import atc.Debug
import atc.config.{ModelConfig, ModelSpec}

import java.util.Locale
import java.util.concurrent.atomic.AtomicBoolean
import scala.reflect.ClassTag
import scala.util.control.NonFatal

/** Shared behavior for provider adapters backed by a [[ModelSpec]]: naming,
  * per-model settings, context and output limits, and web-search fallback.
  *
  * @param knownEfforts effort levels the provider's API accepts when the model
  *   config does not specify its own list. */
private[llm] abstract class SpecModel(val spec: ModelSpec, knownEfforts: List[String]) extends ChatModel:
  val alias: String = spec.alias
  override val ref: String = spec.ref
  val modelId: String = spec.modelId
  protected val settings: ModelConfig = spec.settings
  override def contextWindow: Option[Int] = settings.contextWindow.map(_.toInt)
  override val maxOutputTokens: Option[Int] = settings.maxTokens
  override val efforts: List[String] = settings.efforts.getOrElse(knownEfforts).map(_.toLowerCase(Locale.ROOT))
  override val defaultEffort: Option[String] = settings.reasoning.map(_.toLowerCase(Locale.ROOT))
  effort = defaultEffort

  /** The models the provider's endpoint lists, each as a spec named by its model id. Called on
    * a model whose spec has an empty alias and model id ([[ChatModel.listModels]]). */
  private[atc] def listModels(): List[ModelSpec]

  @volatile private var webSearchOn = settings.webSearch.getOrElse(false)
  /** Set once the provider rejected its web search tool for this model. */
  @volatile private var webSearchRejected = false
  def webSearch: Boolean = webSearchOn && !webSearchRejected
  override def useWebSearch(on: Boolean): Unit = webSearchOn = on

  /** Whether a request offering `tools` carries web search. One that offers none, such as a
    * compaction request, must not search. */
  protected def searches(tools: List[ToolSpec]): Boolean = webSearch && tools.nonEmpty

  /** Run one streaming request. Web search is best effort: when the provider
    * rejects the tool before anything was streamed, this model continues
    * without it and the request is sent again. */
  protected def withWebSearchFallback(tools: List[ToolSpec], sink: StreamSink)(
    request: StreamSink => Completion
  ): Completion =
    if !searches(tools) then request(sink)
    else
      val streamed = AtomicBoolean(false)
      val tracking = StreamSink(
        t => { streamed.set(true); sink.text(t) },
        n => { streamed.set(true); sink.note(n) },
        d => { streamed.set(true); sink.thinking(d) },
      )
      try request(tracking)
      catch
        case NonFatal(e) if !streamed.get() && Providers.isWebSearchRejection(e) =>
          webSearchRejected = true
          Debug.log(s"$ref: the provider rejected web search; continuing without it (${Debug.message(e)})")
          request(sink)

  /** The provider-native form of an assistant turn this model produced, to replay
    * as it was; `None` for a turn of another model or protocol. */
  protected def replay[P: ClassTag](turn: Option[NativeTurn]): Option[P] =
    turn.filter(_.isFor(providerKey, ref)).map(_.payload).collect { case p: P => p }
