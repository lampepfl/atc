package atc.llm

import atc.config.{ModelConfig, ModelSpec, Tokens}

import com.openai.core.{ClientOptions, JsonValue, RequestOptions, Timeout}
import com.openai.core.http.HttpClient
import com.openai.errors.{BadRequestException, OpenAIServiceException, UnprocessableEntityException}
import com.openai.services.blocking.{ModelService, ModelServiceImpl}

import java.io.IOException
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

/** Shared by the two OpenAI-shaped adapters (Chat Completions and Responses):
  * the client, the vendor `thinking` switch, and the guessed lowest reasoning
  * effort for non-thinking calls with its one-time fallback. */
private[llm] abstract class OpenAIShapedModel(spec: ModelSpec) extends SpecModel(spec, ModelConfig.ReasoningEfforts):
  // Build official SDK services directly from `ClientOptions` rather than `OpenAIClientImpl`
  // so ProGuard can prune the dozens of unused SDK endpoint trees (`beta`, `admin`, `realtime`, ...).
  private final case class Connection(options: ClientOptions, http: okhttp3.OkHttpClient)
  private val connections = Providers.LazyClient(openConnection, _.options.close())

  private def openConnection(): Connection =
    val timeout = Timeout.builder().request(Providers.RequestTimeout).build()
    val plain = Providers.httpClient(timeout.connect(), timeout.read(), timeout.write(), timeout.request())
    // The provider's headers go on every request, model lists included, before the authorization.
    // One OkHttp refuses fails the call as an `IOException`: any other exception from an
    // asynchronous call is thrown again on OkHttp's dispatcher thread.
    val headers: okhttp3.Interceptor = chain =>
      val request = chain.request().newBuilder()
      for (name, value) <- Providers.headers(spec) do
        try request.header(name, value)
        catch case _: IllegalArgumentException => throw IOException(s"The provider header $name is not valid HTTP")
      chain.proceed(request.build())
    val http = (headers :: authorization.toList).foldLeft(plain.newBuilder())(_.addInterceptor(_)).build()
    Connection(OpenAIShapedModel.clientOptions(spec, com.openai.client.okhttp.OkHttpClient(http)), http)

  protected def clientOptions: ClientOptions = connections.get().options
  /** The model's HTTP client, for requests the SDK does not make. */
  protected def http: okhttp3.OkHttpClient = connections.get().http
  /** Authorizes every request when the provider's credential is not a fixed key. */
  protected def authorization: Option[okhttp3.Interceptor] = None

  /** A tool's parameter schema as the members of the SDK's parameters object. */
  protected def schema(t: ToolSpec): java.util.Map[String, JsonValue] =
    t.parameters.value.map((k, v) => k -> JsonValue.from(SdkJson.toJava(v))).asJava

  protected def streamingClientOptions: ClientOptions =
    val current = connections.get()
    val transport = com.openai.client.okhttp.OkHttpClient(ModelRequest.scopedHttpClient(current.http))
    current.options.toBuilder().httpClient(Providers.borrowed(transport)).timeout(Providers.StreamTimeout).build()

  override def close(): Unit = connections.close()

  /** Set once the model rejected the reasoning-effort parameter: it takes no such parameter. */
  @volatile private var effortRejected = false

  /** The reasoning effort a request sends: the current [[effort]] for a thinking
    * call. A non-thinking call sends the lowest effort the model takes when
    * guessing one makes sense: the model is known to reason, has no `thinking`
    * switch, and has not rejected the parameter. */
  protected def requestEffort(thinking: Boolean): Option[String] =
    if thinking then effort
    else if effortRejected || settings.thinking.isDefined then None
    else
      settings.efforts match
        case Some(supported) =>
          ModelConfig.ReasoningEfforts.find(supported.contains).orElse(supported.headOption)
        case None => OpenAIShapedModel.lowestEffort(modelId, effort.isDefined)

  /** `thinking: {"type": "enabled"|"disabled"}`, the switch of the
    * OpenAI-compatible vendors that have one (DeepSeek, GLM, Kimi, MiniMax).
    * Sent only when the config sets `thinking` for the model: OpenAI itself
    * rejects the parameter. A non-thinking call always says `disabled`. */
  protected def thinkingSwitch(thinking: Boolean): Option[JsonValue] =
    settings.thinking.map(on => OpenAIShapedModel.thinkingSwitch(thinking && on))

  /** `GET /models`. Besides the id, reads the context window that OpenRouter
    * (`context_length`), vLLM (`max_model_len`) and DeepSeek (`context_window`) report,
    * the `name` OpenRouter and DeepSeek give, and the efforts DeepSeek lists with its
    * default. A reported output limit is not taken: it would be sent with every request
    * and reserved from the window. A model that says it does not answer in text is left out. */
  private[atc] def listModels(): List[ModelSpec] =
    val options = RequestOptions.builder().timeout(Providers.ListTimeout).build()
    val models: ModelService = ModelServiceImpl(clientOptions)
    models.list(options).items().asScala.toList.filter(OpenAIShapedModel.answersInText).map: m =>
      // Gemini's compatible list names models `models/<id>`; its chat endpoint takes the bare id.
      val id = m.idOrThrow().stripPrefix("models/")
      val extra = m._allProperties().asScala
      def number(key: String) = extra.get(key).flatMap(_.asNumber().toScala).map(_.longValue)
      val window =
        number("context_length").orElse(number("max_model_len")).orElse(number("context_window")).flatMap(Tokens.from)
      val name = extra.get("name").flatMap(_.asString().toScala).flatMap(Providers.singleLine)
      val effort = extra.get("effort").flatMap(_.asObject().toScala).map(_.asScala)
      val efforts = effort.flatMap(_.get("supported_levels")).flatMap(_.asArray().toScala)
        .flatMap(levels => Providers.validEfforts(levels.asScala.flatMap(_.asString().toScala)))
      val reasoning = Providers.validDefaultEffort(
        effort.flatMap(_.get("default_level")).flatMap(_.asString().toScala),
        efforts,
      )
      val settings = spec.settings.copy(contextWindow = window, displayName = name)
      spec.listed(
        id,
        settings.copy(efforts = efforts.orElse(settings.efforts), reasoning = reasoning.orElse(settings.reasoning))
      )

  /** Send `request` with `effort` (the reasoning setting of a one-shot call).
    * When that was a guessed lowest effort (a non-thinking call) and the model
    * rejects it, remember that and ask again without it. */
  protected def withEffortFallback[E, R](thinking: Boolean, effort: Option[E])(request: Option[E] => R): R =
    try request(effort)
    catch
      case e: OpenAIServiceException
          if !thinking && effort.isDefined && (e.statusCode() == 400 || e.statusCode() == 422) &&
            OpenAIShapedModel.isReasoningEffortRejection(
              OpenAIShapedModel.errorParam(e),
              Option(e.getMessage).getOrElse(""),
            ) =>
        effortRejected = true
        request(None)

private[llm] object OpenAIShapedModel:
  private val OSeriesPattern = "^(o[1-9]|.*/o[1-9]).*".r
  private val Gpt5PlusPattern = "^(.*/)?gpt-5\\.[1-9].*".r
  private val Gpt5BasePattern = "^(.*/)?gpt-5(-.*)?$".r

  /** `ClientOptions` for the two OpenAI-shaped providers, with the [[Providers.key]] of `spec`. */
  def clientOptions(spec: ModelSpec, transport: HttpClient): ClientOptions =
    val b = ClientOptions.builder().httpClient(transport).timeout(Providers.RequestTimeout)
    Providers.key(spec).fold(b.fromEnv())(b.apiKey)
    spec.baseUrl.foreach(b.baseUrl)
    b.build()

  /** Whether a listed model can hold a conversation. A router such as TrustedRouter lists image,
    * speech and embedding models too and names what each returns in `architecture.output_modalities`;
    * a model without that field is kept. */
  private def answersInText(m: com.openai.models.models.Model): Boolean =
    m._allProperties().asScala.get("architecture").flatMap(_.asObject().toScala).map(_.asScala)
      .flatMap(_.get("output_modalities")).flatMap(_.asArray().toScala)
      .forall(_.asScala.exists(_.asString().toScala.contains("text")))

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
    if OSeriesPattern.matches(id) then Some("low")
    else if Gpt5PlusPattern.matches(id) then Some("none")
    else if Gpt5BasePattern.matches(id) then Some("minimal")
    else if configuredEffort then Some("low")
    else None

  /** Whether a 400 or 422 specifically rejects the guessed reasoning-effort setting.
    * Arbitrary bad requests are not retried: that duplicates traffic and can
    * permanently misclassify a model as not supporting effort. */
  def isReasoningEffortRejection(param: Option[String], message: String): Boolean =
    def mentions(value: String): Boolean =
      val s = value.trim.toLowerCase(Locale.ROOT)
      s.contains("reasoning_effort") || s.contains("reasoning.effort") || s.contains("reasoning effort")
    param.exists(p => p.trim.equalsIgnoreCase("reasoning") || mentions(p)) || mentions(message)

  private def errorParam(e: OpenAIServiceException): Option[String] = e match
    case b: BadRequestException => b.param().toScala
    case u: UnprocessableEntityException => u.param().toScala
    case _ => None
