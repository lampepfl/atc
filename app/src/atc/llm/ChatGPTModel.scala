package atc.llm

import atc.config.{ModelSpec, Tokens}
import atc.llm.SdkJson.{arrField, numField, strField, trimmedField}

import com.openai.models.responses.{Response, ResponseCreateParams}
import com.openai.services.blocking.{ResponseService, ResponseServiceImpl}

import java.io.IOException
import scala.util.Using
import scala.util.control.NonFatal

/** The models of a ChatGPT plan, through the backend the Codex CLI uses (the
  * provider's `url`, else [[ChatGPTModel.BackendUrl]]). It speaks the Responses
  * API with the signed-in user's token instead of a key. It only streams, and it
  * rejects an output limit and a temperature, so neither is sent (`maxTokens`
  * still reserves room for the answer). */
final class ChatGPTModel(configured: ModelSpec, auth: ChatGPTAuth)
    extends OpenAIResponsesModel(configured.copy(baseUrl = configured.baseUrl.orElse(Some(ChatGPTModel.BackendUrl)))):
  override val providerKey: String = "chatgpt"
  override protected def authorization: Option[okhttp3.Interceptor] = Some: chain =>
    // A request with a body carries the conversation; the model list may use any sign-in.
    val conversation = Option.when(chain.request().body != null)(Providers.conversation)
    def authorized(t: ChatGPTAuth.SignIn) =
      conversation.foreach(auth.keepAccount(_, t))
      val b = chain.request().newBuilder().header("Authorization", s"Bearer ${t.access}")
      t.accountId.foreach(b.header("ChatGPT-Account-ID", _))
      b.build()
    // OkHttp reports only an `IOException` as a failed call; anything else from an asynchronous call is
    // thrown again on its dispatcher thread. The cause is left out, since its message may quote a token.
    def signedIn(step: => ChatGPTAuth.SignIn) =
      try step
      catch
        case e: IOException => throw e
        case NonFatal(e) => throw IOException(s"Could not read the ChatGPT sign-in (${e.getClass.getSimpleName})")
    val tokens = signedIn(auth.current())
    val response = chain.proceed(authorized(tokens))
    if response.code != 401 then response
    else
      response.close()
      chain.proceed(authorized(signedIn(auth.renewed(tokens))))

  /** Summaries are the only reasoning text the backend shows. */
  override protected def defaultReasoningSummary: Option[String] = Some("auto")

  override protected def requestEffort(thinking: Boolean): Option[String] =
    super.requestEffort(thinking).map(ChatGPTModel.wireEffort(_, efforts))

  /** In place of the output limit and temperature the backend rejects, the conversation as the prompt cache key. */
  override protected def requestSettings(b: ResponseCreateParams.Builder): Unit =
    b.promptCacheKey(Providers.conversation)

  override protected def send(params: ResponseCreateParams): Response =
    val complete =
      if params.instructions().isPresent then params
      else params.toBuilder().instructions(Providers.DefaultInstructions).build()
    val acc = OpenAIResponsesModel.Accumulator()
    val responses: ResponseService = ResponseServiceImpl(clientOptions)
    Using.resource(responses.createStreaming(complete))(_.stream().forEach: ev =>
      acc.accumulate(ev)
      OpenAIResponsesModel.failOn(ev))
    acc.response()

  /** `GET /models`, the list Codex shows: the models marked for listing, in
    * the backend's order, with their context windows and efforts. */
  override private[atc] def listModels(): List[ModelSpec] =
    val base = spec.baseUrl.getOrElse(ChatGPTModel.BackendUrl).stripSuffix("/")
    val request = okhttp3.Request.Builder().url(s"$base/models?client_version=${ChatGPTModel.ClientVersion}").build()
    val call = http.newBuilder().callTimeout(Providers.ListTimeout).build().newCall(request)
    val text = Using.resource(call.execute()): response =>
      val body = Option(response.body).fold("")(_.string())
      if !response.isSuccessful then throw IOException(s"HTTP ${response.code}: ${body.take(300)}")
      body
    ChatGPTModel.models(spec, ujson.read(text))

object ChatGPTModel:
  val BackendUrl = "https://chatgpt.com/backend-api/codex"
  /** The backend lists the models a Codex release of this version may use. */
  val ClientVersion = "0.179.0"

  /** Translate Codex UI effort aliases to the wire values the ChatGPT Responses API accepts
    * (matching Codex's `ModelInfo::resolve_reasoning_effort`). Native and custom efforts pass through. */
  private[llm] def wireEffort(effort: String, supported: List[String]): String = effort match
    case "persistent" => "disabled"
    case "ultra" =>
      if supported.contains("max") then "max"
      else supported.reverseIterator.find(e => e != "ultra" && e != "persistent").getOrElse("medium")
    case other => other

  /** The models of a `GET /models` answer, as listed models of `spec`'s provider. */
  private[atc] def models(spec: ModelSpec, json: ujson.Value): List[ModelSpec] =
    json.arrField("models").getOrElse(Nil)
      .filter(m => m.objOpt.isDefined && m.trimmedField("visibility").forall(_ == "list"))
      .sortBy(m => m.numField("priority").getOrElse(0.0))
      .flatMap: m =>
        m.trimmedField("slug").map: id =>
          val rawEfforts = m.arrField("supported_reasoning_levels").getOrElse(Nil)
            .flatMap(_.trimmedField("effort"))
          val efforts = Providers.validEfforts(rawEfforts)
          val reasoning = Providers.validDefaultEffort(m.trimmedField("default_reasoning_level"), efforts)
          spec.listed(
            id,
            spec.settings.copy(
              contextWindow = m.numField("context_window").orElse(m.numField("max_context_window"))
                .flatMap(n => Tokens.from(n.toLong)),
              displayName = m.strField("display_name").flatMap(Providers.singleLine),
              efforts = efforts,
              reasoning = reasoning,
            ),
          )
