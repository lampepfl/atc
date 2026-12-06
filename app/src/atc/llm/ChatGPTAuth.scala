package atc.llm

import atc.{Debug, TextFiles, Threads}
import atc.config.Config
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import com.sun.net.httpserver.{HttpExchange, HttpServer}
import upickle.default.*

import java.io.IOException
import java.net.{BindException, InetAddress, InetSocketAddress, URLDecoder, URLEncoder}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardOpenOption}
import java.security.{MessageDigest, SecureRandom}
import java.time.Duration
import java.util.{Base64, Locale}
import java.util.concurrent.{
  CompletableFuture,
  ConcurrentHashMap,
  ExecutionException,
  TimeUnit,
  TimeoutException,
}
import java.util.concurrent.locks.ReentrantLock
import scala.util.Using
import scala.util.control.NonFatal

/** Signing in with a ChatGPT plan, as the Codex CLI does: an OAuth 2.0
  * authorization-code grant with PKCE at `issuer`, answered on a callback
  * server on localhost. The tokens are kept in `file`, readable only by its
  * owner; the default policy denies the agent access to `.atc`.
  *
  * The file is read again for every request, so every atc process uses the
  * newest tokens, except that a conversation stays in the ChatGPT account
  * (workspace) it started in ([[keepAccount]]). A refresh token can be used once: each refresh saves the
  * one it returns, holding a lock on a file beside the tokens so that two
  * processes do not refresh with the same one. A browser sign-in saves under
  * the same lock, so that a refresh in progress does not overwrite it. */
final class ChatGPTAuth(file: Path, issuer: String = ChatGPTAuth.Issuer, ports: List[Int] = ChatGPTAuth.Ports)
    extends AutoCloseable:
  import ChatGPTAuth.*

  private val authLock = ReentrantLock()
  private inline def withAuthLock[A](inline body: => A): A =
    authLock.lock()
    try body
    finally authLock.unlock()

  private val http = Providers.LazyClient(
    () => Providers.httpClient(Timeout, Timeout, Timeout, Timeout),
    Providers.closeOkHttp,
  )

  override def close(): Unit = http.close()

  /** The saved sign-in; `None` when not signed in or the file cannot be read. */
  def load(): Option[SignIn] =
    try Option.when(Files.isRegularFile(file))(read[SignIn](Files.readString(file).nn))
    catch case NonFatal(_) => None

  /** The sign-in for a request: the saved one, refreshed first when it expires soon. When the
    * refresh fails without a refusal, the saved one serves until it expires. */
  def current(): SignIn = withAuthLock:
    def fresh(t: SignIn) = t.expiresAt - System.currentTimeMillis() > RefreshMargin.toMillis
    val saved = signedIn()
    if fresh(saved) then saved
    else
      locked:
        // Another process may have refreshed while this one waited for the lock.
        val latest = signedIn()
        if fresh(latest) then latest
        else
          try refresh(latest)
          catch
            case e: SignInNeeded => throw e
            case e: IOException if latest.expiresAt > System.currentTimeMillis() =>
              Debug.log(s"using the ChatGPT token until it expires: ${e.getMessage}")
              latest

  /** A new sign-in after the backend rejected `stale`. Another process may have refreshed already. */
  def renewed(stale: SignIn): SignIn = withAuthLock:
    locked:
      val saved = signedIn()
      if saved.access != stale.access then saved else refresh(saved)

  private def signedIn(): SignIn = load().getOrElse(throw SignInNeeded("Not signed in to ChatGPT"))

  /** The last conversation a request carried, and the account (`None` for personal) it was sent to. */
  private var conversationAccount: Option[(String, Option[String])] = None

  /** Check that `t` may carry `conversation`: refused when the conversation was sent to another
    * account (including switching between a workspace and a personal account), as after signing in
    * to another workspace in another atc. Otherwise `conversation` now belongs to `t`'s account. */
  def keepAccount(conversation: String, t: SignIn): Unit = withAuthLock:
    conversationAccount match
      case Some((c, account)) if c == conversation && account != t.accountId => throw AccountChanged()
      case _ => conversationAccount = Some(conversation -> t.accountId)

  /** Run `step` holding a JVM lock and an OS file lock on `<file>.lock`, preventing
    * both threads in this JVM and separate atc processes from reusing the same single-use refresh token. */
  private def locked[T](step: => T): T =
    val path = file.toAbsolutePath.nn.resolveSibling(s"${file.getFileName}.lock").nn
    Option(path.getParent).foreach(OwnerOnlyFiles.createDirectories)
    val key = PlatformPath.canonical(path)
    val jvmLock = JvmLocks.computeIfAbsent(key, _ => ReentrantLock()).nn
    jvmLock.lock()
    try
      val channel = OwnerOnlyFiles.open(path, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      Using.resource(channel)(c => Using.resource(c.lock().nn)(_ => step))
    finally jvmLock.unlock()

  /** Save a new sign-in, under the same locks as a refresh. */
  private def commit(t: SignIn): SignIn = withAuthLock(locked(save(t)))

  private def refresh(saved: SignIn): SignIn =
    val body = ujson.Obj("grant_type" -> "refresh_token", "client_id" -> ClientId, "refresh_token" -> saved.refresh)
    try save(tokens(post(okhttp3.RequestBody.create(ujson.write(body), JsonType)), Some(saved)))
    catch
      case e: TokenRejected if e.refused =>
        // A refresh token is single-use: another process may have used it and saved the next one.
        load().filter(_.refresh != saved.refresh)
          .getOrElse(throw SignInNeeded(s"The ChatGPT sign-in expired (${e.getMessage})"))
      case e: TokenRejected => throw IOException(s"Could not refresh the ChatGPT sign-in (${e.getMessage})")

  /** Start signing in: the callback server listens until the login is closed. */
  def begin(): Login =
    val verifier = randomToken(64)
    val state = randomToken(32)
    val (server, port) = bind(ports)
    val redirect = s"http://localhost:$port/auth/callback"
    val query = List(
      "response_type" -> "code",
      "client_id" -> ClientId,
      "redirect_uri" -> redirect,
      "scope" -> Scope,
      "code_challenge" -> challenge(verifier),
      "code_challenge_method" -> "S256",
      "id_token_add_organizations" -> "true",
      "codex_cli_simplified_flow" -> "true",
      "state" -> state,
      "originator" -> Originator,
    )
    Login(s"${issuer.stripSuffix("/")}/oauth/authorize?${form(query)}", server, redirect, verifier, state)

  /** One sign-in attempt. It completes on the browser's callback, or on the
    * address the browser ended on when that could not reach this machine. */
  final class Login private[ChatGPTAuth] (
    val url: String,
    server: HttpServer,
    redirect: String,
    verifier: String,
    state: String,
  ) extends AutoCloseable:
    private val done = CompletableFuture[SignIn]()
    private val expectedState = state.getBytes(UTF_8)
    private val port = server.getAddress.nn.getPort
    private val allowedHosts = Set(s"localhost:$port", s"127.0.0.1:$port", s"[::1]:$port")
    private val acceptLock = ReentrantLock()
    private val executor = Threads.virtualExecutor("atc-oauth")
    @volatile private var received = false
    private var result: Option[Either[String, SignIn]] = None

    server.setExecutor(executor)
    server.createContext("/auth/callback", respond(_))
    server.start()

    /** Whether the browser reached the callback (the code exchange may still run). */
    def callbackReceived: Boolean = received

    /** Whether the sign-in has completed (successfully or with a terminal error). */
    def isDone: Boolean = done.isDone

    /** Defensive completion handle that finishes when this sign-in finishes, without allowing
      * callers to mutate the underlying future. */
    def completion: CompletableFuture[SignIn] = done.copy().nn

    /** The tokens, once the sign-in is complete; waits up to `timeout`. */
    def await(timeout: Duration): Option[Either[String, SignIn]] =
      try Some(Right(done.get(timeout.toMillis, TimeUnit.MILLISECONDS)))
      catch
        case _: TimeoutException => None
        case e: ExecutionException => Some(Left(Debug.message(Option(e.getCause).getOrElse(e))))

    /** Complete with the address the browser ended on (or just its query). */
    def paste(address: String): Either[String, SignIn] =
      val trimmed = address.trim.takeWhile(_ != '#')
      val query = trimmed.indexOf('?') match
        case -1 => trimmed
        case i => trimmed.substring(i + 1)
      accept(parameters(query), fromCallback = false)

    def close(): Unit =
      try server.stop(0)
      finally
        executor.shutdownNow()
        ()

    private def respond(call: HttpExchange): Unit =
      try
        val headers = call.getResponseHeaders.nn
        headers.add("Cache-Control", "no-store")
        headers.add("Pragma", "no-cache")
        headers.add("Referrer-Policy", "no-referrer")
        headers.add("X-Frame-Options", "DENY")
        headers.add("Content-Security-Policy", "default-src 'none'")
        val method = Option(call.getRequestMethod).getOrElse("")
        val path = Option(call.getRequestURI).flatMap(u => Option(u.getPath)).getOrElse("")
        val host = Option(call.getRequestHeaders.nn.getFirst("Host")).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
        val (status, page) =
          if method != "GET" then 405 -> htmlPage("Method not allowed", "Only GET requests are accepted.")
          else if path != "/auth/callback" then 404 -> htmlPage("Not found", "Invalid callback path.")
          else if !allowedHosts.contains(host) then 403 -> htmlPage("Forbidden", "Invalid Host header.")
          else
            val rawQuery = Option(call.getRequestURI).flatMap(u => Option(u.getRawQuery)).getOrElse("")
            accept(parameters(rawQuery), fromCallback = true) match
              case Right(_) => 200 -> htmlPage("Signed in to ChatGPT", "You can close this tab and return to atc.")
              case Left(why) => 400 -> htmlPage("Sign-in failed", why)
        val bytes = page.getBytes(UTF_8)
        headers.add("Content-Type", "text/html; charset=utf-8")
        call.sendResponseHeaders(status, bytes.length.toLong)
        call.getResponseBody.nn.write(bytes)
      finally call.close()

    private def accept(params: Map[String, String], fromCallback: Boolean): Either[String, SignIn] =
      acceptLock.lock()
      try
        val validState = params.get("state").exists(s => MessageDigest.isEqual(s.getBytes(UTF_8), expectedState))
        if !validState then Left("The sign-in does not belong to this attempt (state mismatch)")
        else
          result.getOrElse:
            val outcome = params.get("error") match
              case Some(error) => Left(params.get("error_description").fold(error)(d => s"$error: $d"))
              case None =>
                params.get("code").filter(_.nonEmpty) match
                  case None => Left("The callback carried no authorization code")
                  case Some(code) =>
                    try Right(commit(tokens(exchange(code), None)))
                    catch case NonFatal(e) => Left(Debug.message(e))
            outcome match
              case Right(signIn) =>
                received = true
                result = Some(outcome)
                done.complete(signIn)
              case Left(why) if fromCallback =>
                received = true
                result = Some(outcome)
                done.completeExceptionally(RuntimeException(why))
              case Left(_) => () // A truncated manual paste leaves `done` open so the user can retry.
            outcome
      finally acceptLock.unlock()

    private def exchange(code: String): ujson.Value =
      val body = List(
        "grant_type" -> "authorization_code",
        "client_id" -> ClientId,
        "code" -> code,
        "redirect_uri" -> redirect,
        "code_verifier" -> verifier,
      )
      post(okhttp3.RequestBody.create(form(body), FormType))

  private def post(body: okhttp3.RequestBody): ujson.Value =
    val request = okhttp3.Request.Builder().url(s"${issuer.stripSuffix("/")}/oauth/token")
      .header("User-Agent", Providers.UserAgent).post(body).build()
    Using.resource(http.get().newCall(request).execute()): response =>
      val text = Option(response.body).fold("")(_.string())
      if !response.isSuccessful then
        val why = s"HTTP ${response.code}${errorOf(text).fold("")(e => s": $e")}"
        throw TokenRejected(why, refused = response.code == 400 || response.code == 401)
      try ujson.read(text)
      catch case NonFatal(_) => throw TokenRejected("the token endpoint returned invalid JSON", refused = false)

  /** The sign-in of a token-endpoint answer; a refresh may omit what did not change. */
  private def tokens(json: ujson.Value, previous: Option[SignIn]): SignIn =
    if json.objOpt.isEmpty then
      throw TokenRejected("the token endpoint returned an invalid response", refused = false)
    def field(name: String) = SdkJson.strField(json, name).filter(_.nonEmpty)
    val access = field("access_token").getOrElse(throw TokenRejected("the answer has no access token", refused = false))
    val refresh = field("refresh_token").orElse(previous.map(_.refresh))
      .getOrElse(throw TokenRejected("the answer has no refresh token", refused = false))
    val idClaims = field("id_token").flatMap(claims)
    val accessClaims = claims(access)
    def account(claims: ujson.Value) =
      SdkJson.field(claims, "https://api.openai.com/auth").flatMap(SdkJson.strField(_, "chatgpt_account_id"))
    val accountId = (idClaims.toList ++ accessClaims).flatMap(account).headOption.orElse(previous.flatMap(_.accountId))
    val now = System.currentTimeMillis()
    val expiresAt = accessClaims.flatMap(SdkJson.numField(_, "exp")).map(s => (s * 1000).toLong)
      .orElse(SdkJson.numField(json, "expires_in").map(s => now + (s * 1000).toLong))
      .getOrElse(now + Duration.ofHours(1).toMillis)
    val email = idClaims.flatMap(SdkJson.strField(_, "email")).orElse(previous.flatMap(_.email))
    SignIn(access, refresh, accountId, expiresAt, email)

  /** Replace the file atomically, readable by its owner only. */
  private def save(t: SignIn): SignIn =
    OwnerOnlyFiles.replace(file, TextFiles.strictUtf8(write(t)), keepPermissions = false)
    t

object ChatGPTAuth:
  val Issuer = "https://auth.openai.com"
  /** The Codex CLI's client, whose registered callbacks are these two ports on localhost. */
  val ClientId = "app_EMoamEEZ73f0CkXaXp7hrann"
  val Ports: List[Int] = List(1455, 1457)
  private val Scope = "openid profile email offline_access"
  /** How ChatGPT's sign-in is told which client is calling. */
  private val Originator = "atc"
  private val Timeout = Duration.ofSeconds(30)
  private val RefreshMargin = Duration.ofMinutes(5)
  private val JsonType = okhttp3.MediaType.get("application/json")
  private val FormType = okhttp3.MediaType.get("application/x-www-form-urlencoded")
  private val UrlBase64 = Base64.getUrlEncoder.nn.withoutPadding().nn
  private val JvmLocks = ConcurrentHashMap[Path, ReentrantLock]()

  @volatile private var defaultOpened = false

  /** `~/.atc/chatgpt-auth.json`. */
  lazy val default: ChatGPTAuth =
    defaultOpened = true
    ChatGPTAuth(Config.globalDir / "chatgpt-auth.json")

  /** Release the default authenticator's HTTP pool if it was initialized during this session. */
  private[atc] def closeDefault(): Unit =
    if defaultOpened then default.close()

  /** Stored OAuth tokens, target ChatGPT workspace account ID, and access-token
    * expiration timestamp in epoch milliseconds. */
  final case class SignIn(
    access: String,
    refresh: String,
    accountId: Option[String],
    expiresAt: Long,
    email: Option[String] = None,
  ) derives ReadWriter:
    /** Redact secrets from logs and exception messages. */
    override def toString: String = s"SignIn(account=${accountId.getOrElse("-")}, expiresAt=$expiresAt)"

  /** Thrown when no valid sign-in exists and re-authentication is required. Extends
    * `IOException` so OkHttp propagates it as a failed call. */
  final class SignInNeeded(val reason: String)
      extends IOException(s"$reason; choose chatgpt in /providers to sign in")

  /** Thrown when the stored credentials now belong to a different workspace account than
    * the active conversation. */
  final class AccountChanged
      extends IOException(
        "The ChatGPT sign-in changed to another workspace during this conversation; /new starts a conversation there"
      )

  /** Raised when the OAuth token endpoint rejects or fails a grant. `refused` is true
    * for HTTP 400 or 401 (requiring fresh sign-in) and false for transient failures. */
  private final class TokenRejected(message: String, val refused: Boolean) extends IOException(message)

  private val random = SecureRandom()
  private def randomToken(bytes: Int): String =
    val b = new Array[Byte](bytes)
    random.nextBytes(b)
    UrlBase64.encodeToString(b).nn

  private def challenge(verifier: String): String =
    val digest = MessageDigest.getInstance("SHA-256").nn.digest(verifier.getBytes(UTF_8))
    UrlBase64.encodeToString(digest).nn

  private def form(pairs: List[(String, String)]): String =
    pairs.map((k, v) => s"${encode(k)}=${encode(v)}").mkString("&")
  private def encode(s: String) = URLEncoder.encode(s, UTF_8).nn

  private def decodeComponent(s: String): Option[String] =
    try Some(URLDecoder.decode(s, UTF_8).nn)
    catch case _: IllegalArgumentException => None

  private def parameters(query: String): Map[String, String] =
    query.split('&').iterator.filter(_.nonEmpty).flatMap { pair =>
      val (k, v) = pair.span(_ != '=')
      for dk <- decodeComponent(k); dv <- decodeComponent(v.drop(1)) yield dk -> dv
    }.toMap

  /** The payload of a JWT; the signature is not checked, the token endpoint was trusted over TLS. */
  private def claims(jwt: String): Option[ujson.Value] =
    jwt.split("\\.", -1) match
      case Array(_, payload, _) =>
        try Some(ujson.read(String(Base64.getUrlDecoder.nn.decode(payload), UTF_8))).filter(_.objOpt.isDefined)
        catch case NonFatal(_) => None
      case _ => None

  /** The error an OAuth endpoint reported: `error_description`, else `error` (a code or an object). */
  private def errorOf(text: String): Option[String] =
    try
      val json = ujson.read(text)
      SdkJson.field(json, "error_description").orElse(SdkJson.field(json, "error")).flatMap:
        case ujson.Str(s) => Some(s)
        case o: ujson.Obj => SdkJson.strField(o, "message").orElse(SdkJson.strField(o, "code"))
        case _ => None
    catch case NonFatal(_) => None

  /** Listen on the first free port of `ports`, on the loopback interface only. */
  private def bind(ports: List[Int]): (HttpServer, Int) =
    ports.iterator.flatMap { port =>
      try
        val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, port), 0).nn
        Some(server -> server.getAddress.nn.getPort)
      catch case _: BindException => None
    }.nextOption().getOrElse(
      throw IOException(
        s"Ports ${ports.mkString(" and ")} are in use; another sign-in (atc or codex login) may be waiting"
      )
    )

  private def htmlPage(title: String, text: String): String =
    def escape(s: String) = s.flatMap:
      case '<' => "&lt;"
      case '>' => "&gt;"
      case '&' => "&amp;"
      case '"' => "&quot;"
      case c => c.toString
    s"""<!doctype html><html><head><meta charset="utf-8"><title>atc: ${escape(title)}</title></head>
       |<body style="font-family: system-ui, sans-serif; margin: 4em auto; max-width: 36em">
       |<h1>${escape(title)}</h1><p>${escape(text)}</p></body></html>""".stripMargin
