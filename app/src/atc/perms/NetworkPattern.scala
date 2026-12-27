package atc.perms

import atc.platform.{Interruptible, PathGlob}

import java.net.URI
import java.util.Locale
import java.util.regex.Pattern
import scala.util.Try

/** Canonical components of a concrete HTTP/HTTPS request URL checked against [[NetworkPattern]]s.
  *
  * `strictPath` is defined only when the raw path contains no ambiguous or traversal constructs
  * (`.` / `..` segments, double slashes, backslashes, encoded slashes `%2f`, encoded backslashes
  * `%5c`, control characters, or malformed percent escapes). Path-scoped allow rules require
  * `strictPath` (fail closed), whereas deny rules always match against the aggressively normalized
  * `denyPath` so traversal and case-flipping cannot evade `denyHosts`. */
final case class NetworkTarget(
  scheme: String,
  rawHost: String,
  normHost: String,
  port: Int,
  rawPath: String,
  strictPath: Option[String],
  denyPath: String,
):
  private def displayHost: String =
    val shown = if normHost.contains(':') then GlobMatcher.compressIpv6(normHost) else normHost
    if shown.contains(':') && !shown.startsWith("[") then s"[$shown]" else shown

  private def portSuffix: String =
    if port == NetworkPattern.defaultPort(scheme) then "" else s":$port"

  /** Canonical scheme + host + non-default port + path (without query or fragment) for messages. */
  def display: String =
    val pathPart = strictPath match
      case Some("") => ""
      case Some(p) => s"/$p"
      case None => rawPath
    s"$scheme://$displayHost$portSuffix$pathPart"

  /** Canonical URL pattern suggested to the agent when a request is denied. */
  def suggestedPattern: String =
    val pathPart = strictPath.filter(_.nonEmpty).fold("")(p => s"/$p")
    s"$scheme://$displayHost$portSuffix$pathPart"

  /** Whether the path has a non-empty path that could reasonably be widened to a shorter prefix. */
  def hasSubpath: Boolean = strictPath.exists(_.contains('/'))

/** A configured or requested network pattern (`hosts`, `denyHosts`, `requestNetwork`):
  *
  *  - **Bare host** (`"docs.scala-lang.org"`, `"*.github.com"`, `"127.*"`, `"::1"`):
  *    matches `http` and `https`, any port, and any path on a matching normalized host.
  *  - **URL / URL prefix** (`"https://github.com/lampepfl/atc"`, `"http://localhost:8080/api"`,
  *    `"https://raw.githubusercontent.com/lampepfl/atc"`): matches component-by-component
  *    (`scheme`, normalized `host`, `port`, and segment-bounded `path`). Omitted port pins to the
  *    scheme's default port (`80`/`443`) on allow rules (use `:*` for any port) and matches any
  *    port on deny rules (so a scheme-wide plaintext-HTTP deny blocks every port).
  *  - **Scheme-less host + path** (`"github.com/lampepfl/atc"`, `"[::1]/api"`): matches `http`
  *    and `https` on any port for paths under that prefix.
  *
  * Literal path prefixes match the exact path and every segment-bounded descendant (like file and
  * memory rules: `/lampepfl/atc` matches `/lampepfl/atc` and `/lampepfl/atc/...`, never
  * `/lampepfl/atc-evil`). Path globs use slash-based globbing (`*`, `**`, `?`, `[...]`, `{a,b}`)
  * with platform-independent case sensitivity (case-sensitive on allow, case-insensitive on deny).
  */
final class NetworkPattern private (
  val raw: String,
  val canonical: String,
  val scheme: Option[String],
  val rawHost: String,
  val normHost: String,
  val port: NetworkPattern.PortSpec,
  val path: NetworkPattern.PathSpec,
):
  import NetworkPattern.*

  /** True when the pattern constrains scheme, port, or path rather than naming a bare host. */
  def isUrl: Boolean = scheme.isDefined || path != PathSpec.Any

  /** True when the pattern places no restriction on the URL path. */
  def isUnrestrictedPath: Boolean = path == PathSpec.Any

  /** True when the host component contains a `*` wildcard. */
  def hasHostWildcard: Boolean = normHost.contains('*')

  /** Whether this allow rule permits `target`. Path-scoped rules fail closed on ambiguous paths. */
  def matchesAllow(target: NetworkTarget): Boolean =
    scheme.forall(_ == target.scheme) &&
      portAllows(target.scheme, target.port) &&
      GlobMatcher.matchesNormalizedHost(target.rawHost, target.normHost, normHost) &&
      pathAllows(target.strictPath)

  /** Whether this deny rule refuses `target`. Deny rules normalize paths and ignore path case. */
  def matchesDeny(target: NetworkTarget): Boolean =
    scheme.forall(_ == target.scheme) &&
      portDenies(target.port) &&
      GlobMatcher.matchesNormalizedHost(target.rawHost, target.normHost, normHost) &&
      pathDenies(target.denyPath)

  /** Whether this bare-host or host-only check matches a bare hostname (for `hostAllowed`/`hostDenied`). */
  def matchesBareHost(rawTargetHost: String, normTargetHost: String): Boolean =
    !isUrl && GlobMatcher.matchesNormalizedHost(rawTargetHost, normTargetHost, normHost)

  private def portAllows(targetScheme: String, targetPort: Int): Boolean = port match
    case PortSpec.Any => true
    case PortSpec.Default => targetPort == defaultPort(targetScheme)
    case PortSpec.Exact(p) => targetPort == p

  private def portDenies(targetPort: Int): Boolean = port match
    case PortSpec.Any | PortSpec.Default => true
    case PortSpec.Exact(p) => targetPort == p

  private def pathAllows(strictPath: Option[String]): Boolean = path match
    case PathSpec.Any => true
    case PathSpec.Prefix(prefix) => strictPath.exists(within(_, prefix))
    case PathSpec.Glob(_, _, allowMatchers, _) =>
      strictPath.exists(p => allowMatchers.exists(_.matcher(Interruptible(p)).matches()))

  private def pathDenies(denyPath: String): Boolean = path match
    case PathSpec.Any => true
    case PathSpec.Prefix(prefix) => withinIgnoreCase(denyPath, prefix)
    case PathSpec.Glob(_, _, _, denyMatchers) =>
      denyMatchers.exists(_.matcher(Interruptible(denyPath)).matches())

  override def toString: String = raw

object NetworkPattern:
  private[perms] def parseAll(raw: List[String]): List[NetworkPattern] =
    raw.map(_.trim).filter(_.nonEmpty).map(parse).distinctBy(_.canonical).sortBy(_.canonical)

  private[perms] def denyOverlapHits(requested: List[NetworkPattern], deny: List[NetworkPattern]): List[String] =
    (for
      req <- requested
      denied <- deny
      if NetworkPattern.overlapsDeny(req, denied)
    yield s"'${req.canonical}' (deny pattern '${denied.raw}')").distinct

  /** Apply the same checks before saving a prompt edit and before opening its scope. */
  private[atc] def validateGrant(
    raw: List[String],
    deny: List[NetworkPattern],
  ): Either[String, List[NetworkPattern]] =
    try
      val parsed = parseAll(raw)
      val hits = denyOverlapHits(parsed, deny)
      if parsed.isEmpty then Left("at least one host or URL pattern is required")
      else if hits.nonEmpty then Left(s"denied by configuration: ${hits.mkString(", ")}")
      else Right(parsed)
    catch
      case e: IllegalArgumentException => Left(Option(e.getMessage).filter(_.nonEmpty).getOrElse("invalid pattern"))

  enum PortSpec:
    case Any
    case Default
    case Exact(port: Int)

  enum PathSpec:
    case Any
    case Prefix(canonical: String)
    case Glob(
      canonical: String,
      literalPrefix: String,
      allowMatchers: List[Pattern],
      denyMatchers: List[Pattern],
    )

  private val PathGlobChars = "*?[{"

  def defaultPort(scheme: String): Int =
    if scheme == "https" then 443 else 80

  /** Quick classification for UI labels without throwing on arbitrary test strings. */
  def isUrlPattern(raw: String): Boolean =
    val t = raw.trim
    t.contains("://") || t.contains('/')

  /** Whether `raw` has a `*` wildcard in its host component. */
  def hasHostWildcard(raw: String): Boolean =
    Try(parse(raw)).map(_.hasHostWildcard).getOrElse(raw.contains('*'))

  /** Whether `raw` permits any path on its host(s) (bare host or `https://host` with no path). */
  def isUnrestrictedPath(raw: String): Boolean =
    Try(parse(raw)).map(_.isUnrestrictedPath).getOrElse(!raw.contains('/'))

  /** Parse a concrete HTTP/HTTPS request URI for policy evaluation. Throws `SecurityException`
    * on unsupported schemes, embedded credentials (`userInfo`), missing host, or invalid port. */
  def parseTarget(uri: URI, originalUrl: String): NetworkTarget =
    val scheme = Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
    if scheme != "http" && scheme != "https" then
      throw SecurityException(s"Invalid URL (only http/https are supported): $originalUrl")
    if uri.getRawUserInfo != null then
      throw SecurityException(s"Invalid URL (credentials in URL are not supported): $originalUrl")
    val rawHost = Option(uri.getHost)
      .filter(_.nonEmpty)
      .getOrElse(throw SecurityException(s"Invalid URL (no host): $originalUrl"))
    val normHost = GlobMatcher.normalizeHost(rawHost)
    if normHost.isEmpty then throw SecurityException(s"Invalid URL (no host): $originalUrl")
    val rawPort = uri.getPort
    val port =
      if rawPort == -1 then defaultPort(scheme)
      else if rawPort >= 1 && rawPort <= 65535 then rawPort
      else throw SecurityException(s"Invalid URL (invalid port $rawPort): $originalUrl")
    val rawPath = Option(uri.getRawPath).getOrElse("")
    val (strictPath, denyPath) = normalizeRequestPath(rawPath)
    NetworkTarget(scheme, rawHost, normHost, port, rawPath, strictPath, denyPath)

  /** Parse and validate a network allow/deny pattern. Throws `IllegalArgumentException` on invalid input. */
  def parse(raw: String): NetworkPattern =
    def invalid(why: String): Nothing =
      throw IllegalArgumentException(s"invalid network pattern '${PermissionRequest.visible(raw)}': $why")
    if raw.exists(_.isControl) then invalid("control characters are not allowed")
    val trimmed = raw.trim
    if trimmed.isEmpty then throw IllegalArgumentException("network pattern must not be blank")
    if trimmed.exists(_.isWhitespace) then invalid("whitespace is not allowed")
    if trimmed.contains('\\') then invalid("use '/' separators, not '\\'")
    if trimmed.contains('?') || trimmed.contains('#') then
      invalid("query strings and fragments are not supported; specify scheme, host, and path only")

    val schemeSep = trimmed.indexOf("://")
    if schemeSep >= 0 then
      val scheme = trimmed.substring(0, schemeSep).toLowerCase(Locale.ROOT)
      if scheme != "http" && scheme != "https" then invalid("only http:// and https:// are supported")
      val afterScheme = trimmed.substring(schemeSep + 3)
      if afterScheme.isEmpty then invalid("missing host")
      val slash = afterScheme.indexOf('/')
      val authority = if slash < 0 then afterScheme else afterScheme.substring(0, slash)
      val rawPath = if slash < 0 then "" else afterScheme.substring(slash)
      if authority.isEmpty then invalid("missing host")
      if authority.contains('@') then invalid("credentials/userInfo ('@') are not allowed")
      val (hostPart, portSpec) = parseUrlAuthority(authority, invalid)
      val normHost = GlobMatcher.normalizeHost(hostPart)
      if normHost.isEmpty then invalid("missing host")
      val pathSpec = parsePathSpec(raw, rawPath)
      val canonical = formatCanonical(Some(scheme), normHost, portSpec, pathSpec)
      new NetworkPattern(raw, canonical, Some(scheme), hostPart, normHost, portSpec, pathSpec)
    else if trimmed.contains('/') then
      val slash = trimmed.indexOf('/')
      val authority = trimmed.substring(0, slash)
      val rawPath = trimmed.substring(slash)
      if authority.isEmpty then invalid("missing host before '/'")
      if authority.contains('@') then invalid("credentials/userInfo ('@') are not allowed")
      val hostPart = parseSchemelessAuthority(authority, invalid)
      val normHost = GlobMatcher.normalizeHost(hostPart)
      if normHost.isEmpty then invalid("missing host")
      val pathSpec = parsePathSpec(raw, rawPath)
      val canonical = formatCanonical(None, normHost, PortSpec.Any, pathSpec)
      new NetworkPattern(raw, canonical, None, hostPart, normHost, PortSpec.Any, pathSpec)
    else
      if trimmed.contains('@') then invalid("credentials/userInfo ('@') are not allowed")
      if trimmed.startsWith("[") then
        val close = trimmed.indexOf(']')
        if close < 0 then invalid("unclosed '[' in IPv6 host")
        val rest = trimmed.substring(close + 1)
        if rest.startsWith(":") then
          invalid("specify http:// or https:// when setting a port (e.g. http://[::1]:8080)")
        else if rest.nonEmpty then invalid(s"unexpected text '$rest' after IPv6 host")
      else
        if trimmed.contains('[') || trimmed.contains(']') then invalid("unexpected bracket in host")
        val firstColon = trimmed.indexOf(':')
        if firstColon >= 0 && firstColon == trimmed.lastIndexOf(':') then
          invalid("specify http:// or https:// when setting a port (e.g. http://localhost:8080)")
      val normHost = GlobMatcher.normalizeHost(trimmed)
      if normHost.isEmpty then invalid("missing host")
      val canonical = formatBareHost(normHost)
      new NetworkPattern(raw, canonical, None, trimmed, normHost, PortSpec.Any, PathSpec.Any)

  /** Sound coverage check: returns true only if every concrete URL allowed by `requested`
    * is already allowed by `granted`. */
  def covers(granted: NetworkPattern, requested: NetworkPattern): Boolean =
    schemesCover(granted.scheme, requested.scheme) &&
      portsCover(granted.port, requested.port, requested.scheme) &&
      hostsCover(granted, requested) &&
      pathsCover(granted.path, requested.path)

  /** Collision check for `denyHosts`: returns true when there can exist a concrete URL matching
    * both `requested` (as an allow rule) and `denied` (as a deny rule). */
  def overlapsDeny(requested: NetworkPattern, denied: NetworkPattern): Boolean =
    schemesOverlap(requested.scheme, denied.scheme) &&
      portsOverlapDeny(requested.port, requested.scheme, denied.port) &&
      hostsOverlap(requested, denied) &&
      pathsOverlapIgnoreCase(requested.path, denied.path)

  // ── authority & port parsing ──────────────────────────────────────

  private def parseUrlAuthority(authority: String, invalid: String => Nothing): (String, PortSpec) =
    if authority.startsWith("[") then
      val close = authority.indexOf(']')
      if close < 0 then invalid("unclosed '[' in IPv6 host")
      val hostPart = authority.substring(0, close + 1)
      if hostPart == "[]" then invalid("empty IPv6 host")
      val rest = authority.substring(close + 1)
      if rest.isEmpty then (hostPart, PortSpec.Default)
      else if rest.startsWith(":") then (hostPart, parsePort(rest.substring(1), invalid))
      else invalid(s"unexpected text '$rest' after IPv6 host")
    else
      if authority.contains('[') || authority.contains(']') then invalid("unexpected bracket in host")
      val firstColon = authority.indexOf(':')
      if firstColon < 0 then (authority, PortSpec.Default)
      else
        val lastColon = authority.lastIndexOf(':')
        if firstColon != lastColon then invalid("wrap IPv6 addresses in brackets in URL patterns, e.g. https://[::1]/")
        val hostPart = authority.substring(0, firstColon)
        if hostPart.isEmpty then invalid("missing host before ':'")
        (hostPart, parsePort(authority.substring(firstColon + 1), invalid))

  private def parseSchemelessAuthority(authority: String, invalid: String => Nothing): String =
    if authority.startsWith("[") then
      val close = authority.indexOf(']')
      if close < 0 then invalid("unclosed '[' in IPv6 host")
      val hostPart = authority.substring(0, close + 1)
      if hostPart == "[]" then invalid("empty IPv6 host")
      val rest = authority.substring(close + 1)
      if rest.isEmpty then hostPart
      else if rest.startsWith(":") then
        invalid("specify http:// or https:// when setting a port, e.g. http://[::1]:8080/api")
      else invalid(s"unexpected text '$rest' after IPv6 host")
    else
      if authority.contains('[') || authority.contains(']') then invalid("unexpected bracket in host")
      val firstColon = authority.indexOf(':')
      if firstColon >= 0 then
        val lastColon = authority.lastIndexOf(':')
        if firstColon == lastColon then
          invalid("specify http:// or https:// when setting a port, e.g. http://localhost:8080/api")
        else invalid("wrap IPv6 addresses in brackets when adding a path, e.g. [::1]/api")
      authority

  private def parsePort(portText: String, invalid: String => Nothing): PortSpec =
    if portText == "*" then PortSpec.Any
    else if portText.isEmpty || !portText.forall(c => c >= '0' && c <= '9') then invalid(s"invalid port '$portText'")
    else
      portText.toIntOption.filter(p => p >= 1 && p <= 65535) match
        case Some(port) => PortSpec.Exact(port)
        case None => invalid(s"port must be between 1 and 65535 (was '$portText')")

  // ── path normalization & parsing ──────────────────────────────────

  private def isUnreservedByte(b: Int): Boolean =
    (b >= 'A' && b <= 'Z') ||
      (b >= 'a' && b <= 'z') ||
      (b >= '0' && b <= '9') ||
      b == '-' || b == '.' || b == '_' || b == '~'

  private def hexValue(c: Char): Int =
    if c >= '0' && c <= '9' then c - '0'
    else if c >= 'a' && c <= 'f' then c - 'a' + 10
    else if c >= 'A' && c <= 'F' then c - 'A' + 10
    else -1

  private def appendUpperHex(sb: StringBuilder, value: Int): Unit =
    val digits = "0123456789ABCDEF"
    sb.append('%').append(digits.charAt((value >> 4) & 0xf)).append(digits.charAt(value & 0xf))

  /** Normalize a concrete HTTP request's raw path into `(strictPath, denyPath)`. */
  private def normalizeRequestPath(rawPath: String): (Option[String], String) =
    if rawPath.isEmpty || rawPath == "/" then (Some(""), "")
    else
      val strictBuf = StringBuilder(rawPath.length)
      val denyBuf = StringBuilder(rawPath.length)
      var strictOk = rawPath.startsWith("/")
      var i = 0
      while i < rawPath.length do
        val c = rawPath.charAt(i)
        if c == '%' then
          if i + 2 >= rawPath.length then
            strictOk = false
            denyBuf.append(c)
            i += 1
          else
            val hi = hexValue(rawPath.charAt(i + 1))
            val lo = hexValue(rawPath.charAt(i + 2))
            if hi < 0 || lo < 0 then
              strictOk = false
              denyBuf.append(c)
              i += 1
            else
              val byteVal = (hi << 4) | lo
              if byteVal <= 0x1f || byteVal == 0x7f then
                strictOk = false
                appendUpperHex(denyBuf, byteVal)
              else if byteVal == '/' || byteVal == '\\' then
                strictOk = false
                denyBuf.append('/')
              else if isUnreservedByte(byteVal) then
                val ch = byteVal.toChar
                strictBuf.append(ch)
                denyBuf.append(ch)
              else
                appendUpperHex(strictBuf, byteVal)
                appendUpperHex(denyBuf, byteVal)
              i += 3
        else if c == '\\' then
          strictOk = false
          denyBuf.append('/')
          i += 1
        else if c <= 0x1f || c == 0x7f then
          strictOk = false
          denyBuf.append(c)
          i += 1
        else
          strictBuf.append(c)
          denyBuf.append(c)
          i += 1

      val strictPath =
        if !strictOk then None
        else
          val s = strictBuf.toString
          if s.contains("//") then None
          else
            val withoutLeading = if s.startsWith("/") then s.substring(1) else s
            val trimmed =
              if withoutLeading.endsWith("/") then withoutLeading.dropRight(1) else withoutLeading
            if trimmed.isEmpty then Some("")
            else
              val segs = trimmed.split("/", -1)
              if segs.exists(seg => seg.isEmpty || seg == "." || seg == "..") then None
              else Some(segs.mkString("/"))

      val denyPath = resolveDenyPath(denyBuf.toString)
      (strictPath, denyPath)

  /** Resolve `.`, `..`, and repeated `/` segments for deny-list matching. */
  private def resolveDenyPath(path: String): String =
    var stack = List.empty[String]
    val segs = path.split('/')
    var i = 0
    while i < segs.length do
      segs(i) match
        case "" | "." => ()
        case ".." => if stack.nonEmpty then stack = stack.tail
        case seg => stack = seg :: stack
      i += 1
    stack.reverse.mkString("/")

  /** Parse and validate the path component of a pattern. */
  private def parsePathSpec(raw: String, rawPath: String): PathSpec =
    def invalid(why: String): Nothing =
      throw IllegalArgumentException(s"invalid network pattern '${PermissionRequest.visible(raw)}': $why")
    if rawPath.isEmpty || rawPath == "/" then PathSpec.Any
    else
      val decoded = StringBuilder(rawPath.length)
      var i = 0
      while i < rawPath.length do
        val c = rawPath.charAt(i)
        if c == '%' then
          if i + 2 >= rawPath.length then invalid("incomplete percent-encoding in path")
          val hi = hexValue(rawPath.charAt(i + 1))
          val lo = hexValue(rawPath.charAt(i + 2))
          if hi < 0 || lo < 0 then invalid("invalid percent-encoding in path")
          val byteVal = (hi << 4) | lo
          if byteVal <= 0x1f || byteVal == 0x7f then invalid("percent-encoded control characters are not allowed")
          else if byteVal == '/' || byteVal == '\\' then
            invalid("percent-encoded '/' or '\\' is not allowed in path patterns")
          else if isUnreservedByte(byteVal) then decoded.append(byteVal.toChar)
          else appendUpperHex(decoded, byteVal)
          i += 3
        else
          decoded.append(c)
          i += 1

      val s = decoded.toString
      if s.contains("//") then invalid("empty path segments ('//') are not allowed")
      val withoutLeading = if s.startsWith("/") then s.substring(1) else s
      val withoutTrailing = if withoutLeading.endsWith("/") then withoutLeading.dropRight(1) else withoutLeading
      if withoutTrailing.isEmpty then PathSpec.Any
      else
        val segs = withoutTrailing.split("/", -1)
        if segs.exists(seg => seg.isEmpty || seg == "." || seg == "..") then
          invalid("empty, '.', or '..' path segments are not allowed")
        val cleaned = segs.mkString("/")
        val canonicalPath =
          if cleaned == "*" || cleaned == "**" then ""
          else if cleaned.endsWith("/**") && cleaned.length > 3 then cleaned.dropRight(3)
          else cleaned
        if canonicalPath.isEmpty then PathSpec.Any
        else if !PathGlobChars.exists(canonicalPath.contains(_)) then PathSpec.Prefix(canonicalPath)
        else
          val literalPrefix = leadingLiteralSegments(canonicalPath)
          val allowMatchers = PathGlob.subtreePatterns(canonicalPath, caseSensitive = true)
          val denyMatchers = PathGlob.subtreePatterns(canonicalPath, caseSensitive = false)
          PathSpec.Glob(canonicalPath, literalPrefix, allowMatchers, denyMatchers)

  private def leadingLiteralSegments(glob: String): String =
    glob.split('/').takeWhile(seg => !PathGlobChars.exists(seg.contains(_))).mkString("/")

  // ── canonical formatting ──────────────────────────────────────────

  private def formatBareHost(normHost: String): String =
    if normHost.contains(':') && !normHost.contains('*') then GlobMatcher.compressIpv6(normHost)
    else normHost

  private def formatCanonical(
    scheme: Option[String],
    normHost: String,
    port: PortSpec,
    path: PathSpec,
  ): String =
    val hostText =
      val h = formatBareHost(normHost)
      if h.contains(':') && !h.startsWith("[") then s"[$h]" else h
    val schemePrefix = scheme.fold("")(s => s"$s://")
    val portSuffix = (scheme, port) match
      case (Some(_), PortSpec.Any) => ":*"
      case (Some(s), PortSpec.Exact(p)) if p != defaultPort(s) => s":$p"
      case (None, PortSpec.Exact(p)) => s":$p"
      case _ => ""
    val pathSuffix = path match
      case PathSpec.Any => ""
      case PathSpec.Prefix(p) => s"/$p"
      case PathSpec.Glob(g, _, _, _) => s"/$g"
    s"$schemePrefix$hostText$portSuffix$pathSuffix"

  // ── coverage & overlap helpers ────────────────────────────────────

  private def within(path: String, prefix: String): Boolean =
    path == prefix || (path.length > prefix.length && path.startsWith(prefix) && path.charAt(prefix.length) == '/')

  private def withinIgnoreCase(path: String, prefix: String): Boolean =
    path.equalsIgnoreCase(prefix) ||
      (path.length > prefix.length &&
        path.regionMatches(true, 0, prefix, 0, prefix.length) &&
        path.charAt(prefix.length) == '/')

  private def prefixesOverlapIgnoreCase(a: String, b: String): Boolean =
    a.isEmpty || b.isEmpty || withinIgnoreCase(a, b) || withinIgnoreCase(b, a)

  private def schemesCover(granted: Option[String], requested: Option[String]): Boolean =
    granted.isEmpty || granted == requested

  private def schemesOverlap(a: Option[String], b: Option[String]): Boolean =
    a.isEmpty || b.isEmpty || a == b

  private def portsCover(granted: PortSpec, requested: PortSpec, requestedScheme: Option[String]): Boolean =
    granted match
      case PortSpec.Any => true
      case PortSpec.Default =>
        requested match
          case PortSpec.Default => true
          case PortSpec.Exact(p) => requestedScheme.exists(defaultPort(_) == p)
          case PortSpec.Any => false
      case PortSpec.Exact(gp) =>
        requested match
          case PortSpec.Exact(rp) => gp == rp
          case PortSpec.Default => requestedScheme.exists(defaultPort(_) == gp)
          case PortSpec.Any => false

  private def portsOverlapDeny(
    requestedPort: PortSpec,
    requestedScheme: Option[String],
    deniedPort: PortSpec
  ): Boolean =
    deniedPort match
      case PortSpec.Any | PortSpec.Default => true
      case PortSpec.Exact(dp) =>
        requestedPort match
          case PortSpec.Any => true
          case PortSpec.Exact(rp) => rp == dp
          case PortSpec.Default =>
            requestedScheme.fold(dp == 80 || dp == 443)(defaultPort(_) == dp)

  private def hostsCover(granted: NetworkPattern, requested: NetworkPattern): Boolean =
    GlobMatcher.matchesNormalizedHost(requested.rawHost, requested.normHost, granted.normHost)

  private def hostsOverlap(a: NetworkPattern, b: NetworkPattern): Boolean =
    GlobMatcher.matchesNormalizedHost(a.rawHost, a.normHost, b.normHost) ||
      GlobMatcher.matchesNormalizedHost(b.rawHost, b.normHost, a.normHost) ||
      (a.normHost.contains('*') && b.normHost.contains('*') && starGlobsOverlap(a.normHost, b.normHost))

  /** Exact intersection check for two `*`-only patterns (e.g. `api.*` and `*.internal`). */
  private def starGlobsOverlap(a: String, b: String): Boolean =
    val m = a.length
    val n = b.length
    val dp = Array.ofDim[Boolean](m + 1, n + 1)
    dp(m)(n) = true
    var i = m
    while i >= 0 do
      var j = n
      while j >= 0 do
        if i < m || j < n then
          dp(i)(j) =
            if i < m && a.charAt(i) == '*' then dp(i + 1)(j) || (j < n && dp(i)(j + 1))
            else if j < n && b.charAt(j) == '*' then dp(i)(j + 1) || (i < m && dp(i + 1)(j))
            else i < m && j < n && a.charAt(i) == b.charAt(j) && dp(i + 1)(j + 1)
        j -= 1
      i -= 1
    dp(0)(0)

  private def pathsCover(granted: PathSpec, requested: PathSpec): Boolean = (granted, requested) match
    case (PathSpec.Any, _) => true
    case (_, PathSpec.Any) => false
    case (PathSpec.Prefix(gp), PathSpec.Prefix(rp)) => within(rp, gp)
    case (PathSpec.Prefix(gp), PathSpec.Glob(_, rLiteralPrefix, _, _)) =>
      rLiteralPrefix.nonEmpty && within(rLiteralPrefix, gp)
    case (PathSpec.Glob(_, _, gMatchers, _), PathSpec.Prefix(rp)) =>
      gMatchers.exists(_.matcher(Interruptible(rp)).matches())
    case (PathSpec.Glob(gg, _, _, _), PathSpec.Glob(rg, _, _, _)) => gg == rg

  private def pathsOverlapIgnoreCase(a: PathSpec, b: PathSpec): Boolean = (a, b) match
    case (PathSpec.Any, _) | (_, PathSpec.Any) => true
    case (PathSpec.Prefix(ap), PathSpec.Prefix(bp)) => withinIgnoreCase(ap, bp) || withinIgnoreCase(bp, ap)
    case (PathSpec.Prefix(prefix), glob: PathSpec.Glob) => prefixOverlapsGlobIgnoreCase(prefix, glob)
    case (glob: PathSpec.Glob, PathSpec.Prefix(prefix)) => prefixOverlapsGlobIgnoreCase(prefix, glob)
    case (PathSpec.Glob(_, aLit, _, _), PathSpec.Glob(_, bLit, _, _)) => prefixesOverlapIgnoreCase(aLit, bLit)

  /** Check whether a literal path prefix and a path glob can match a common concrete path (ignoring case). */
  private def prefixOverlapsGlobIgnoreCase(prefix: String, glob: PathSpec.Glob): Boolean =
    if glob.denyMatchers.exists(_.matcher(Interruptible(prefix)).matches()) then true
    else if glob.canonical.contains('{') then prefixesOverlapIgnoreCase(prefix, glob.literalPrefix)
    else
      val pSegs = prefix.split('/')
      val gSegs = glob.canonical.split('/')
      val limit = math.min(pSegs.length, gSegs.length)
      var i = 0
      var compatible = true
      var sawDoubleStar = false
      while i < limit && compatible && !sawDoubleStar do
        val gSeg = gSegs(i)
        if gSeg.contains("**") then sawDoubleStar = true
        else if !PathGlob.pattern(gSeg, caseSensitive = false).matcher(Interruptible(pSegs(i))).matches() then
          compatible = false
        i += 1
      compatible
