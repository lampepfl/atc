package atc.perms

import atc.platform.{Interruptible, PathGlob}

import java.util.Locale
import java.util.regex.Pattern
import scala.annotation.tailrec

/** Top-level storage scope of a persistent memory key. */
enum MemoryScope(val label: String):
  case Project extends MemoryScope("project")
  case Global extends MemoryScope("global")

/** Normalization and validation for canonical persistent memory keys and namespaces.
  *
  * Every memory key is a slash-separated lowercase path rooted at `project/...` or
  * `global/...` (e.g. `"project/arch/sandbox"`, `"global/prefs/style"`). Lowercasing
  * ensures policy rules such as `secrets` match identically on every OS and cannot be
  * bypassed with alternate casing. */
object MemoryKey:
  val MaxDepth: Int = 8
  val MaxLength: Int = 200
  private val SegmentRe = "^[a-z0-9][a-z0-9._-]{0,63}$".r

  /** Validate and normalize a memory namespace (`"project"`, `"global"`, or a subpath). */
  def normalizeNamespace(raw: String): String =
    val cleaned = checkRaw(raw, allowTrailingSlash = true)
    val parts = cleaned.split('/').toList
    validateParts(raw, parts, minSegments = 1)
    parts.mkString("/")

  /** Validate and normalize a concrete memory entry key (requires at least `<scope>/<name>`). */
  def normalizeKey(raw: String): String =
    val cleaned = checkRaw(raw, allowTrailingSlash = false)
    val parts = cleaned.split('/').toList
    validateParts(raw, parts, minSegments = 2)
    parts.mkString("/")

  /** Normalize an optional namespace prefix (`""` means all scopes; otherwise a namespace). */
  def normalizePrefix(raw: String): String =
    if raw.trim.isEmpty then ""
    else normalizeNamespace(raw)

  /** True when `key` equals `namespace` or lies strictly beneath it. */
  def within(key: String, namespace: String): Boolean =
    key == namespace || key.startsWith(namespace + "/")

  /** True when `keyOrNamespace` lies in the `project` scope. */
  def isProject(keyOrNamespace: String): Boolean = within(keyOrNamespace, MemoryScope.Project.label)

  /** True when `keyOrNamespace` lies in the `global` scope. */
  def isGlobal(keyOrNamespace: String): Boolean = within(keyOrNamespace, MemoryScope.Global.label)

  /** Scope of an already-normalized key or namespace. */
  def scopeOf(normalized: String): MemoryScope =
    if isGlobal(normalized) then MemoryScope.Global else MemoryScope.Project

  private def checkRaw(raw: String, allowTrailingSlash: Boolean): String =
    if raw.exists(_.isControl) then
      throw IllegalArgumentException(
        s"Invalid memory key '${PermissionRequest.visible(raw)}': control characters are not allowed."
      )
    val trimmed = raw.trim
    if trimmed.isEmpty then
      throw IllegalArgumentException("Memory key must not be empty (use 'project/...' or 'global/...').")
    if trimmed.contains('\\') then
      throw IllegalArgumentException(s"Invalid memory key '$raw': use '/' separators, not '\\'.")
    if trimmed.startsWith("/") then
      throw IllegalArgumentException(s"Invalid memory key '$raw': must not start with '/'.")
    val stripped =
      if allowTrailingSlash then stripTrailingSlashes(trimmed)
      else
        if trimmed.endsWith("/") then
          throw IllegalArgumentException(s"Invalid memory key '$raw': entry key must not end with '/'.")
        trimmed
    if stripped.isEmpty then
      throw IllegalArgumentException("Memory key must not be empty (use 'project/...' or 'global/...').")
    val lower = stripped.toLowerCase(Locale.ROOT)
    if lower.length > MaxLength then
      throw IllegalArgumentException(s"Memory key exceeds the $MaxLength-character limit (got ${lower.length}).")
    lower

  private[perms] def stripTrailingSlashes(s: String): String =
    var end = s.length
    while end > 0 && s.charAt(end - 1) == '/' do end -= 1
    if end == s.length then s else s.substring(0, end)

  private def validateParts(raw: String, parts: List[String], minSegments: Int): Unit =
    if parts.exists(_.isEmpty) then
      throw IllegalArgumentException(s"Invalid memory key '$raw': empty path segments ('//') are not allowed.")
    if parts.size > MaxDepth then
      throw IllegalArgumentException(s"Invalid memory key '$raw': exceeds maximum nesting depth of $MaxDepth.")
    val root = parts.head
    if root != MemoryScope.Project.label && root != MemoryScope.Global.label then
      throw IllegalArgumentException(
        s"Memory key '$raw' must start with 'project/' or 'global/' (e.g. 'project/$root')."
      )
    if parts.size < minSegments then
      throw IllegalArgumentException(
        s"Memory key '$raw' names a scope root; provide a key beneath it (e.g. '$root/notes')."
      )
    parts.foreach: seg =>
      if seg == "." || seg == ".." || !SegmentRe.matches(seg) then
        throw IllegalArgumentException(
          s"Invalid memory segment '$seg' in '$raw': use 1-64 lowercase letters, digits, '.', '_' or '-', starting with a letter or digit."
        )

/** A memory namespace/key pattern from configuration (`"memory"` rules):
  *
  *  - `"project"` or `"global"` (and trailing wildcard descendants): matches that scope
  *    root and every key beneath it (never matches `"global/project/..."` or `"project/global/..."`);
  *  - `"*"` or `"**"`: matches every memory namespace and key;
  *  - pattern containing `/`: root-anchored glob covering the matched path and its subtree
  *    (`"project/notes"`, `"global/prefs/style*"`, `"project/app/secret*"`);
  *  - any other bare pattern without `/`: matches any key segment at any depth
  *    (`"secrets"`, `"credentials"`, `"*.secret"`), covering that segment and its subtree.
  *
  * All matching is case-insensitive (`Locale.ROOT` lowercase) on every platform. */
final class MemoryPattern private (val raw: String, private val kind: MemoryPattern.Kind):
  import MemoryPattern.*

  def matches(keyOrNamespace: String): Boolean =
    val lower = keyOrNamespace.toLowerCase(Locale.ROOT)
    kind match
      case Kind.All => true
      case Kind.Exact(target) => MemoryKey.within(lower, target)
      case Kind.Anchored(_, matchers, _) => matchers.exists(_.matcher(Interruptible(lower)).matches())
      case Kind.ComponentLiteral(literal) => hasSegment(lower, literal)
      case Kind.ComponentGlob(glob) =>
        lower.split('/').exists(seg => glob.matcher(Interruptible(seg)).matches())

  /** Whether this pattern could match any key inside `scope`. */
  private[perms] def canMatchUnder(scope: MemoryScope): Boolean = kind match
    case Kind.All | Kind.ComponentLiteral(_) | Kind.ComponentGlob(_) => true
    case Kind.Exact(target) => MemoryKey.within(target, scope.label)
    case Kind.Anchored(_, _, scopes) => scopes.contains(scope)

  /** How this pattern can match keys strictly beneath `namespace`, or `None` when it already
    * matches `namespace` or cannot match any descendant of `namespace`. */
  private[perms] def descendantUnder(namespace: String): Option[Descendant[String]] =
    val lower = namespace.toLowerCase(Locale.ROOT)
    if matches(lower) then None
    else
      kind match
        case Kind.All => None
        case Kind.Exact(target) if target != lower && MemoryKey.within(target, lower) =>
          Some(Descendant.Exact(target, target))
        case Kind.Anchored(rootPrefix, _, _) =>
          val couldIntersect =
            rootPrefix.isEmpty ||
              MemoryKey.within(rootPrefix, lower) ||
              MemoryKey.within(lower, rootPrefix)
          Option.when(couldIntersect):
            val checkRoot = if rootPrefix.nonEmpty && MemoryKey.within(rootPrefix, lower) then rootPrefix else lower
            Descendant.Anchored(checkRoot, raw)
        case Kind.ComponentLiteral(literal) =>
          Some(Descendant.LiteralComponent(s"$lower/$literal", literal))
        case Kind.ComponentGlob(_) =>
          Some(Descendant.GlobComponent(raw))
        case _ => None

  override def toString: String = raw

object MemoryPattern:
  private enum Kind:
    case All
    case Exact(target: String)
    /** `rootPrefix` is the literal directory prefix before the first glob-bearing segment (may be empty). */
    case Anchored(rootPrefix: String, matchers: List[Pattern], scopes: Set[MemoryScope])
    case ComponentLiteral(literal: String)
    case ComponentGlob(glob: Pattern)

  private val GlobChars = "*?[{"

  private def hasSegment(path: String, segment: String): Boolean =
    val len = path.length
    val segLen = segment.length
    @tailrec
    def loop(start: Int): Boolean =
      val slash = path.indexOf('/', start)
      val end = if slash < 0 then len else slash
      if end - start == segLen && path.regionMatches(start, segment, 0, segLen) then true
      else if slash < 0 then false
      else loop(slash + 1)
    loop(0)

  /** Parse a configured memory pattern. Throws `IllegalArgumentException` on invalid patterns. */
  def apply(pattern: String): MemoryPattern =
    if pattern.exists(_.isControl) then
      throw IllegalArgumentException(
        s"invalid memory pattern '${PermissionRequest.visible(pattern)}': control characters are not allowed"
      )
    val trimmed = pattern.trim
    if trimmed.isEmpty then throw IllegalArgumentException("memory pattern must not be blank")
    if trimmed.contains('\\') then
      throw IllegalArgumentException(s"invalid memory pattern '$pattern': use '/' separators, not '\\'")
    if trimmed.startsWith("/") then
      throw IllegalArgumentException(s"invalid memory pattern '$pattern': must not start with '/'")
    val withoutTrailing = MemoryKey.stripTrailingSlashes(trimmed)
    if withoutTrailing.isEmpty then throw IllegalArgumentException(s"invalid memory pattern '$pattern'")
    val lower = withoutTrailing.toLowerCase(Locale.ROOT)
    val parts = lower.split('/').toList
    if parts.exists(p => p.isEmpty || p == "." || p == "..") then
      throw IllegalArgumentException(s"invalid memory pattern '$pattern': empty, '.', or '..' segments are not allowed")
    val canonical = if lower.endsWith("/**") && lower.length > 3 then lower.dropRight(3) else lower
    if canonical == "*" || canonical == "**" then new MemoryPattern(pattern, Kind.All)
    else if canonical == MemoryScope.Project.label || canonical == MemoryScope.Global.label then
      new MemoryPattern(pattern, Kind.Exact(canonical))
    else if !canonical.contains('/') then
      if GlobChars.exists(canonical.contains(_)) then
        new MemoryPattern(pattern, Kind.ComponentGlob(PathGlob.pattern(canonical, caseSensitive = true)))
      else new MemoryPattern(pattern, Kind.ComponentLiteral(canonical))
    else
      canonical.indexWhere(GlobChars.contains) match
        case -1 => new MemoryPattern(pattern, Kind.Exact(canonical))
        case firstGlob =>
          val boundary = canonical.lastIndexOf('/', firstGlob)
          val rootPrefix = if boundary < 0 then "" else canonical.substring(0, boundary)
          val matchers = PathGlob.subtreePatterns(canonical, caseSensitive = true)
          val scopes =
            if rootPrefix.nonEmpty then MemoryScope.values.filter(s => MemoryKey.within(rootPrefix, s.label)).toSet
            else
              val firstSeg = canonical.takeWhile(_ != '/')
              if firstSeg.contains('{') then MemoryScope.values.toSet
              else
                val segPat = PathGlob.pattern(firstSeg, caseSensitive = true)
                MemoryScope.values.filter(s => segPat.matcher(Interruptible(s.label)).matches()).toSet
          new MemoryPattern(pattern, Kind.Anchored(rootPrefix, matchers, scopes))

/** One configured memory permission rule. Symmetric with [[FileRule]]:
  * a project config rule (`projectOnly = true`) may grant access only within `project/...`,
  * while its access ceiling, classification, and locking apply wherever it matches. */
final case class MemoryRule(
  pattern: MemoryPattern,
  access: Option[Access],
  classified: Option[Boolean],
  locked: Boolean = false,
  projectOnly: Boolean = false,
) extends RuleLike[String]:
  private[perms] def rawPattern: String = pattern.raw

  /** Whether this rule may grant `key` access, or only restrict it. */
  def grants(key: String): Boolean = !projectOnly || MemoryKey.isProject(key)

  protected def grantNote: Option[String] =
    Option.when(projectOnly && access.exists(_ != Access.None))(
      "from the project config, granting project memory only"
    )
