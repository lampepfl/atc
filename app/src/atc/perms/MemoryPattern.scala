package atc.perms

import atc.platform.{Interruptible, PathGlob}

import java.util.Locale
import java.util.regex.Pattern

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
    if raw.exists(c => c.isControl || c == '\u0000') then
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
      if allowTrailingSlash then trimmed.reverse.dropWhile(_ == '/').reverse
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
      case Kind.Anchored(matchers) => matchers.exists(_.matcher(Interruptible(lower)).matches())
      case Kind.Component(glob, _) =>
        lower.split('/').exists(seg => glob.matcher(Interruptible(seg)).matches())

  /** How this pattern can match keys strictly beneath `namespace`, or `None` when it already
    * matches `namespace` or cannot match any descendant of `namespace`. */
  private[perms] def descendantUnder(namespace: String): Option[MemoryPattern.Descendant] =
    val lower = namespace.toLowerCase(Locale.ROOT)
    if matches(lower) then None
    else
      kind match
        case Kind.All => None
        case Kind.Exact(target) if target != lower && MemoryKey.within(target, lower) =>
          Some(MemoryPattern.Descendant.Exact(target))
        case Kind.Anchored(_) =>
          val firstLiteralPrefix = raw.toLowerCase(Locale.ROOT).takeWhile(c => !MemoryPattern.GlobChars.contains(c))
            .reverse.dropWhile(_ == '/').reverse
          val couldIntersect =
            firstLiteralPrefix.isEmpty ||
              MemoryKey.within(firstLiteralPrefix, lower) ||
              MemoryKey.within(lower, firstLiteralPrefix)
          Option.when(couldIntersect)(MemoryPattern.Descendant.Anchored(raw))
        case Kind.Component(_, literal) =>
          Some(MemoryPattern.Descendant.Component(raw, literal))
        case _ => None

  override def toString: String = raw

object MemoryPattern:
  private[perms] enum Descendant:
    case Exact(target: String)
    case Anchored(raw: String)
    case Component(raw: String, literal: Option[String])

  private enum Kind:
    case All
    case Exact(target: String)
    case Anchored(matchers: List[Pattern])
    case Component(glob: Pattern, literal: Option[String])

  private val GlobChars = "*?[{"

  /** Parse a configured memory pattern. Throws `IllegalArgumentException` on invalid patterns. */
  def apply(pattern: String): MemoryPattern =
    if pattern.exists(c => c.isControl || c == '\u0000') then
      throw IllegalArgumentException(
        s"invalid memory pattern '${PermissionRequest.visible(pattern)}': control characters are not allowed"
      )
    val trimmed = pattern.trim
    if trimmed.isEmpty then throw IllegalArgumentException("memory pattern must not be blank")
    if trimmed.contains('\\') then
      throw IllegalArgumentException(s"invalid memory pattern '$pattern': use '/' separators, not '\\'")
    if trimmed.startsWith("/") then
      throw IllegalArgumentException(s"invalid memory pattern '$pattern': must not start with '/'")
    val withoutTrailing = trimmed.reverse.dropWhile(_ == '/').reverse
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
      val isLiteral = !GlobChars.exists(canonical.contains(_))
      new MemoryPattern(pattern, Kind.Component(PathGlob.pattern(canonical), Option.when(isLiteral)(canonical)))
    else if !GlobChars.exists(canonical.contains(_)) then new MemoryPattern(pattern, Kind.Exact(canonical))
    else new MemoryPattern(pattern, Kind.Anchored(globOrDescendantMatchers(canonical)))

  private def globOrDescendantMatchers(glob: String): List[Pattern] =
    val direct = PathGlob.pattern(glob)
    if direct.matcher("").matches() then List(PathGlob.pattern("**"))
    else List(direct, PathGlob.pattern(s"$glob/**"))

/** One configured memory permission rule. Symmetric with [[FileRule]]:
  * a project config rule (`projectOnly = true`) may grant access only within `project/...`,
  * while its access ceiling, classification, and locking apply wherever it matches. */
final case class MemoryRule(
  pattern: MemoryPattern,
  access: Option[Access],
  classified: Option[Boolean],
  locked: Boolean = false,
  projectOnly: Boolean = false,
):
  /** Whether this rule may grant `key` access, or only restrict it. */
  def grants(key: String): Boolean = !projectOnly || MemoryKey.isProject(key)

  /** A rule that only marks namespaces classified; summaries fold these. */
  def classifiedOnly: Boolean = classified.contains(true) && access.isEmpty && !locked

  def describe: String =
    val parts = List(
      access.map(a => s"access=${a.label}"),
      classified.filter(identity).map(_ => "classified"),
      Option.when(locked)("locked"),
    ).flatten
    val note = Option.when(
      projectOnly && access.exists(_ != Access.None)
    )("from the project config, granting project memory only")
    s"$pattern: ${if parts.isEmpty then "(no constraint)" else parts.mkString(", ")}${note.fold("")(n => s" ($n)")}"
