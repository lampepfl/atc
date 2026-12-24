package atc.perms

import atc.platform.{Interruptible, PathGlob, Platform, PlatformPath}
import atc.platform.PlatformPath./

import java.nio.file.{Path, Paths}
import java.util.regex.Pattern

/** A path pattern from the configuration, in the style of gitignore (as in TACIT):
  *
  *  - no `/` in the pattern: matches any path component by glob
  *    (`.env`, `.env.*`, `node_modules`, `*.pem`)
  *  - relative pattern with `/`: relative to `base` (the project root for a project
  *    layer, or the working directory otherwise), supports `*`, `**`, `?`, `[…]`, and
  *    `{a,b}` (`src/main`, `build/[a-z]*`)
  *  - absolute pattern (or starting with `~`): matched against the absolute
  *    path (`/etc`, `~/notes`, `~/proj/x/build`)
  *  - `.` means `base` itself and `..` means `base`'s parent
  *  - a trailing `/` is stripped
  *
  * A pattern matches a path if it matches the path itself or any ancestor,
  * so a rule on a directory covers its whole subtree. Names compare the way the
  * filesystem does, case-insensitively on Windows and macOS: canonicalization
  * corrects the case of existing names only, so a rule must also cover a new name
  * spelled in another case.
  */
final class PathPattern private (val raw: String, private val kind: PathPattern.Kind):
  import PathPattern.*

  def matches(p: Path): Boolean = kind match
    case Kind.ComponentLiteral(literal) =>
      (0 until p.getNameCount).exists(i => Platform.samePathName(p.getName(i).toString, literal))
    case Kind.ComponentGlob(glob, _) =>
      (0 until p.getNameCount).exists(i => glob.matcher(Interruptible(p.getName(i).toString)).matches())
    case Kind.Anchored(root, matchers, _) =>
      PlatformPath.within(p, root) && {
        val relative =
          if p.getNameCount == root.getNameCount then ""
          else PlatformPath.portable(p.subpath(root.getNameCount, p.getNameCount).nn)
        matchers.exists(_.matcher(Interruptible(relative)).matches())
      }
    case Kind.Exact(path) => PlatformPath.within(p, path)

  /** [[matches]] for a path whose parent this pattern does not match. A component glob can then
    * match only the path's last name, since every other name is also the parent's. */
  private[perms] def matchesChild(p: Path): Boolean = kind match
    case Kind.ComponentLiteral(literal) =>
      Option(p.getFileName).exists(name => Platform.samePathName(name.toString, literal))
    case Kind.ComponentGlob(glob, _) =>
      Option(p.getFileName).exists(name => glob.matcher(Interruptible(name.toString)).matches())
    case _ => matches(p)

  /** How this pattern can match paths strictly beneath `p`, or `None` when it already matches `p`
    * or cannot match any descendant of `p`. */
  private[perms] def descendantUnder(p: Path, isDirectory: Boolean): Option[Descendant[Path]] =
    if matches(p) then None
    else
      kind match
        case Kind.Exact(target) if target != p && PlatformPath.within(target, p) =>
          Some(Descendant.Exact(target, PlatformPath.portable(p.relativize(target).nn)))
        case Kind.Anchored(root, _, _) if PlatformPath.within(root, p) =>
          Some(Descendant.Anchored(root, raw))
        case Kind.Anchored(root, _, _) if isDirectory && PlatformPath.within(p, root) =>
          Some(Descendant.Anchored(p, raw))
        case Kind.ComponentLiteral(literal) if isDirectory =>
          Some(Descendant.LiteralComponent(p / literal, literal))
        case Kind.ComponentGlob(_, _) if isDirectory =>
          Some(Descendant.GlobComponent(raw))
        case _ => None

  /** The pattern's shape, for rendering it into an OS sandbox profile. */
  def form: Form = kind match
    case Kind.ComponentLiteral(literal) => Form.Component(literal)
    case Kind.ComponentGlob(_, source) => Form.Component(source)
    case Kind.Anchored(root, _, glob) => Form.Anchored(root, glob)
    case Kind.Exact(path) => Form.Exact(path)

  /** Project this pattern from `project` onto isolate mode's `copy`, preserving
    * structural matching without re-parsing `copy` as a glob string. Returns `Nil`
    * when the rule already applies everywhere (`Component*`) or cannot match inside
    * `project`. */
  private[perms] def rebase(project: Path, copy: Path): List[PathPattern] =
    def moved(path: Path): Path =
      val rel = PlatformPath.relativeTo(project, path).getOrElse(".")
      if rel == "." then copy else copy.resolve(PlatformPath.native(rel)).nn.normalize.nn
    kind match
      case Kind.ComponentLiteral(_) | Kind.ComponentGlob(_, _) => Nil
      case Kind.Exact(path) =>
        if PlatformPath.within(path, project) then List(new PathPattern(raw, Kind.Exact(moved(path))))
        else if PlatformPath.within(project, path) then List(new PathPattern(raw, Kind.Exact(copy)))
        else Nil
      case Kind.Anchored(root, matchers, glob) =>
        if PlatformPath.within(root, project) then
          List(new PathPattern(raw, Kind.Anchored(moved(root), matchers, glob)))
        else if matches(project) then List(new PathPattern(raw, Kind.Exact(copy)))
        else if PlatformPath.within(project, root) then
          val prefix = PlatformPath.relativeTo(root, project).filter(_ != ".").map(_.split('/').toList).getOrElse(Nil)
          PathPattern.peelGlob(glob, prefix).map: residual =>
            if residual.isEmpty then new PathPattern(raw, Kind.Exact(copy))
            else
              val (litPrefix, rest) = PathPattern.splitGlob(residual)
              val base =
                if litPrefix.isEmpty then copy
                else copy.resolve(PlatformPath.native(litPrefix.stripSuffix("/"))).nn.normalize.nn
              if rest.isEmpty then new PathPattern(raw, Kind.Exact(base))
              else new PathPattern(raw, Kind.Anchored(base, PathPattern.globOrDescendantMatchers(rest), rest))
        else Nil

  override def toString: String = raw

object PathPattern:
  private enum Kind:
    /** Literal component name compared without regex using platform case semantics. */
    case ComponentLiteral(literal: String)
    /** Glob component pattern matched against each path name. */
    case ComponentGlob(glob: Pattern, source: String)
    /** `root` is an absolute, real path; matchers are applied to the path relative to it. */
    case Anchored(root: Path, matchers: List[Pattern], source: String)
    case Exact(path: Path)

  /** A pattern as a sandbox profile sees it: a real path and its subtree, a glob
    * relative to a real path (slash-separated), or a glob on any single name. */
  enum Form:
    case Exact(path: Path)
    case Anchored(root: Path, glob: String)
    case Component(glob: String)

  private val globChars = "*?[{"

  /** Parse `pattern`, resolving a relative one against `base`. Throws `IllegalArgumentException`
    * for a malformed glob or a path Windows cannot name safely. */
  def apply(pattern: String, base: Path): PathPattern =
    val expanded = PlatformPath.expandHome(pattern.trim)
    val trimmed = if PlatformPath.isRoot(expanded) then expanded else PlatformPath.stripTrailingSeparators(expanded)
    val path = if trimmed.isEmpty then "." else trimmed
    requireValid(PlatformPath.driveRelativeValidationError(path))
    if path == "." || path == ".." then
      val resolved = if path == "." then base else base / ".."
      new PathPattern(pattern, Kind.Exact(PlatformPath.canonical(resolved)))
    else if !PlatformPath.hasSeparator(path) then
      val isLiteral = !globChars.exists(path.contains(_))
      if isLiteral then
        requireValid(PlatformPath.validationError(path))
        new PathPattern(pattern, Kind.ComponentLiteral(path))
      else new PathPattern(pattern, Kind.ComponentGlob(PathGlob.pattern(path), path))
    else
      // Windows refuses `*`, `?` and several other glob characters in a Path,
      // so never hand the glob-bearing suffix to Paths.get. Split it as text,
      // parse only the literal prefix, and match the remainder in a stable
      // slash-separated form on every platform.
      val normalized = PlatformPath.slashSeparated(path)
      val (prefix, rest) = splitGlob(normalized)
      requireValid(PlatformPath.validationError(prefix))
      val literal = Paths.get(PlatformPath.native(prefix)).nn
      val root = if literal.isAbsolute then literal else base / literal
      if PlatformPath.isUnc(root) && !PlatformPath.sameRoot(root, base.toAbsolutePath.nn) then
        throw IllegalArgumentException(
          s"invalid Windows path: network share '${root.getRoot}' is outside the base share"
        )
      if rest.isEmpty then new PathPattern(pattern, Kind.Exact(PlatformPath.canonical(root)))
      else new PathPattern(pattern, Kind.Anchored(PlatformPath.canonical(root), globOrDescendantMatchers(rest), rest))

  private def requireValid(error: Option[String]): Unit =
    error.foreach(reason => throw IllegalArgumentException(s"invalid Windows path: $reason"))

  /** Split a slash-normalized pattern before the first glob-bearing component.
    * The returned prefix contains no characters Windows rejects in a Path. */
  private def splitGlob(value: String): (String, String) =
    value.indexWhere(globChars.contains) match
      case -1 => (value, "")
      case firstGlob =>
        val boundary = value.lastIndexOf('/', firstGlob)
        if boundary < 0 then ("", value)
        else (value.substring(0, boundary + 1), value.substring(boundary + 1))

  /** Matchers for the glob and for everything below what it matches. The syntax is slash-based on
    * every platform; matching is case-insensitive where the file system is. */
  private def globOrDescendantMatchers(glob: String): List[Pattern] =
    val direct = PathGlob.pattern(glob)
    if direct.matcher("").matches() then List(PathGlob.pattern("**"))
    else List(direct, PathGlob.pattern(s"$glob/**"))

  /** Residual globs under `prefix` for an anchored glob `glob` rooted above a project.
    * An empty string in the result means the project root itself is matched. */
  private def peelGlob(glob: String, prefix: List[String]): List[String] =
    def splitSegments(s: String): List[String] =
      val out = List.newBuilder[String]
      val cur = StringBuilder()
      var inClass = false
      var braces = 0
      var i = 0
      while i < s.length do
        val c = s.charAt(i)
        if inClass then
          if c == ']' then inClass = false
          cur.append(c)
        else if c == '[' then
          inClass = true
          cur.append(c)
        else if c == '{' then
          braces += 1
          cur.append(c)
        else if c == '}' && braces > 0 then
          braces -= 1
          cur.append(c)
        else if c == '/' && braces == 0 then
          out += cur.toString
          cur.clear()
        else cur.append(c)
        i += 1
      out += cur.toString
      out.result().filter(_.nonEmpty)

    def expandSlashBraces(s: String): List[String] =
      var inClass = false
      var depth = 0
      var open = -1
      var hasSlash = false
      val parts = List.newBuilder[String]
      val cur = StringBuilder()
      var i = 0
      while i < s.length do
        val c = s.charAt(i)
        if inClass then
          if c == ']' then inClass = false
          if depth > 0 then cur.append(c)
        else if c == '[' then
          inClass = true
          if depth > 0 then cur.append(c)
        else if c == '{' then
          if depth == 0 then
            open = i
            hasSlash = false
            cur.clear()
          else cur.append(c)
          depth += 1
        else if c == '}' && depth > 0 then
          depth -= 1
          if depth == 0 then
            if hasSlash then
              parts += cur.toString
              val head = s.substring(0, open)
              val tail = s.substring(i + 1)
              return parts.result().flatMap(alt => expandSlashBraces(head + alt + tail))
            else
              parts.clear()
              cur.clear()
          else cur.append(c)
        else if c == ',' && depth == 1 then
          parts += cur.toString
          cur.clear()
        else if depth > 0 then
          if c == '/' then hasSlash = true
          cur.append(c)
        i += 1
      List(s)

    def peel(g: List[String], p: List[String]): List[String] = (g, p) match
      case (Nil, Nil) => List("")
      case (Nil, _) => Nil
      case (gs, Nil) => List(gs.mkString("/"))
      case ("**" :: gTail, _ :: pTail) =>
        peel(gTail, p) ++ peel("**" :: gTail, pTail)
      case (gHead :: gTail, pHead :: pTail) if gHead.contains("**") =>
        val across = (1 to p.length).toList.flatMap: k =>
          if PathGlob.pattern(gHead).matcher(p.take(k).mkString("/")).matches() then peel(gTail, p.drop(k)) else Nil
        val joined = p.mkString("/")
        val beyond =
          if PathGlob.pattern(s"$gHead/**").matcher(joined).matches() ||
            PathGlob.pattern(gHead).matcher(s"$joined/x").matches()
          then List(("**" :: gTail).mkString("/"))
          else Nil
        across ++ beyond
      case (gHead :: gTail, pHead :: pTail) =>
        if PathGlob.pattern(gHead).matcher(pHead).matches() then peel(gTail, pTail) else Nil

    val results = expandSlashBraces(glob).flatMap(alt => peel(splitSegments(alt), prefix)).distinct
    if results.contains("") then List("") else results
