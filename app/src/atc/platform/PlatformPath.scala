package atc.platform

import java.io.IOException
import java.nio.file.attribute.{BasicFileAttributes, DosFileAttributeView, PosixFilePermission}
import java.nio.file.{AccessDeniedException, FileSystemException, Files, LinkOption, Path, Paths}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Host-path parsing, display and validation. Agent-facing paths always use
  * forward slashes; input is converted to native separators only where the
  * current filesystem requires it. */
private[atc] object PlatformPath:
  extension (p: Path)
    def /(child: String): Path = p.resolve(child).nn
    def /(child: Path): Path = p.resolve(child).nn

  val userHome: Path = Paths.get(scala.util.Properties.userHome).nn

  /** Stable path text exposed to agent code and shown in prompts. */
  def portable(path: Path): String =
    val native = path.toString
    if Platform.isWindows then native.replace('\\', '/') else native

  /** [[portable]] text for messages to the user: under `~` when inside the home directory. */
  def display(path: Path): String =
    if within(path, userHome) then
      if path.getNameCount == userHome.getNameCount then "~"
      else "~/" + portable(path.subpath(userHome.getNameCount, path.getNameCount).nn)
    else portable(path)

  /** `target` relative to `base` with `/` separators when `target` lies inside `base`
    * (`"."` when equal), or `None` when outside. Both paths should already be normalized
    * in the same coordinate space (lexical or canonical). */
  def relativeTo(base: Path, target: Path): Option[String] =
    if within(target, base) then
      if target.getNameCount == base.getNameCount then Some(".")
      else Some(portable(target.subpath(base.getNameCount, target.getNameCount).nn))
    else None

  /** `target` formatted relative to `cwd` when inside it, otherwise as [[display]] shows it
    * (with `~/` shortening). Falls back to comparing against canonical `cwd` when `target` is
    * already canonical beneath a symlinked working directory. */
  def displayRelative(cwd: Path, target: Path): String =
    val base = cwd.toAbsolutePath.nn.normalize.nn
    val abs = target.toAbsolutePath.nn.normalize.nn
    relativeTo(base, abs)
      .orElse(relativeTo(canonical(base), abs))
      .getOrElse(display(abs))

  /** Whether `path` equals `root` or lies underneath it, using the host filesystem's case semantics. */
  def within(path: Path, root: Path): Boolean =
    if !Platform.caseInsensitivePaths then path == root || path.startsWith(root)
    else
      sameRoot(path, root) &&
      path.getNameCount >= root.getNameCount &&
      (0 until root.getNameCount).forall(i => Platform.samePathName(path.getName(i).toString, root.getName(i).toString))

  /** Whether `a` and `b` denote the same path after canonical resolution, using platform case semantics. */
  def samePath(a: Path, b: Path): Boolean =
    val left = canonical(a)
    val right = canonical(b)
    left.getNameCount == right.getNameCount && within(left, right)

  /** Whether two paths share the same root/UNC share (case-insensitively on Windows/macOS). */
  def sameRoot(left: Path, right: Path): Boolean =
    (Option(left.getRoot), Option(right.getRoot)) match
      case (Some(l), Some(r)) => Platform.samePathName(l.toString, r.toString)
      case (None, None) => true
      case _ => false

  /** `path` followed by each parent directory up to its root. */
  def ancestors(path: Path): Iterator[Path] =
    Iterator.iterate[Path | Null](path)(_.nn.getParent).takeWhile(_ != null).map(_.nn)

  /** Convert slash-based path text to the current filesystem's spelling. */
  def native(value: String): String =
    if Platform.isWindows then value.replace('/', Platform.fileSeparator) else value

  /** Normalize path text for slash-based matching without changing literal
    * backslashes on filesystems where they are ordinary filename characters. */
  def slashSeparated(value: String): String =
    if Platform.isWindows then value.replace('\\', '/') else value

  def hasSeparator(value: String): Boolean = value.exists(isSeparator)

  def isRoot(value: String): Boolean = (value.nonEmpty && value.forall(_ == '/')) ||
    (Platform.isWindows && (value.nonEmpty && value.forall(isSeparator) || WindowsRootRe.matches(value)))

  /** Remove path separators from the end. A root loses its separator too, so call
    * [[isRoot]] first when roots have special meaning. */
  def stripTrailingSeparators(value: String): String =
    value.take(value.lastIndexWhere(!isSeparator(_)) + 1)

  private inline def isSeparator(char: Char): Boolean =
    char == '/' || (Platform.isWindows && char == '\\')

  /** Resolve `~` and `~/...` using the process home directory. Both slash
    * spellings are accepted after `~`, on every platform; literal backslashes
    * under `~/` are preserved on POSIX filesystems. Implemented with pure
    * string operations so globs and unvalidated inputs never touch `java.nio` here
    * and leading extra slashes cannot escape the home directory. */
  def expandHome(value: String): String =
    if value == "~" then userHome.toString
    else if value.startsWith("~/") || value.startsWith("~\\") then
      val windowsSpelling = Platform.isWindows || value.startsWith("~\\")
      val trimmed = value.drop(2).dropWhile(c => c == '/' || (windowsSpelling && c == '\\'))
      val suffix =
        if Platform.isWindows then trimmed.replace('/', Platform.fileSeparator)
        else if windowsSpelling then trimmed.replace('\\', Platform.fileSeparator)
        else trimmed
      if suffix.isEmpty then userHome.toString
      else
        val base = stripTrailingSeparators(userHome.toString)
        (if base.isEmpty then Platform.fileSeparator.toString else base + Platform.fileSeparator) + suffix
    else value

  /** Parse path text from the user or the agent: expand `~`, refuse what [[validationError]]
    * refuses before `java.nio` sees the text, and convert it to a native `Path`, which may
    * be relative. Throws `IllegalArgumentException`. */
  def parse(value: String): Path =
    val expanded = expandHome(value)
    validationError(expanded).foreach: reason =>
      throw IllegalArgumentException(s"Invalid Windows path '$value': $reason")
    Paths.get(native(expanded)).nn

  /** Why a path is unsafe on the current platform, if it is unsafe. */
  def validationError(value: String): Option[String] =
    if Platform.isWindows then windowsValidationError(value) else None

  /** Drive-relative paths must be rejected even when their suffix contains a
    * glob and therefore cannot undergo full literal-path validation. */
  def driveRelativeValidationError(value: String): Option[String] =
    Option.when(Platform.isWindows && isDriveRelative(value))(DriveRelativeError)

  /** Why a path is unsafe under Win32 name resolution. Kept string-based so
    * callers can reject device namespaces before `java.nio` touches them. */
  def windowsValidationError(value: String): Option[String] =
    val normalized = value.replace('/', '\\')
    if normalized == "\\\\." || normalized == "\\\\?" || normalized == "\\??" ||
      normalized.startsWith("\\\\.\\") || normalized.startsWith("\\\\?\\") || normalized.startsWith("\\??\\")
    then
      Some("Win32 device namespaces are not allowed")
    else if isDriveRelative(normalized) then Some(DriveRelativeError)
    else
      val leadingSlash = normalized.startsWith("\\")
      normalized.split("\\\\+", -1).iterator.zipWithIndex
        .filterNot: (c, idx) =>
          c.isEmpty || c == "." || c == ".." || (idx == 0 && !leadingSlash && WindowsDriveRe.matches(c))
        .flatMap: (component, _) =>
          if component.contains(':') then Some("alternate data streams are not allowed")
          else if component.endsWith(".") || component.endsWith(" ") then
            Some("path components ending in a dot or space are not allowed")
          else
            val dot = component.indexOf('.')
            var stemEnd = if dot < 0 then component.length else dot
            while stemEnd > 0 && component.charAt(stemEnd - 1) == ' ' do stemEnd -= 1
            val stem = component.substring(0, stemEnd).toUpperCase(Locale.ROOT)
            val reserved =
              ReservedWindowsNames.contains(stem) || WindowsComRe.matches(stem) || WindowsLptRe.matches(stem)
            Option.when(reserved)(s"'$component' is a reserved Windows device name")
        .nextOption()

  /** A Windows path on a network share (`\\server\share\...`). */
  def isUnc(path: Path): Boolean =
    Platform.isWindows && Option(path.getRoot).exists(_.toString.startsWith("\\\\"))

  private val DriveRelativeError = "drive-relative paths such as 'C:work' are ambiguous; use 'C:/work'"
  private val WindowsRootRe = "(?i)^[a-z]:[\\\\/]+$".r
  private val WindowsDriveRe = "(?i)[a-z]:".r
  private val DriveRelativeRe = "(?i)^[a-z]:(?:$|[^\\\\].*)".r
  private val WindowsComRe = "COM[1-9¹²³]".r
  private val WindowsLptRe = "LPT[1-9¹²³]".r
  private val ReservedWindowsNames = Set("CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$", "CLOCK$")

  private def isDriveRelative(value: String): Boolean =
    DriveRelativeRe.matches(value.replace('/', '\\'))

  /** Whether `path` itself is a symbolic link, a Windows reparse point (such as a directory
    * junction), or another non-regular special filesystem entry (`isOther`, including Unix
    * FIFOs, sockets, and device nodes). */
  def isLink(path: Path): Boolean =
    try
      val attributes = Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
      attributes.isSymbolicLink || attributes.isOther
    catch case _: IOException => false

  /** Convert a path to absolute normalized form with every symbolic link resolved: the path
    * the policy evaluates and the operation then opens. Dangling links are resolved too,
    * because writing through one creates its target. No name of the result is a link the OS
    * would follow, so what is opened is what was judged; a path that cannot be resolved that
    * far, such as a link loop, an unresolvable reparse point, or a chain past [[MaxLinkDepth]],
    * is refused with a `FileSystemException`.
    *
    * The OS resolves a path that exists. Otherwise a name is missing, a link dangles, or the
    * kernel gave up on the links (it follows 32 to 40 in one lookup): then the nearest
    * ancestor it does resolve is real, and each name below is examined under a real parent,
    * where a lookup has no link left to follow and so cannot fail for their number. */
  def canonical(path: Path): Path =
    // The names below `current` still to be resolved, the next one first.
    val pending = java.util.ArrayDeque[Path]()
    var current: Path = path.toAbsolutePath.nn.normalize.nn
    var real = false
    while !real do
      try
        current = current.toRealPath().nn
        real = true
      catch
        case _: IOException =>
          val parent = current.getParent
          val name = current.getFileName
          if parent == null || name == null then real = true // a root that does not resolve
          else
            pending.push(name)
            current = parent
    var followed = 0
    while !pending.isEmpty do
      val name = pending.pop().nn
      name.toString match
        case "." => ()
        case ".." => current = Option(current.getParent).getOrElse(current)
        case _ =>
          val candidate = current / name
          try current = candidate.toRealPath().nn
          catch
            case _: IOException if Files.isSymbolicLink(candidate) =>
              followed += 1
              if followed > MaxLinkDepth then
                throw FileSystemException(path.toString, null, "Too many levels of symbolic links")
              val target = Files.readSymbolicLink(candidate).nn
              // A target with a root starts over from that root; a relative one continues here.
              // Windows takes `..` in a relative target as removing the name before it, not as
              // the parent of where that name leads, so there it starts over from the root too.
              val names =
                if target.getRoot != null then candidate.resolveSibling(target).nn
                else if Platform.isWindows then candidate.resolveSibling(target).nn.normalize.nn
                else target
              val namesRoot = names.getRoot
              if namesRoot != null then current = namesRoot
              for i <- names.getNameCount - 1 to 0 by -1 do pending.push(names.getName(i))
            case _: IOException if isLink(candidate) =>
              throw FileSystemException(path.toString, null, "Unresolvable link or reparse point")
            case _: IOException => current = candidate // a missing name
    current

  /** Links [[canonical]] follows itself, besides those the OS resolves. */
  private val MaxLinkDepth = 40

  /** Recursively delete `root` without ever following symbolic links or Windows
    * directory junctions/reparse points. Clears Windows DOS read-only attributes on
    * regular files and restores owner access on unreadable/read-only POSIX directories
    * inside the tree so confined scratch directories (`chmod 000`/`500`) and git
    * objects cannot leak on cleanup. */
  def deleteTree(root: Path): Unit =
    if !Files.exists(root, LinkOption.NOFOLLOW_LINKS) then return
    def unlockDir(dir: Path): Unit =
      if !Platform.isWindows then
        try
          val perms = Files.getPosixFilePermissions(dir, LinkOption.NOFOLLOW_LINKS).nn
          perms.add(PosixFilePermission.OWNER_READ)
          perms.add(PosixFilePermission.OWNER_WRITE)
          perms.add(PosixFilePermission.OWNER_EXECUTE)
          Files.setPosixFilePermissions(dir, perms)
        catch case NonFatal(_) => ()
    def deleteEntry(path: Path, isRegular: Boolean): Unit =
      try Files.deleteIfExists(path)
      catch
        case e: AccessDeniedException if Platform.isWindows && isRegular =>
          val view = Files.getFileAttributeView(path, classOf[DosFileAttributeView], LinkOption.NOFOLLOW_LINKS)
          if view == null || !view.readAttributes().nn.isReadOnly then throw e
          view.setReadOnly(false)
          Files.deleteIfExists(path)
      ()
    def walk(path: Path): Unit =
      val attrs =
        try Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
        catch case _: java.nio.file.NoSuchFileException => return
      if attrs.isSymbolicLink || attrs.isOther then deleteEntry(path, isRegular = false)
      else if attrs.isDirectory then
        unlockDir(path)
        val children =
          try Using.resource(Files.list(path).nn)(_.iterator.nn.asScala.toList)
          catch case _: java.nio.file.NoSuchFileException => Nil
        children.foreach(walk)
        deleteEntry(path, isRegular = false)
      else deleteEntry(path, isRegular = attrs.isRegularFile)
    walk(root)
