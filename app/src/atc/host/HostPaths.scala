package atc.host

import atc.{Debug, ScalaSource}
import atc.perms.{Perm, ScopeId}
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, LinkOption, Path, Paths, StandardOpenOption}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try, Using}
import scala.util.control.NonFatal

/** Path resolution, permission checks and the checked primitives behind [[FileEntryImpl]] and
  * command redirection. Paths are canonicalized by [[canonical]] before any policy check. */
private[host] trait HostPaths:
  self: Host =>

  /** Resolve a path against the host working directory and canonicalize it for
    * policy evaluation, including symlinks and dangling write targets. */
  private[atc] def canonical(path: String): Path = PlatformPath.canonical(absolute(path))

  /** Resolve `path` relative to `base` (such as a command's `workingDir`) and canonicalize it. */
  private[host] def canonicalFrom(base: Path, path: String): Path = PlatformPath.canonical(absolute(path, base))

  /** The path a `FileEntry` names: canonical, except that a final link stays itself under its
    * canonical parent, so that `delete` removes the link and not its target. */
  private[host] def entryPath(path: String): Path =
    val lexical = absolute(path).toAbsolutePath.nn.normalize.nn
    val parent = lexical.getParent
    val name = lexical.getFileName
    if parent != null && name != null && PlatformPath.isLink(lexical) then
      PlatformPath.canonical(parent) / name
    else PlatformPath.canonical(lexical)

  private def absolute(path: String, base: Path = cwd): Path =
    val raw = PlatformPath.parse(path)
    // Canonicalizing a UNC path contacts its server (DNS, SMB) before any permission check,
    // so even a read-only file system inside `Classified.map` could reach the network.
    if PlatformPath.isUnc(raw) && raw.getRoot != cwd.getRoot then
      throw IllegalArgumentException(
        s"UNC path ${ScalaSource.stringLiteral(path)} is not supported outside the working directory's share"
      )
    if raw.isAbsolute then raw else base / raw

  /** `operation` carries its own preposition, so that it reads as a phrase in
    * front of the path (`read '/x'`, `running a command in '/x'`). */
  private def denied(path: Path, operation: String, permission: Perm, hint: String): SecurityException =
    val shown = PlatformPath.portable(path)
    val guidance =
      if permission.locked then
        "The file rule is locked. Permission requests cannot widen access; the user must change the configuration."
      else hint
    SecurityException(
      s"Access denied: $operation '$shown' is not permitted (current permission: ${permission.describe}). $guidance"
    )

  private[host] def requireRead(scope: ScopeId, path: Path, operation: String): Perm =
    requireAccess(scope, path, operation, write = false)

  /** Inside a `classified` block only classified paths may change: any other change is an
    * effect outside the block, which could depend on its content. */
  private[host] def requireWrite(scope: ScopeId, path: Path, operation: String): Perm =
    val permission = requireAccess(scope, path, operation, write = true)
    if !permission.classified && policy.sealedScope(scope) then
      throw SecurityException(
        s"Access denied: '${PlatformPath.portable(path)}' is not a classified path; a classified block changes only classified paths, since anything else would declassify its content."
      )
    permission

  private def requireAccess(scope: ScopeId, path: Path, operation: String, write: Boolean): Perm =
    val permission = policy.effective(scope, path)
    if !(if write then permission.canWrite else permission.canRead) then
      val access = if write then "Access.Write" else "Access.Read"
      // A request names a path that is resolved, so a link is granted through its directory.
      val requested = if PlatformPath.isLink(path) then Option(path.getParent).getOrElse(path) else path
      val shown = ScalaSource.stringLiteral(PlatformPath.portable(requested))
      throw denied(path, operation, permission, s"Use requestFiles($shown, $access, reason) { ... } to ask the user.")
    permission

  /** Refuse to reveal classified content, except inside a `classified` block, whose results stay classified. */
  private def requireNotClassified(
    scope: ScopeId,
    permission: Perm,
    path: Path,
    operation: String,
    alternative: String
  ): Unit =
    if permission.classified && !policy.sealedScope(scope) then
      throw SecurityException(
        s"Access denied: '${PlatformPath.portable(path)}' is classified; '$operation' would reveal its content. Use $alternative instead."
      )

  /** Require read access and that the content is not classified. `alternative`
    * names what to use instead on a classified path. */
  private[host] def requireReadable(scope: ScopeId, path: Path, operation: String, alternative: String): Perm =
    val permission = requireRead(scope, path, operation)
    requireNotClassified(scope, permission, path, operation, alternative)
    permission

  /** Require write access and that the target is not classified. */
  private[host] def requireWritable(
    scope: ScopeId,
    path: Path,
    operation: String,
    alternative: String = "writeClassified(path, classify(content))"
  ): Perm =
    val permission = requireWrite(scope, path, operation)
    requireNotClassified(scope, permission, path, operation, alternative)
    permission

  private[host] def ensureParent(path: Path): Unit = Option(path.getParent).foreach(Files.createDirectories(_))

  /** Run `body` and report what it changed at `path` through [[HostOutput.fileChanged]]. */
  private[host] def withFileChange[A](path: Path, operation: String)(body: => A): A =
    val before = FileChange.snapshot(path)
    val result =
      try body
      finally noteWrite(path)
    try
      FileChange.between(fromCwd(path), operation, before, FileChange.snapshot(path))
        .foreach(output.fileChanged)
    catch case NonFatal(error) => Debug.trace(error)
    result

  private[atc] def writeFile(scope: ScopeId, path: Path, content: String, append: Boolean): Unit =
    val permission = requireWritable(scope, path, if append then "append" else "write")
    changing(permission, path):
      ensureParent(path)
      if append then
        Files.writeString(path, content, StandardCharsets.UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND)
      else Files.writeString(path, content, StandardCharsets.UTF_8)
    ()

  private[host] def writeFileBytes(scope: ScopeId, path: Path, content: Array[Byte]): Unit =
    val permission = requireWritable(scope, path, "writeBytes")
    changing(permission, path):
      ensureParent(path)
      Files.write(path, content)
    ()

  /** Run a write, reported as a file change unless the path is classified, whose content no preview may show. */
  private[host] def changing[A](permission: Perm, path: Path)(body: => A): A =
    if permission.classified then body else withFileChange(path, "updated")(body)

  private[host] def writeClassifiedFile(scope: ScopeId, path: Path, content: Try[String]): Unit =
    // Check the target before inspecting the classified computation. Otherwise
    // its success or failure could become an observable bit.
    val permission = requireWrite(scope, path, "writeClassified")
    if !permission.classified then
      throw SecurityException(
        s"Access denied: '${PlatformPath.portable(path)}' is not a classified path; writing classified content there would declassify it."
      )
    ensureParent(path)
    // `exists` works on classified paths, so the target is created before the
    // computation is inspected: neither its failure nor content that cannot be
    // encoded may decide whether the file exists afterwards.
    try
      if !Files.exists(path) then OwnerOnlyFiles.create(path, Array.emptyByteArray)
    catch case NonFatal(_) => ()
    content match
      case Success(value) =>
        // Once the classified computation has been inspected, neither an I/O
        // failure, fatal errors included, nor its message may reach the agent:
        // either would reveal a success/failure bit, and an exception can quote
        // the content.
        // Do not recreate a missing target with default permissions after inspecting the value.
        val written = ClassifiedImpl.attempt:
          Files.writeString(
            path,
            value,
            StandardCharsets.UTF_8,
            StandardOpenOption.WRITE,
            StandardOpenOption.TRUNCATE_EXISTING,
            LinkOption.NOFOLLOW_LINKS
          )
        if written.isFailure then
          classifiedSinkFailed(s"writing '${PlatformPath.portable(path)}'")
      case Failure(_) => classifiedSinkFailed(s"writing '${PlatformPath.portable(path)}'")

  /** Visible children in deterministic sorted name order, resolving attributes, gitignore,
    * canonical target, and policy lazily as consumed (so bounded `search` avoids stat/canonical
    * work on unvisited entries). */
  private def visibleEntries(scope: ScopeId, dir: Path): Iterator[VisibleEntry] =
    val rawChildren =
      Using.resource(Files.list(dir).nn): stream =>
        stream.iterator.nn.asScala.toArray.sortBy(_.getFileName.toString)
    rawChildren.iterator.flatMap: entry =>
      try
        val attributes = Files.readAttributes(entry, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
        if gitIgnore.ignores(entry, attributes.isDirectory) then None
        else
          // Windows junctions and other reparse points are not reported as symbolic links,
          // but their NOFOLLOW attributes are `isOther`. Keep every final reparse point out
          // of recursive traversal and evaluate policy on what it actually reaches.
          val own = entry.toAbsolutePath.nn.normalize.nn
          val reached = PlatformPath.canonical(own)
          val isLink = attributes.isSymbolicLink || attributes.isOther
          val permission = policy.effective(scope, reached)
          Option.when(permission.canRead):
            // A link is listed under its own path, so that deleting it removes the link; its
            // own attributes do not describe what it reaches.
            if isLink then VisibleEntry(own, permission, isLink, Files.isDirectory(reached))
            else VisibleEntry(reached, permission, isLink, attributes.isDirectory)
      catch case NonFatal(_) => None

  private[host] def visibleChildren(scope: ScopeId, dir: Path): List[Path] =
    visibleEntries(scope, dir).map(_.path).toList

  /** Visible descendants in pre-order. Classified trees require an explicit
    * classified traversal, and symlinked directories are never followed. */
  private[host] def walkPaths(scope: ScopeId, dir: Path, intoClassified: Boolean): List[Path] =
    iteratePaths(scope, dir, intoClassified).map(_.path).toList

  private[host] def iteratePaths(scope: ScopeId, dir: Path, intoClassified: Boolean): Iterator[VisibleEntry] =
    def visit(current: Path, isRoot: Boolean): Iterator[VisibleEntry] =
      val entries =
        if isRoot then visibleEntries(scope, current)
        else
          try visibleEntries(scope, current)
          catch case NonFatal(_) => Iterator.empty
      entries.flatMap: entry =>
        val descend = !entry.isLink && entry.isDirectory && (intoClassified || !entry.permission.classified)
        Iterator.single(entry) ++ (if descend then visit(entry.path, isRoot = false) else Iterator.empty)
    visit(dir, isRoot = true)

  private lazy val canonicalCwd: Path = canonical(".")

  /** `path` relative to the working directory when inside it, with `/` separators. */
  private[host] def fromCwd(path: Path): String =
    PlatformPath.relativeTo(canonicalCwd, path).getOrElse(PlatformPath.portable(path))

  /** `absolute` relative to the working directory when inside it, with `/` separators. */
  private[host] def fromCwd(absolute: String): String = fromCwd(Paths.get(absolute).nn)

/** A listed directory entry: its canonical path, or a link's own path under its canonical
  * parent; the permission of what it reaches; whether the entry itself is a symlink or another
  * reparse point; and whether what it reaches is a directory. */
private[host] final case class VisibleEntry(path: Path, permission: Perm, isLink: Boolean, isDirectory: Boolean)
