package atc.ui

import atc.Debug

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{
  AtomicMoveNotSupportedException,
  FileAlreadyExistsException,
  Files,
  LinkOption,
  Path,
  StandardCopyOption,
  StandardOpenOption,
}
import java.nio.file.attribute.{PosixFileAttributeView, PosixFilePermissions}
import java.util.concurrent.atomic.AtomicLong
import scala.util.control.NonFatal

/** Persistent prompt history (oldest first), stored one entry per line as
  * `<milliseconds>:<text>` with line breaks and backslashes escaped. */
private[ui] final class PromptHistory(file: Option[Path]):
  import PromptHistory.*

  private var kept: Vector[String] = file.fold(Vector.empty)(load)
  def entries: Vector[String] = kept

  /** Append `text` unless it is blank, starts with a space, or repeats the latest entry. */
  def add(text: String): Unit =
    if text.trim.nonEmpty && !text.startsWith(" ") && !kept.lastOption.contains(text) then
      kept = (kept :+ text).takeRight(MaxEntries)
      file.foreach: path =>
        val line = s"${System.currentTimeMillis}:${escape(text)}\n"
        attempt:
          createOwnerOnly(path)
          Files.write(path, line.getBytes(UTF_8), StandardOpenOption.APPEND)

  private def load(path: Path): Vector[String] =
    try
      // Decode all lines at once so a corrupted byte affects only its own character.
      val lines = String(Files.readAllBytes(path), UTF_8).linesIterator.filter(_.nonEmpty).toVector
      if lines.size > MaxFileLines then
        attempt(replaceOwnerOnly(path, lines.takeRight(MaxEntries).mkString("", "\n", "\n").getBytes(UTF_8)))
      lines.takeRight(MaxEntries).map: line =>
        val time = line.takeWhile(c => c >= '0' && c <= '9')
        unescape(if time.nonEmpty && line.startsWith(":", time.length) then line.substring(time.length + 1) else line)
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        Vector.empty

private[ui] object PromptHistory:
  private val MaxEntries = 1000
  /** Trim the history file back to [[MaxEntries]] once it exceeds this many lines. */
  private val MaxFileLines = 5000

  private def attempt(action: => Any): Unit =
    try
      val _ = action
    catch case NonFatal(e) => Debug.trace(e)

  private def escape(text: String): String =
    text.replace("\\", "\\\\").replace("\n", "\\n").replace("\r", "\\r")

  private def unescape(line: String): String =
    val out = java.lang.StringBuilder(line.length)
    var i = 0
    while i < line.length do
      val c = line.charAt(i)
      if c == '\\' && i + 1 < line.length then
        line.charAt(i + 1) match
          case 'n' => out.append('\n')
          case 'r' => out.append('\r')
          case other => out.append(other)
        i += 2
      else
        out.append(c)
        i += 1
    out.toString

  private val OwnerOnly = "rw-------"
  private lazy val OwnerOnlyAttr = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString(OwnerOnly))
  private val TempSeq = AtomicLong(0L)

  private def createOwnerOnly(path: Path): Unit =
    if !Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      try
        try Files.createFile(path, OwnerOnlyAttr)
        catch case _: UnsupportedOperationException => Files.createFile(path)
      catch case _: FileAlreadyExistsException => ()

  private def replaceOwnerOnly(target: Path, bytes: Array[Byte]): Unit =
    Option(target.getParent).foreach: parent =>
      val temp = parent.resolve(s".${target.getFileName}.${System.nanoTime()}-${TempSeq.incrementAndGet()}.tmp").nn
      var moved = false
      try
        createOwnerOnly(temp)
        Files.write(temp, bytes, StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE)
        try Files.move(temp, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        catch
          case _: AtomicMoveNotSupportedException =>
            Files.move(temp, target, StandardCopyOption.REPLACE_EXISTING)
        moved = true
      finally if !moved then attempt(Files.deleteIfExists(temp))

  /** Prepare the history file without following a final symlink and enforce owner-only
    * permissions on POSIX systems, since prompts may contain secrets. Returning a path under
    * the resolved parent also prevents parent-symlink swapping after validation. */
  def secure(path: Path): Path =
    val absolute = path.toAbsolutePath.nn.normalize.nn
    val parent = Option(absolute.getParent).getOrElse(
      throw IllegalArgumentException(s"history path has no parent: $path")
    )
    Files.createDirectories(parent)
    val resolved = parent.toRealPath().nn.resolve(absolute.getFileName.toString).nn
    if Files.isSymbolicLink(resolved) then
      throw IllegalArgumentException(s"refusing a symbolic link as the history file: $path")
    createOwnerOnly(resolved)
    if !Files.isRegularFile(resolved, LinkOption.NOFOLLOW_LINKS) then
      throw IllegalArgumentException(s"history path is not a regular file: $path")
    val posix =
      Option(Files.getFileAttributeView(resolved, classOf[PosixFileAttributeView], LinkOption.NOFOLLOW_LINKS))
    posix.foreach(_.setPermissions(PosixFilePermissions.fromString(OwnerOnly)))
    resolved
