package atc.ui

import atc.Debug

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import java.nio.file.attribute.{PosixFileAttributeView, PosixFilePermissions}
import scala.util.control.NonFatal

/** The prompts typed so far, oldest first, kept in a file across sessions: a line per prompt,
  * `<milliseconds>:<text>` with line breaks and backslashes escaped. */
private[ui] final class PromptHistory(file: Option[Path]):
  import PromptHistory.*

  private var kept: Vector[String] = file.fold(Vector.empty)(load)
  def entries: Vector[String] = kept

  /** Remember `text`, unless it repeats the last prompt or starts with a space. */
  def add(text: String): Unit =
    if text.trim.nonEmpty && !text.startsWith(" ") && !kept.lastOption.contains(text) then
      kept = (kept :+ text).takeRight(MaxEntries)
      file.foreach: path =>
        val line = s"${System.currentTimeMillis}:${escape(text)}\n"
        attempt(Files.write(path, line.getBytes(UTF_8), StandardOpenOption.CREATE, StandardOpenOption.APPEND))

  private def load(path: Path): Vector[String] =
    try
      // Lines are decoded together, so a broken character costs that character, not the history.
      val lines = String(Files.readAllBytes(path), UTF_8).linesIterator.filter(_.nonEmpty).toVector
      if lines.size > MaxFileLines then
        attempt(Files.write(path, lines.takeRight(MaxEntries).mkString("", "\n", "\n").getBytes(UTF_8)))
      lines.takeRight(MaxEntries).map: line =>
        val time = line.takeWhile(_.isDigit)
        unescape(if time.nonEmpty && line.startsWith(":", time.length) then line.substring(time.length + 1) else line)
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        Vector.empty

private[ui] object PromptHistory:
  private val MaxEntries = 1000
  /** The file is cut back to the last [[MaxEntries]] once it holds more lines than this. */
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

  /** Prepare the history file without following a final symlink and make it owner-only on
    * POSIX systems: prompts can contain secrets. Returning a path under the resolved parent
    * also prevents a parent symlink from being swapped after this check. */
  def secure(path: Path): Path =
    val absolute = path.toAbsolutePath.nn.normalize.nn
    val parent = Option(absolute.getParent).getOrElse(
      throw IllegalArgumentException(s"history path has no parent: $path")
    )
    Files.createDirectories(parent)
    val resolved = parent.toRealPath().nn.resolve(absolute.getFileName.toString).nn
    if Files.isSymbolicLink(resolved) then
      throw IllegalArgumentException(s"refusing a symbolic link as the history file: $path")
    if !Files.exists(resolved, LinkOption.NOFOLLOW_LINKS) then
      try Files.createFile(resolved)
      catch case _: java.nio.file.FileAlreadyExistsException => () // a concurrent ATC created it; validated below
    if !Files.isRegularFile(resolved, LinkOption.NOFOLLOW_LINKS) then
      throw IllegalArgumentException(s"history path is not a regular file: $path")
    val posix =
      Option(Files.getFileAttributeView(resolved, classOf[PosixFileAttributeView], LinkOption.NOFOLLOW_LINKS))
    posix.foreach(_.setPermissions(PosixFilePermissions.fromString(OwnerOnly)))
    resolved
