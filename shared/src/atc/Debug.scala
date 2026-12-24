package atc

import atc.Letters.lowerCase
import atc.ui.Ansi

import java.nio.charset.StandardCharsets
import java.nio.file.{AccessDeniedException, DirectoryNotEmptyException, FileAlreadyExistsException}
import java.nio.file.{FileSystemException, NoSuchFileException, NotDirectoryException}
import scala.util.Using

/** `ATC_DEBUG=1`: stack traces and terminal/stream diagnostics on stderr. */
object Debug:
  private def className(error: Throwable): String =
    val c = error.getClass
    Option(c.getSimpleName).filter(_.nonEmpty).getOrElse(Option(c.getName).getOrElse("Throwable"))

  /** Include nested transport failures without requiring a full stack trace. */
  def describe(error: Throwable): String =
    causes(error).map(c => className(c) + Option(c.getMessage).filter(_.nonEmpty).fold("")(": " + _))
      .mkString("\nCaused by: ")

  /** `error` and its causes, at most eight and each once, so a cyclic chain terminates. */
  def causes(error: Throwable): Iterator[Throwable] =
    Iterator.iterate[Throwable | Null](error)(_.nn.getCause).takeWhile(_ != null).map(_.nn).take(8).distinct

  /** The message of `error`, or its class name when it has none, for one-line reports.
    * A filesystem exception's message is often the path alone, so the failure reason is appended. */
  def message(error: Throwable): String =
    val text = Option(error.getMessage).filter(_.nonEmpty)
    error match
      case file: FileSystemException if Option(file.getReason).forall(_.isEmpty) =>
        val problem = file match
          case _: NoSuchFileException => "no such file or directory"
          case _: FileAlreadyExistsException => "already exists"
          case _: AccessDeniedException => "access denied"
          case _: NotDirectoryException => "not a directory"
          case _: DirectoryNotEmptyException => "directory not empty"
          case other => className(other)
        text.fold(problem)(path => s"$path: $problem")
      case _ => text.getOrElse(className(error))

  private val DisabledValues = Set("", "0", "false", "no", "off")
  val enabled: Boolean =
    Option(System.getenv("ATC_DEBUG")).exists(v => !DisabledValues.contains(v.trim.lowerCase))
  /** The process's own stderr: the REPL redirects `System.err` while it evaluates, and
    * a line logged then from another thread would land in its output. */
  private lazy val stderr =
    java.io.PrintStream(java.io.FileOutputStream(java.io.FileDescriptor.err), true, StandardCharsets.UTF_8)
  private[atc] def writeLine(message: String): Unit = stderr.println(line(message))
  inline def log(inline message: String): Unit = if enabled then writeLine(message)
  def trace(e: Throwable): Unit = if enabled then
    val text = java.io.StringWriter()
    Using.resource(java.io.PrintWriter(text))(e.printStackTrace)
    stderr.print(Ansi.sanitize(text.toString))

  /** A logged line without terminal controls: messages carry provider and exception
    * text, and stderr is usually the terminal. */
  private[atc] def line(message: String): String = "[atc] " + Ansi.sanitize(message)
