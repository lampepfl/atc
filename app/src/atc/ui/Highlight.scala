package atc.ui

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.printing.SyntaxHighlighting

import scala.util.control.NonFatal

/** Scala syntax highlighting backed by the Scala 3 compiler's scanner-based
  * highlighter (already on the classpath for the REPL). Splits output into lines
  * that carry their own SGR style state so a gutter can precede every line without
  * breaking multi-line strings or block comments. */
object Highlight:
  import Ansi.{Esc, Reset}

  private lazy val ctx: Context =
    val base = new ContextBase
    base.initialCtx.fresh.setSetting(base.initialCtx.settings.color, "always")

  /** ANSI-highlighted lines of `code`, falling back to plain lines if highlighting fails. */
  def scala(code: String): List[String] = splitCarrying(paint(code))

  /** Highlight the final line of `code` using preceding lines as context, also reporting
    * whether a block comment or triple-quoted string remains unclosed so callers retain
    * context for subsequent lines. Uses [[Continuation.unclosed]] rather than inspecting
    * ANSI escapes because the compiler resets color after the final highlighted token. */
  def scalaTail(code: String): (String, Boolean) =
    val open = Continuation.unclosed(code).headOption.exists(c => c == "*/" || c == "\"\"\"")
    val ansi = paint(code)
    var active = ""
    var prefix = ""
    var start = 0
    var i = 0
    while i < ansi.length do
      val styleEnd = Screen.sgrEnd(ansi, i)
      if styleEnd > 0 then
        active = Screen.nextSgr(ansi, i, styleEnd)
        i = styleEnd
      else
        if ansi.charAt(i) == '\n' then
          prefix = active
          start = i + 1
        i += 1
    (prefix + ansi.substring(start) + (if active.nonEmpty then Reset else ""), open)

  private def paint(code: String): String =
    val ansi =
      try synchronized(SyntaxHighlighting.highlight(code)(using ctx))
      catch
        case NonFatal(_) => code
        // The highlighter parses the code, and its parser recurses with the nesting: code
        // nested thousands deep, which the model may write, is shown plain.
        case _: StackOverflowError => code
    // The compiler paints comments blue, which is unreadable on dark backgrounds: dim them instead.
    ansi.replace(Esc + "[34m", Esc + "[2m")

  /** Split ANSI text into lines, reopening any active SGR style on each line and
    * resetting it at line end. */
  def splitCarrying(ansi: String): List[String] =
    var active = ""
    val lines = ansi.split("\n", -1).toList.map: line =>
      val prefix = active
      var i = 0
      while i < line.length do
        val styleEnd = Screen.sgrEnd(line, i)
        if styleEnd > 0 then
          active = Screen.nextSgr(line, i, styleEnd)
          i = styleEnd
        else i += 1
      val suffix = if active.nonEmpty then Reset else ""
      prefix + line + suffix
    if ansi.endsWith("\n") then lines.dropRight(1) else lines // no phantom line for the trailing newline
