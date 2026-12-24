package atc.ui

import atc.TextFiles

import scala.util.matching.Regex

/** The terminal escape sequences the UI writes. The named codes are the SGR parameters the front-end uses, by role. */
object Ansi:
  val Esc = "\u001b"
  /** Rings the bell; also ends an OSC sequence. */
  val Bel = "\u0007"
  val Reset: String = Esc + "[0m"
  /** Back to the start of the current line and clear it. */
  val ClearLine: String = "\r" + Esc + "[2K"
  /** Bracketed paste on and off: the terminal marks a paste with `ESC[200~` and `ESC[201~`. */
  val PasteOn: String = Esc + "[?2004h"
  val PasteOff: String = Esc + "[?2004l"
  /** Focus reports on and off: `ESC[I` when the terminal gets the focus, `ESC[O` when it loses it. */
  val FocusOn: String = Esc + "[?1004h"
  val FocusOff: String = Esc + "[?1004l"
  val HideCursor: String = Esc + "[?25l"
  val ShowCursor: String = Esc + "[?25h"

  val Bold = 1
  val Dim = 2
  val Italic = 3
  val Underline = 4
  val Strike = 9
  val Red = 31
  val Green = 32
  val Yellow = 33 // warnings, permissions, classified
  val Blue = 34 // TODO panel, fenced code in prose
  val Magenta = 35 // tool calls
  val Cyan = 36 // the user, questions, inline code in prose

  /** The SGR sequence selecting `codes`. Fixed-arity overloads avoid varargs boxing on hot paths. */
  def sgr(code: Int): String = s"$Esc[${code}m"
  def sgr(a: Int, b: Int): String = s"$Esc[$a;${b}m"
  def sgr(codes: Int*): String = s"$Esc[${codes.mkString(";")}m"

  /** `s` wrapped in `codes` and a reset; the empty string stays empty. */
  def styled(s: String, code: Int): String = if s.isEmpty then s else sgr(code) + s + Reset
  def styled(s: String, a: Int, b: Int): String = if s.isEmpty then s else sgr(a, b) + s + Reset
  def styled(s: String, codes: Int*): String = if s.isEmpty then s else sgr(codes*) + s + Reset

  /** Matches one SGR sequence. */
  val Sgr: Regex = """\u001b\[[0-9;]*m""".r

  /** Strip terminal control from untrusted text (model prose, program output,
    * file content, paths): C0 controls except `\n` and `\t`, DEL, C1, and the
    * Unicode bidirectional-formatting controls used for visual spoofing. ESC is
    * dropped outright, so an escape sequence straddling two streamed chunks is
    * broken as well. Applied where such text enters the TUI, never to the TUI's
    * own styled output. */
  def sanitize(s: String): String =
    val n = s.length
    var i = 0
    while i < n && !isControl(s.charAt(i)) do i += 1
    if i == n then s
    else
      val sb = java.lang.StringBuilder(n)
      sb.append(s, 0, i)
      i += 1
      while i < n do
        val c = s.charAt(i)
        if !isControl(c) then sb.append(c)
        i += 1
      sb.toString

  /** Strip terminal control characters and flatten newlines and tabs into spaces in a single pass. */
  def sanitizeInline(s: String): String =
    val n = s.length
    var i = 0
    while i < n && { val c = s.charAt(i); !isControl(c) && c != '\n' && c != '\t' } do i += 1
    if i == n then s
    else
      val sb = java.lang.StringBuilder(n)
      sb.append(s, 0, i)
      while i < n do
        val c = s.charAt(i)
        if c == '\n' || c == '\t' then sb.append(' ')
        else if !isControl(c) then sb.append(c)
        i += 1
      sb.toString

  private val HeadlineChars = 200
  private val Spaces = """\s+""".r

  /** `text` as one short line for a title or a notification: single spaces, no control characters. */
  def headline(text: String): String =
    val line = Spaces.replaceAllIn(sanitize(text), " ").trim
    if line.length <= HeadlineChars then line else TextFiles.takeChars(line, HeadlineChars - 1) + "…"

  private inline def isControl(c: Char): Boolean =
    (c < ' ' && c != '\n' && c != '\t') ||
      c == '\u007f' ||
      (c >= '\u0080' && c <= '\u009f') ||
      c == '\u061c' || c == '\u200e' || c == '\u200f' ||
      (c >= '\u202a' && c <= '\u202e') ||
      (c >= '\u2066' && c <= '\u2069')
