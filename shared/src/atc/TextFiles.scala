package atc

import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.{CharacterCodingException, CodingErrorAction}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.regex.Pattern

/** Small, platform-independent text conventions. Line splitting accepts LF, CRLF,
  * and bare CR; rewriting uses the first ending found so mixed files have a stable
  * convention. Character cuts keep surrogate pairs whole. Public because the REPL
  * rendering in `dotty.tools.repl` uses it. */
object TextFiles:
  val DefaultLineEnding = "\n"
  private val Lf = "\n"
  private val Cr = "\r"
  private val CrLf = "\r\n"
  private val WhitespaceRun = Pattern.compile("\\s+")

  /** The first `n` characters of `text`, one fewer where the cut would split a surrogate pair:
    * a lone surrogate kept in history can make a provider reject every later request. */
  def takeChars(text: String, n: Int): String =
    if n > 0 && n < text.length && Character.isHighSurrogate(text.charAt(n - 1)) then text.take(n - 1)
    else text.take(n)

  /** The last `n` characters of `text`, likewise without half a surrogate pair. */
  def takeRightChars(text: String, n: Int): String =
    val tail = text.takeRight(n)
    if tail.length < text.length && tail.nonEmpty && Character.isLowSurrogate(tail.charAt(0)) then tail.drop(1)
    else tail

  /** Normalize CRLF and bare CR line endings to LF. */
  def normalizeLf(text: String): String =
    if text.indexOf('\r') < 0 then text
    else text.replace("\r\n", "\n").replace('\r', '\n')

  /** Truncate `text` to at most `maxChars` characters, appending `…` when shortened
    * without splitting a surrogate pair. */
  def truncateEllipsis(text: String, maxChars: Int): String =
    if maxChars <= 0 then ""
    else if text.length <= maxChars then text
    else if maxChars == 1 then "…"
    else takeChars(text, maxChars - 1).stripTrailing + "…"

  /** Collapse runs of whitespace to a single ASCII space and trim outer whitespace. */
  def collapseWhitespace(text: String): String =
    WhitespaceRun.matcher(text).replaceAll(" ").nn.trim

  /** Trim `text` and strip one matching outer pair of quotes from `quotes`. */
  def unquote(text: String, quotes: String = "\"'"): String =
    val s = text.trim
    if s.length >= 2 && s.charAt(0) == s.charAt(s.length - 1) && quotes.indexOf(s.charAt(0)) >= 0 then
      s.substring(1, s.length - 1)
    else s

  /** Reject JSON nested deeper than `maxDepth` before recursive AST parsing or formatting
    * can overflow the call stack on crafted inputs. */
  def checkJsonDepth(text: String, maxDepth: Int): Unit =
    checkJsonDepth(text, maxDepth, "JSON")

  def checkJsonDepth(text: String, maxDepth: Int, label: String): Unit =
    var depth = 0
    var inString = false
    var escaped = false
    var i = 0
    val n = text.length
    while i < n do
      val c = text.charAt(i)
      if inString then
        if escaped then escaped = false
        else if c == '\\' then escaped = true
        else if c == '"' then inString = false
      else
        c match
          case '"' => inString = true
          case '{' | '[' =>
            depth += 1
            if depth > maxDepth then
              throw IllegalArgumentException(s"$label is too deeply nested (exceeds maximum depth of $maxDepth)")
          case '}' | ']' => if depth > 0 then depth -= 1
          case _ => ()
      i += 1

  /** Number of characters occupied by a leading Unicode byte-order mark. */
  def bomLength(text: String): Int =
    if text.nonEmpty && text.charAt(0) == '\uFEFF' then 1 else 0

  /** Drop one leading Unicode byte-order mark, leaving embedded marks alone. */
  def stripBom(text: String): String = text.substring(bomLength(text))

  /** `text` as UTF-8. A lone surrogate throws `MalformedInputException`, as in `Files.writeString`,
    * where `getBytes` would write `?` in its place. */
  def strictUtf8(text: String): Array[Byte] =
    val encoder = UTF_8.newEncoder().nn
      .onMalformedInput(CodingErrorAction.REPORT).nn
      .onUnmappableCharacter(CodingErrorAction.REPORT).nn
    val encoded = encoder.encode(CharBuffer.wrap(text)).nn
    val bytes = new Array[Byte](encoded.remaining)
    encoded.get(bytes)
    bytes

  /** Decode `bytes` as strict UTF-8, returning `None` on malformed or unmappable byte sequences. */
  def decodeStrictUtf8(bytes: Array[Byte]): Option[String] =
    val decoder = UTF_8.newDecoder().nn
      .onMalformedInput(CodingErrorAction.REPORT).nn
      .onUnmappableCharacter(CodingErrorAction.REPORT).nn
    try Some(decoder.decode(ByteBuffer.wrap(bytes)).toString)
    catch case _: CharacterCodingException => None

  /** One line ending and its position in the containing string. */
  final case class LineEnding(index: Int, text: String)

  def firstLineEnding(text: String): Option[LineEnding] =
    var i = 0
    val n = text.length
    while i < n do
      val c = text.charAt(i)
      if c == '\n' then return Some(LineEnding(i, Lf))
      else if c == '\r' then
        val ending = if i + 1 < n && text.charAt(i + 1) == '\n' then CrLf else Cr
        return Some(LineEnding(i, ending))
      i += 1
    None

  /** The text of the first line ending, or [[DefaultLineEnding]] when there is none. */
  def lineEnding(text: String): String = firstLineEnding(text).fold(DefaultLineEnding)(_.text)

  def lastLineEnding(text: String): Option[LineEnding] =
    var i = text.length - 1
    while i >= 0 do
      val c = text.charAt(i)
      if c == '\n' then
        if i > 0 && text.charAt(i - 1) == '\r' then return Some(LineEnding(i - 1, CrLf))
        else return Some(LineEnding(i, Lf))
      else if c == '\r' then return Some(LineEnding(i, Cr))
      i -= 1
    None

  /** Lines plus enough source formatting to join them again. A mixed-ending
    * input is normalized to its first ending when joined. */
  final case class LineSplit(lines: List[String], lineEnding: String, trailingLineEnding: Boolean):
    def join: String =
      if lines.isEmpty then "" else lines.mkString(lineEnding) + (if trailingLineEnding then lineEnding else "")

  def splitLines(text: String): LineSplit =
    val n = text.length
    if n == 0 then LineSplit(Nil, DefaultLineEnding, trailingLineEnding = true)
    else
      val lines = List.newBuilder[String]
      var firstEnding: String | Null = null
      var start = 0
      var i = 0
      while i < n do
        val c = text.charAt(i)
        if c == '\n' then
          if firstEnding == null then firstEnding = Lf
          lines += text.substring(start, i)
          i += 1
          start = i
        else if c == '\r' then
          val step = if i + 1 < n && text.charAt(i + 1) == '\n' then 2 else 1
          if firstEnding == null then firstEnding = if step == 2 then CrLf else Cr
          lines += text.substring(start, i)
          i += step
          start = i
        else i += 1
      val trailing = start == n
      if !trailing then lines += text.substring(start)
      LineSplit(lines.result(), if firstEnding != null then firstEnding else DefaultLineEnding, trailing)

  /** Append one logical line, preserving the existing text and its first line
    * ending. A missing final ending is supplied; an existing one is replaced
    * only when a mixed-ending file ends differently from its first ending. */
  def appendLine(text: String, line: String): String =
    val ending = lineEnding(text)
    val prefix =
      if text.isEmpty then ""
      else
        lastLineEnding(text).filter(e => e.index + e.text.length == text.length) match
          case Some(last) => text.substring(0, last.index) + ending
          case None => text + ending
    prefix + line + ending
