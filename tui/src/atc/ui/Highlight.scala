package atc.ui

/** Scala syntax highlighting: a scan for comments, literals, keywords and capitalised names.
  * Splits output into lines that carry their own SGR style state so a gutter can precede
  * every line without breaking multi-line strings or block comments. */
object Highlight:
  import Ansi.Reset

  /** ANSI-highlighted lines of `code`. */
  def scala(code: String): List[String] = splitCarrying(paintWithState(code)._1)

  /** Highlight the final line of `code` using preceding lines as context, also reporting
    * whether a block comment or triple-quoted string remains unclosed so callers retain
    * context for subsequent lines. */
  def scalaTail(code: String): (String, Boolean) =
    val (ansi, open) = paintWithState(code)
    var active = ""
    var prefix = ""
    var start = 0
    var i = 0
    while i < ansi.length do
      val styleEnd = Screen.sgrEnd(ansi, i)
      if styleEnd > 0 then
        active = Screen.applySgr(active, ansi, i, styleEnd)
        i = styleEnd
      else
        if ansi.charAt(i) == '\n' then
          prefix = active
          start = i + 1
        i += 1
    (prefix + ansi.substring(start) + (if active.nonEmpty then Reset else ""), open)

  private val Keywords = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "derives",
    "do",
    "else",
    "end",
    "enum",
    "export",
    "extends",
    "extension",
    "false",
    "final",
    "finally",
    "for",
    "given",
    "if",
    "implicit",
    "import",
    "infix",
    "inline",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "open",
    "opaque",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "this",
    "throw",
    "trait",
    "transparent",
    "true",
    "try",
    "type",
    "using",
    "val",
    "var",
    "while",
    "with",
    "yield",
  )
  /** Keywords the name they define follows. */
  private val Definitions = Set("val", "var", "def")

  private def paintWithState(code: String): (String, Boolean) =
    val out = java.lang.StringBuilder(code.length * 2)
    val n = code.length
    var unclosedMultiline = false
    def at(k: Int): Char = if k < n then code.charAt(k) else '\u0000'
    def isAsciiDigit(c: Char): Boolean = c >= '0' && c <= '9'
    def isHexDigit(c: Char): Boolean =
      isAsciiDigit(c) || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
    def isPart(c: Char): Boolean = Character.isLetterOrDigit(c) || c == '_' || c == '$'
    def endOfLine(from: Int): Int =
      val end = code.indexOf('\n', from)
      if end < 0 then n else end
    def endOfComment(from: Int): Int =
      var depth = 1
      var k = from + 2
      while k < n && depth > 0 do
        if code.startsWith("*/", k) then { depth -= 1; k += 2 }
        else if code.startsWith("/*", k) then { depth += 1; k += 2 }
        else k += 1
      if depth > 0 then unclosedMultiline = true
      k.min(n)
    def endOfString(from: Int): Int =
      if code.startsWith("\"\"\"", from) then
        val close = code.indexOf("\"\"\"", from + 3)
        if close < 0 then
          unclosedMultiline = true
          n
        else
          var k = close + 3
          while at(k) == '"' do k += 1
          k
      else
        var k = from + 1
        while k < n && at(k) != '"' && at(k) != '\n' do
          k += (if at(k) == '\\' && at(k + 1) != '\n' then 2 else 1)
        (if at(k) == '"' then k + 1 else k).min(n)
    var i = 0
    var defines = false // the last word was one of `Definitions`
    while i < n do
      val c = at(i)
      val (end, style) =
        if code.startsWith("//", i) then (endOfLine(i), Ansi.Dim)
        else if code.startsWith("/*", i) then (endOfComment(i), Ansi.Dim)
        else if c == '"' then (endOfString(i), Ansi.Green)
        else if c == '`' then
          var k = i + 1
          while k < n && at(k) != '`' && at(k) != '\n' do k += 1
          val stop = if at(k) == '`' then k + 1 else k
          val color = if defines then Ansi.Cyan else 0
          defines = false
          (stop, color)
        else if c == '\'' && at(i + 1) == '\\' && at(i + 2) == 'u' &&
          (3 to 6).forall(off => isHexDigit(at(i + off))) && at(i + 7) == '\''
        then (i + 8, Ansi.Red)
        else if c == '\'' && at(i + 1) == '\\' && at(i + 2) != '\n' && at(i + 3) == '\'' then (i + 4, Ansi.Red)
        else if c == '\'' && at(i + 1) != '\\' && at(i + 1) != '\n' && at(i + 1) != '\'' && at(i + 2) == '\'' then
          (i + 3, Ansi.Red)
        else if isAsciiDigit(c) then
          var k = i
          while k < n && (
              isPart(at(k)) ||
                (at(k) == '.' && isAsciiDigit(at(k + 1))) ||
                (k > i && (at(k) == '+' || at(k) == '-') && (at(k - 1) == 'e' || at(k - 1) == 'E') &&
                  isAsciiDigit(at(k + 1)))
            )
          do k += 1
          defines = false
          (k, Ansi.Red)
        else if isPart(c) || (c == '@' && isPart(at(i + 1))) then
          var k = i + 1
          while k < n && isPart(at(k)) do k += 1
          val word = code.substring(i, k)
          val color =
            if Keywords(word) then Ansi.Yellow
            else if defines then Ansi.Cyan
            else if c == '@' || c.isUpper then Ansi.Magenta
            else 0
          defines = Definitions(word)
          (k, color)
        else
          if !c.isWhitespace then defines = false
          (i + 1, 0)
      if style == 0 then out.append(code, i, end)
      else out.append(Ansi.Esc).append('[').append(style).append('m').append(code, i, end).append(Reset)
      i = end
    (out.toString, unclosedMultiline)

  /** Split ANSI text into lines, reopening any active SGR style on each line and
    * resetting it at line end. */
  def splitCarrying(ansi: String): List[String] =
    val lines = Screen.splitLinesCarrying(ansi, closeUnclosed = true)
    if ansi.endsWith("\n") then lines.dropRight(1) else lines // no phantom line for the trailing newline
