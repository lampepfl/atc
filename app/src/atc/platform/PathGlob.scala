package atc.platform

import java.util.regex.{Pattern, PatternSyntaxException}

/** Slash-based path globs shared by configuration rules and host searches: `*`, `?` and the
  * character classes `[…]`/`[!…]` stay within one component, `**` crosses components and `{a,b}`
  * are alternatives. Matching is case-insensitive where file names are (Windows and macOS). */
private[atc] object PathGlob:
  def pattern(glob: String): Pattern =
    pattern(glob, caseSensitive = !Platform.caseInsensitivePaths)

  /** Compile `glob` with explicit case sensitivity (for platform-independent domains such as URLs). */
  def pattern(glob: String, caseSensitive: Boolean): Pattern =
    // A malformed class or brace group surfaces as an error about the glob, not the regex.
    // DOTALL: a path segment may hold a line terminator, which `**` must span like any character.
    val flags =
      if caseSensitive then Pattern.DOTALL
      else Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE | Pattern.DOTALL
    try Pattern.compile(source(glob), flags)
    catch
      case e: PatternSyntaxException =>
        throw IllegalArgumentException(s"bad glob '$glob': ${e.getDescription}")

  /** Matchers covering both `glob` and every path beneath what it matches. */
  def subtreePatterns(glob: String, caseSensitive: Boolean = !Platform.caseInsensitivePaths): List[Pattern] =
    val direct = pattern(glob, caseSensitive)
    if direct.matcher("").matches() then List(pattern("**", caseSensitive))
    else List(direct, pattern(s"$glob/**", caseSensitive))

  private def source(glob: String): String =
    val result = StringBuilder("\\A")
    var index = 0
    var inClass = false
    var braces = 0
    while index < glob.length do
      val char = glob.charAt(index)
      if inClass then
        char match
          case ']' =>
            inClass = false
            result.append(']')
          case '[' | '\\' | '&' =>
            result.append('\\').append(char)
          case _ =>
            result.append(char)
        index += 1
      else if glob.startsWith("**", index) then
        val atSegmentStart = index == 0 || {
          val prev = glob.charAt(index - 1)
          prev == '/' || prev == '{' || prev == ','
        }
        while index < glob.length && glob.charAt(index) == '*' do index += 1
        if atSegmentStart && index < glob.length && glob.charAt(index) == '/' then
          result.append("(?:.*/)?")
          index += 1
        else result.append(".*")
      else
        char match
          case '*' => result.append("[^/]*")
          case '?' => result.append("[^/]")
          case '[' =>
            inClass = true
            result.append("(?!/)[")
            if glob.startsWith("[!", index) then
              result.append('^')
              index += 1
          case '{' =>
            braces += 1
            result.append("(?:")
          case '}' if braces > 0 =>
            braces -= 1
            result.append(')')
          case ',' if braces > 0 => result.append('|')
          case other => appendLiteral(result, other)
        index += 1
    if inClass || braces > 0 then
      throw IllegalArgumentException(s"bad glob '$glob': unclosed ${if inClass then "[" else "{"}")
    result.append("\\z").toString

  private def appendLiteral(sb: StringBuilder, c: Char): Unit =
    if "\\.^$|()[]{}*+?".indexOf(c) >= 0 then sb.append('\\')
    sb.append(c)
