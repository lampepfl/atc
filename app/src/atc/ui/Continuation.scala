package atc.ui

import atc.commands.SlashCommand

import java.util.Locale

/** When Enter continues the input on another line instead of submitting it.
  * Pure, so the rules are testable without a terminal; [[PromptReader]] applies them
  * through a JLine `Parser` (an `EOFError` on accept makes JLine insert a
  * newline and indent it by the open-bracket depth). */
object Continuation:
  /** Lines that start with one of these are Scala code (`/run`, `/scala`). */
  val CodeCommands: Set[String] = (SlashCommand.Run.name :: SlashCommand.Run.aliases.toList).toSet

  /** Whether `buffer` (everything typed so far) should continue on Enter, and
    * the bracket depth to indent the next line by. Enter on an empty line
    * always submits, so nothing can trap the input; otherwise `block` (a code
    * block being typed after a bare `/run`) continues until that empty line,
    * and a code command continues while brackets, strings or comments are
    * open. Shift+Enter and `\`+Enter are keys that [[PromptReader]] handles
    * before the buffer is parsed. */
  def pending(buffer: String, block: Boolean): Option[Int] =
    val lastLine = buffer.substring(buffer.lastIndexOf('\n') + 1)
    if lastLine.trim.isEmpty then None
    else if block then Some(0)
    else if isCode(buffer) then
      val open = unclosed(buffer)
      Option.when(open.nonEmpty)(open.count(c => c == ")" || c == "]" || c == "}"))
    else None

  /** The line is a `/run`-like command followed by code. */
  def isCode(buffer: String): Boolean =
    CodeCommands.contains(buffer.trim.takeWhile(!_.isWhitespace).toLowerCase(Locale.ROOT))

  /** What Scala `code` leaves open, innermost first: the closers `)`, `]`,
    * `}`, `"`, `"""` and the end of a block comment. A lexer that knows
    * brackets, strings (with escapes and triple quotes), char literals, and
    * line and nested block comments, no more: a stray closer is ignored and
    * an unterminated `"` ends at its line (both are errors that waiting for
    * more input cannot fix). */
  def unclosed(code: String): List[String] =
    val n = code.length
    def at(k: Int): Char = if k < n then code.charAt(k) else '\u0000'
    var stack = List.empty[String]
    var i = 0
    while i < n do
      stack.headOption match
        case Some("\"\"\"") =>
          if code.startsWith("\"\"\"", i) then
            // The string ends at the last of a run of quotes: `"""a""""` is `a"`.
            var j = i + 3
            while at(j) == '"' do j += 1
            stack = stack.tail
            i = j
          else i += 1
        case Some("\"") =>
          at(i) match
            case '\\' =>
              // A trailing backslash before a newline cannot escape the line break in a Scala string literal.
              if at(i + 1) == '\n' then stack = stack.tail
              i += 2
            case '"' | '\n' => stack = stack.tail; i += 1
            case _ => i += 1
        case Some("*/") =>
          if code.startsWith("*/", i) then
            stack = stack.tail
            i += 2
          else if code.startsWith("/*", i) then
            stack ::= "*/"
            i += 2
          else i += 1
        case _ =>
          if code.startsWith("//", i) then
            val eol = code.indexOf('\n', i)
            i = if eol < 0 then n else eol
          else if code.startsWith("/*", i) then
            stack ::= "*/"
            i += 2
          else if code.startsWith("\"\"\"", i) then
            stack ::= "\"\"\""
            i += 3
          else
            at(i) match
              case '"' => stack ::= "\""; i += 1
              case '\'' => // a char literal (`'('`, `'\n'`) is skipped whole; a lone quote is left alone
                if at(i + 1) == '\\' && at(i + 3) == '\'' then i += 4
                else if at(i + 2) == '\'' && at(i + 1) != '\\' then i += 3
                else i += 1
              case '(' => stack ::= ")"; i += 1
              case '[' => stack ::= "]"; i += 1
              case '{' => stack ::= "}"; i += 1
              case c @ (')' | ']' | '}') =>
                if stack.headOption.contains(c.toString) then stack = stack.tail
                i += 1
              case _ => i += 1
    stack
