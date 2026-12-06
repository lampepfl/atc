package atc.sandbox

/** Helpers for inspecting captured REPL output, such as extracting a one-line summary
  * of the first failure diagnostic. */
private[atc] object ReplOutput:
  /** The first line that says why a call failed: its error, else the first line of
    * what the REPL wrote besides the agent's own prints (`r.replText`). A compiler
    * diagnostic's heading (`-- [E007] Type Mismatch Error: ----`) loses its rule, and
    * one without an error code (`-- Error: ----`) gives way to its first message line. */
  def firstProblem(r: ExecutionResult): Option[String] =
    def first(text: String): Option[String] =
      val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList
      lines.headOption.map: line =>
        if !line.startsWith("-- ") then line
        else
          val heading = stripDiagnosticRule(line.stripPrefix("-- "))
          // Source lines (`1 |code`) and carets come before the message, which follows a bare `|`.
          val message = lines.drop(1).filter(_.startsWith("|")).map(_.stripPrefix("|").trim)
            .find(m => m.nonEmpty && !m.forall(c => c == '^' || c == ' '))
          if heading.startsWith("[") then heading else message.getOrElse(heading)
    r.error.flatMap(first).orElse(first(r.replText))
      .map(_.replaceFirst("^java\\.lang\\.(?=\\w+(?:Exception|Error)\\b)", ""))
      .filter(_.nonEmpty)

  private def isRuleChar(c: Char): Boolean = c == '-' || c == ':' || c == ' '

  /** Strip trailing `-`, `:`, and space characters from a compiler diagnostic heading in one scan. */
  private def stripDiagnosticRule(s: String): String =
    var end = s.length
    while end > 0 && isRuleChar(s.charAt(end - 1)) do end -= 1
    if end == s.length then s else s.substring(0, end)
