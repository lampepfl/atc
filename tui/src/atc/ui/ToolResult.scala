package atc.ui

/** How a tool call ended: `output` is what the REPL wrote besides the prints, which were
  * shown as they came, and `modelOutput` all the output the model reads where that is more. */
final case class ToolResult(
  success: Boolean,
  output: String,
  error: Option[String] = None,
  modelOutput: Option[String] = None,
):
  /** What the agent gets to see. */
  def render: String =
    val parts = Some(modelOutput.getOrElse(output)).filter(_.nonEmpty).toList ++ error.map(e => s"ERROR: $e")
    if parts.nonEmpty then parts.mkString("\n")
    else if success then "(no output)"
    else "(failed, no output)"

  /** The first line that says why a call failed: its error, else the first line of [[output]].
    * A compiler diagnostic's heading (`-- [E007] Type Mismatch Error: ----`) loses its rule,
    * and one without an error code (`-- Error: ----`) gives way to its first message line. */
  def firstProblem: Option[String] =
    def first(text: String): Option[String] =
      val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList
      lines.headOption.map: line =>
        if !line.startsWith("-- ") then line
        else
          val heading = ToolResult.stripRule(line.stripPrefix("-- "))
          // Source lines (`1 |code`) and carets come before the message, which follows a bare `|`.
          val message = lines.drop(1).filter(_.startsWith("|")).map(_.stripPrefix("|").trim)
            .find(m => m.nonEmpty && !m.forall(c => c == '^' || c == ' '))
          if heading.startsWith("[") then heading else message.getOrElse(heading)
    error.flatMap(first).orElse(first(output)).map(ToolResult.shortName).filter(_.nonEmpty)

object ToolResult:
  private def stripRule(heading: String): String =
    heading.reverse.dropWhile(c => c == '-' || c == ':' || c == ' ').reverse

  /** `java.lang.` dropped from the name of an exception or error at the start of `problem`. */
  private def shortName(problem: String): String =
    val rest = problem.stripPrefix("java.lang.")
    val name = rest.takeWhile(c => Character.isLetterOrDigit(c) || c == '_')
    if name.endsWith("Exception") || name.endsWith("Error") then rest else problem
