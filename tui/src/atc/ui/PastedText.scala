package atc.ui

/** The long pastes of one read. A paste of many lines or characters would fill the
  * prompt and scroll the conversation away, so the prompt shows a placeholder for it
  * (`[Pasted text #1: 120 lines]`) and the read returns the text itself in its place. */
private[ui] final class PastedText:
  private val held = Placeholders[String]()

  /** Forget the pastes: a new read begins. */
  def clear(): Unit = held.clear()

  /** The placeholder to show instead of the pasted `text`, when it is long
    * ([[PastedText.isLong]]); a short paste is shown as it is. */
  def collapse(text: String): Option[String] =
    Option.when(PastedText.isLong(text))(held.add(text)(PastedText.placeholder(_, text)))

  /** `line` with every placeholder replaced by its text. One pass, so pasted text that
    * holds what reads as a placeholder stays as it was pasted. */
  def expand(line: String): String =
    val out = StringBuilder()
    var end = 0
    held.in(line).foreach: (from, until, text) =>
      out.append(line.substring(end, from)).append(text)
      end = until
    out.append(line.substring(end)).toString

  def endingWith(prefix: String): Option[String] = held.endingWith(prefix)

  /** Where placeholders are in `line`, to highlight them. */
  def spans(line: String): List[(Int, Int)] = held.in(line).map((from, until, _) => (from, until))

private[ui] object PastedText:
  /** A paste with more characters or more lines than these gets a placeholder. */
  val MaxChars = 800
  val MaxLines = 3

  private def lines(text: String): Int = text.linesIterator.size

  def isLong(text: String): Boolean = text.length > MaxChars || lines(text) > MaxLines

  /** The placeholder of the `number`th paste of a read: its lines, or its characters when it is one line. */
  def placeholder(number: Int, text: String): String =
    val lineCount = lines(text)
    val size =
      if lineCount > 1 then Format.plural(lineCount, "line")
      else Format.plural(text.codePointCount(0, text.length), "char")
    s"[Pasted text #$number: $size]"
