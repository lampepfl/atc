package atc.ui

import java.util.regex.{Matcher, Pattern}
import scala.collection.mutable

/** The long pastes of one read. A paste of many lines or characters would fill the
  * prompt and scroll the conversation away, so the prompt shows a placeholder for it
  * (`[Pasted text #1: 120 lines]`) and the read returns the text itself in its place.
  * A placeholder is ordinary buffer text: it can be moved, killed and yanked whole, and
  * one that was edited no longer stands for anything and is sent as it reads. */
private[ui] final class PastedText:
  /** Placeholder to pasted text, in the order pasted. */
  private val held = mutable.LinkedHashMap[String, String]()
  private var cachedPattern: Option[Pattern] = None

  /** Forget the pastes: a new read begins. */
  def clear(): Unit =
    held.clear()
    cachedPattern = None

  /** The placeholder to show instead of the pasted `text`, when it is long
    * ([[PastedText.isLong]]); a short paste is shown as it is. */
  def collapse(text: String): Option[String] = Option.when(PastedText.isLong(text)):
    val placeholder = PastedText.placeholder(held.size + 1, text)
    held(placeholder) = text
    cachedPattern = None
    placeholder

  /** `line` with every placeholder replaced by its text. One pass, so pasted text that
    * holds what reads as a placeholder stays as it was pasted. */
  def expand(line: String): String =
    pattern.fold(line)(_.matcher(line).nn.replaceAll(found => Matcher.quoteReplacement(held(found.group().nn))).nn)

  /** The placeholder that ends at `cursor` (UTF-16 offset) in `line`, which Backspace removes whole. */
  def endingAt(line: String, cursor: Int): Option[String] =
    if cursor <= 0 || cursor > line.length then None
    else endingWith(line.substring(0, cursor).nn)

  /** The placeholder that ends `prefix` (code-point safe when callers slice via `Buffer.substring(0, cursor)`). */
  def endingWith(prefix: String): Option[String] =
    held.keysIterator.find(prefix.endsWith)

  /** What matches the placeholders, to expand and to highlight them; `None` without any. */
  def pattern: Option[Pattern] =
    if held.isEmpty then None
    else
      if cachedPattern.isEmpty then
        cachedPattern = Some(Pattern.compile(held.keysIterator.map(Pattern.quote).mkString("|")).nn)
      cachedPattern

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
