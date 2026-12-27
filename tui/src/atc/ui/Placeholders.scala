package atc.ui

import scala.collection.mutable

/** Inline placeholders such as `[Pasted text #1: 120 lines]` representing expanded content
  * during a single prompt read. Placeholders behave as ordinary text in the buffer (movable,
  * killable, and yankable as text), and cease to match if manually edited. */
private[ui] final class Placeholders[A]:
  private val held = mutable.LinkedHashMap[String, A]()

  /** Clear all stored placeholders before a new prompt read. */
  def clear(): Unit = held.clear()
  def size: Int = held.size

  /** Store `value` under the placeholder returned by `name` for its 1-based index (must start with `[`). */
  def add(value: A)(name: Int => String): String =
    val placeholder = name(held.size + 1)
    require(placeholder.startsWith("["), s"placeholder must start with '[': $placeholder")
    held(placeholder) = value
    placeholder

  /** Return the placeholder ending `prefix`, if any (removed as a unit by Backspace). */
  def endingWith(prefix: String): Option[String] = held.keysIterator.find(prefix.endsWith)

  /** Offsets used to highlight intact placeholders in the editor. */
  def spans(line: String): List[(Int, Int)] = in(line).map((from, until, _) => (from, until))

  /** Locate all intact placeholders in `text` from left to right as `(start, end, value)`. */
  def in(text: String): List[(Int, Int, A)] =
    if held.isEmpty then Nil
    else
      val found = List.newBuilder[(Int, Int, A)]
      var i = text.indexOf('[')
      while i >= 0 do
        held.find((name, _) => text.startsWith(name, i)) match
          case Some((name, value)) =>
            found += ((i, i + name.length, value))
            i = text.indexOf('[', i + name.length)
          case None => i = text.indexOf('[', i + 1)
      found.result()
