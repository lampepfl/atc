package atc.ui

import scala.collection.mutable

/** Texts such as `[Pasted text #1: 120 lines]` that stand for something else in the prompt's
  * buffer for one read. A placeholder is ordinary text there: it can be moved, killed and
  * yanked whole, and one that was edited no longer stands for anything. */
private[ui] final class Placeholders[A]:
  private val held = mutable.LinkedHashMap[String, A]()

  /** Forget them: a new read begins. */
  def clear(): Unit = held.clear()
  def size: Int = held.size

  /** Hold `value` under the text `name` gives its number. */
  def add(value: A)(name: Int => String): String =
    val placeholder = name(held.size + 1)
    held(placeholder) = value
    placeholder

  /** The placeholder that ends `prefix`, which Backspace removes whole. */
  def endingWith(prefix: String): Option[String] = held.keysIterator.find(prefix.endsWith)

  /** Where the placeholders are in `text`, from left to right: start, end and what they stand for. */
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
