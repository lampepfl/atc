package atc.ui

import atc.llm.ImageInput

import java.util.regex.Pattern
import scala.collection.mutable

/** Tracks inline image placeholders inserted into the active prompt read via clipboard paste
  * (`Ctrl-V`) or dragged/pasted image file paths. Behaves like [[PastedText]]: each image is
  * shown as a styled chip (e.g. `[Image #1: shot.png 1280x720]`), Backspace removes it as a
  * unit, and deleting a placeholder before pressing Enter drops that attachment from the turn. */
private[ui] final class PastedImages:
  /** Placeholder text -> prepared image, in insertion order. */
  private val held = mutable.LinkedHashMap[String, ImageInput]()
  private var nextNumber = 0
  private var cachedPattern: Option[Pattern] = None

  /** Forget all inline image placeholders for a fresh read. */
  def clear(): Unit =
    held.clear()
    nextNumber = 0
    cachedPattern = None

  /** Number of placeholders currently tracked in this read. */
  def size: Int = held.size

  /** Record `image` and return its unique numbered placeholder chip for the buffer. */
  def add(image: ImageInput): String =
    nextNumber += 1
    val placeholder = PastedImages.placeholder(nextNumber, image)
    held(placeholder) = image
    cachedPattern = None
    placeholder

  /** The placeholder that ends `prefix`, which Backspace removes whole. */
  def endingWith(prefix: String): Option[String] =
    held.keysIterator.find(prefix.endsWith)

  /** Regex matching all tracked image placeholders for Cyan highlighting; `None` when empty. */
  def pattern: Option[Pattern] =
    if held.isEmpty then None
    else
      if cachedPattern.isEmpty then
        cachedPattern = Some(Pattern.compile(held.keysIterator.map(Pattern.quote).mkString("|")).nn)
      cachedPattern

  /** Extract surviving images in order of appearance in `line` and return `(cleanedText, images)`.
    * If the line consists solely of image placeholders and whitespace, `cleanedText` is empty;
    * otherwise surrounding user text is preserved with placeholders kept as concise references. */
  def extract(line: String): (String, List[ImageInput]) =
    pattern match
      case None => (line, Nil)
      case Some(pat) =>
        val matcher = pat.matcher(line).nn
        val images = List.newBuilder[ImageInput]
        val remaining = StringBuilder()
        var lastEnd = 0
        while matcher.find() do
          remaining.append(line.substring(lastEnd, matcher.start()))
          held.get(matcher.group().nn).foreach(images += _)
          lastEnd = matcher.end()
        remaining.append(line.substring(lastEnd))
        val attached = images.result()
        if attached.isEmpty then (line, Nil)
        else if remaining.toString.trim.isEmpty then ("", attached)
        else (line, attached)

private[ui] object PastedImages:
  /** Build a concise chip such as `[Image #1: shot.png 1280x720]` or `[Image #2: clipboard]`. */
  def placeholder(number: Int, image: ImageInput): String =
    val name =
      val clean = Ansi.sanitize(image.label).trim
      val short = if clean.length <= 32 then clean else clean.take(31) + "…"
      if short.isEmpty then image.mediaType.stripPrefix("image/") else short
    val dims = Option.when(image.width > 0 && image.height > 0)(s"${image.width}x${image.height}")
    val detail = (name :: dims.toList).mkString(" ")
    s"[Image #$number: $detail]"
