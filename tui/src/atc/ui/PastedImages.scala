package atc.ui

import atc.TextFiles
import atc.protocol.ImageInfo

/** The images inserted into the prompt being read, from the clipboard (Ctrl-V) or by dragging
  * or pasting image files. Each shows as a chip (`[Image #1: shot.png 1280x720]`), and
  * deleting the chip before pressing Enter drops the image from the message. */
private[ui] final class PastedImages:
  private val held = Placeholders[ImageInfo]()

  /** Forget the images: a new read begins. */
  def clear(): Unit = held.clear()
  def size: Int = held.size

  /** Record `image` and return its chip for the buffer. */
  def add(image: ImageInfo): String = held.add(image)(PastedImages.placeholder(_, image))

  def endingWith(prefix: String): Option[String] = held.endingWith(prefix)

  /** Where chips are in `line`, to highlight them. */
  def spans(line: String): List[(Int, Int)] = held.in(line).map((from, until, _) => (from, until))

  /** The images whose chips are left in `line`, in order, and the text to send with them.
    * When `keepChips` is true (normal submission), chips stay in `line` as references unless
    * `line` holds only chips; when false (interrupted/woken draft), chips are stripped so
    * carried-over text does not retain dead literal placeholders. */
  def extract(line: String, keepChips: Boolean = true): (String, List[ImageInfo]) =
    val found = held.in(line)
    if found.isEmpty then (line, Nil)
    else
      val rest = found.foldRight(line):
        case ((from, until, _), text) =>
          val dropFrom =
            if !keepChips && from > 0 && text.charAt(from - 1) == ' ' && until < text.length &&
              text.charAt(until) == ' '
            then from - 1
            else from
          text.patch(dropFrom, "", until - dropFrom)
      val text =
        if rest.trim.isEmpty then ""
        else if keepChips then line
        else rest.trim
      (text, found.map(_._3))

private[ui] object PastedImages:
  /** Build a concise chip such as `[Image #1: shot.png 1280x720]` or `[Image #2: clipboard]`. */
  def placeholder(number: Int, image: ImageInfo): String =
    val name =
      val clean = Ansi.sanitizeInline(image.label).trim
      val short = if clean.length <= 32 then clean else TextFiles.takeChars(clean, 31) + "…"
      if short.isEmpty then image.mediaType.stripPrefix("image/") else short
    val dims = Option.when(image.width > 0 && image.height > 0)(s"${image.width}x${image.height}")
    s"[Image #$number: ${(name :: dims.toList).mkString(" ")}]"
