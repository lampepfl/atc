package atc.client

import atc.Letters.lowerCase
import atc.commands.SlashCommand
import atc.concurrent.StateRef
import atc.protocol.{ClientMessage, ImageInfo, ServerEvent}
import atc.ui.{Format, Tui}

/** Manages images staged for the next message (`/image`, `-i`) as well as clipboard pastes
  * (Ctrl-V) and dragged/pasted image paths. Actual file/clipboard reading is delegated to the
  * server (`load`) so classified-file policy checks are enforced consistently. */
private[client] final class StagedImages(
  tui: Tui,
  load: (String => ClientMessage.LoadImages) => Option[ServerEvent],
  confirmClassified: String => Boolean,
):
  import StagedImages.*

  private val waiting = StateRef(Vector.empty[ImageInfo])
  private def max: Int = tui.maxImages

  def staged: List[ImageInfo] = waiting.get.toList
  def count: Int = waiting.get.size
  /** Remaining image slots for the next message, accounting for staged and inline prompt images. */
  def room: Int = (max - count - tui.pastedImageCount).max(0)
  def clear(): Int = waiting.getAndSet(Vector.empty).size
  def keep(images: List[ImageInfo]): Unit =
    if images.nonEmpty then waiting.update(current => (current ++ images).take(max))

  /** Completion targets for `/image`. */
  def complete(words: List[String]): List[String] = words match
    case _ :: Nil => List("paste", "clear", "rm")
    case sub :: _ :: Nil if isRemove(sub) => "all" :: (1 to count).map(_.toString).toList
    case _ => Nil

  /** Handle `/image [path|paste|clear|rm <n>]`. */
  def run(arg: String): Unit =
    SlashCommand.words(arg).map(_.lowerCase) match
      case Nil => list()
      case ("paste" | "clipboard") :: Nil =>
        if count >= max then tui.error(s"At most $max images can be attached to one message.")
        else
          read(ClientMessage.LoadImages(_, clipboard = true), confirm = true) match
            case Left(why) => tui.info(why)
            case Right(images) => stageAll(images)
      case "clear" :: Nil => clearAll()
      case sub :: target :: Nil if isRemove(sub) => remove(target)
      case sub :: _ if isRemove(sub) => tui.println("Usage: /image rm <number|all>")
      case _ => attach(List(arg.trim), literal = false, confirm = true)

  /** Stage CLI `-i` paths on interactive startup (literal paths; prompt only if menus are available). */
  def attachCli(paths: List[String]): Unit =
    attach(paths, literal = true, confirm = tui.menusAvailable)

  /** Stage image files at `paths`. */
  def attach(paths: List[String], literal: Boolean = false, confirm: Boolean = true): Unit =
    if count >= max then tui.error(s"At most $max images can be attached to one message.")
    else
      read(ClientMessage.LoadImages(_, paths = paths, literal = literal), confirm = confirm) match
        case Left(why) => tui.error(why)
        case Right(images) => stageAll(images)

  private def clearAll(): Unit = clear() match
    case 0 => tui.info("No images staged.")
    case n => tui.info(s"Cleared ${Format.plural(n, "staged image")}.")

  private def list(): Unit =
    if count == 0 then
      tui.info("No images staged. Use /image <path>, /image paste, Ctrl-V, or drag-and-drop an image file.")
    else
      tui.println(s"Staged images ($count/$max):")
      staged.zipWithIndex.foreach((image, index) => tui.println(s"  ${index + 1}. ${describe(image)}"))
      tui.info("Send a message to include them, or use /image rm <n> or /image clear.")

  private def remove(target: String): Unit =
    if target == "all" then clearAll()
    else if count == 0 then tui.info("No images staged.")
    else
      target.toIntOption.filter(_ >= 1) match
        case None => tui.error(s"Invalid image number '$target' (use 1..$count or all).")
        case Some(n) =>
          waiting.modify(images => (images.patch(n - 1, Nil, 1), images.lift(n - 1))) match
            case Some(image) => tui.info(s"Removed image #$n: ${image.label}")
            case None => tui.error(s"No staged image #$n (staged: $count).")

  private def stageAll(images: List[ImageInfo]): Unit =
    var overflowed = false
    images.foreach: image =>
      if !stage(image) then overflowed = true
    if overflowed then tui.error(s"At most $max images can be attached to one message.")

  private def stage(image: ImageInfo): Boolean =
    val added = waiting.modify: images =>
      if images.size >= max then (images, None) else (images :+ image, Some(images.size + 1))
    added match
      case None => false
      case Some(number) =>
        tui.success(s"Attached #$number: ${describe(image)}")
        true

  /** Ctrl-V: read an image from the clipboard (cannot open a modal prompt mid-line-edit). */
  def paste(): Either[String, ImageInfo] =
    read(ClientMessage.LoadImages(_, clipboard = true), confirm = false)
      .flatMap(_.headOption.toRight("No image in clipboard."))

  /** Load image files referenced by pasted/dragged `text`, or `None` if `text` is plain text. */
  def pastedPaths(text: String): Option[Either[String, List[ImageInfo]]] =
    if !StagedImages.mayName(text) then None
    else
      load(ClientMessage.LoadImages(_, text = Some(text))) match
        case Some(found: ServerEvent.ImagesLoaded) if found.matched =>
          Some:
            if found.images.size > room then
              val detail =
                if room < max then s"${found.images.size} dropped, $room of $max slots left"
                else s"${found.images.size} dropped, $max max per message"
              Left(s"Too many images ($detail).")
            else outcome(found)
        case _ => None

  private def read(
    request: String => ClientMessage.LoadImages,
    confirm: Boolean,
  ): Either[String, List[ImageInfo]] = load(request) match
    case Some(found: ServerEvent.ImagesLoaded) if found.classified.nonEmpty && confirm =>
      val files = found.classified.map(file => s"'$file'").mkString(", ")
      val question = s"$files ${marked(found.classified)}. Attach to send to the main model anyway?"
      if confirmClassified(question) then read(id => request(id).copy(allowClassified = true), confirm = false)
      else Left(s"Cancelled attaching $files.")
    case Some(found: ServerEvent.ImagesLoaded) => outcome(found)
    case _ => Left("Could not read image(s) from the agent server.")

  private def outcome(found: ServerEvent.ImagesLoaded): Either[String, List[ImageInfo]] =
    if found.classified.nonEmpty then
      val files = found.classified.map(file => s"'$file'").mkString(", ")
      val example = found.classified.head
      Left(s"$files ${marked(found.classified)}; confirm explicitly with /image $example to send to the main model.")
    else found.error.toLeft(found.images)

private[client] object StagedImages:
  private def isRemove(word: String): Boolean = word.equalsIgnoreCase("rm") || word.equalsIgnoreCase("remove")

  private def marked(files: List[String]): String =
    s"${if files.size == 1 then "is" else "are"} marked classified by ATC policy"

  private val Extensions = List(".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".tif", ".tiff")

  /** Quick heuristic for whether pasted text might contain local image paths worth querying the server for. */
  private def mayName(text: String): Boolean =
    val lower = text.lowerCase
    text.length <= 4096 && Extensions.exists(lower.contains)

  /** Format an image's label, media type, dimensions, and byte size. */
  def describe(image: ImageInfo): String =
    val dims = if image.width > 0 && image.height > 0 then s", ${image.width}x${image.height}" else ""
    val size = if image.byteSize > 0 then s", ${bytes(image.byteSize)}" else ""
    s"${image.label} (${image.mediaType}$dims$size)"

  private def bytes(n: Int): String =
    if n < 1024 then s"$n B"
    else if n < 1024 * 1024 then s"${Format.oneDecimal(n / 1024.0)} KB"
    else s"${Format.oneDecimal(n / (1024.0 * 1024.0))} MB"
