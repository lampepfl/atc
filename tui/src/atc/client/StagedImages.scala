package atc.client

import atc.Letters.lowerCase
import atc.commands.SlashCommand
import atc.concurrent.StateRef
import atc.protocol.{ClientMessage, ImageInfo, ServerEvent}
import atc.ui.{Format, Tui}

/** Images waiting for the next message (`/image`, `-i`), and the ones pasted (Ctrl-V) or
  * dragged into the prompt. The server reads them (`load`), since it knows which files are
  * classified; those need the user's confirmation. */
private[client] final class StagedImages(tui: Tui, load: (String => ClientMessage.LoadImages) => Option[ServerEvent]):
  import StagedImages.*

  private val waiting = StateRef(Vector.empty[ImageInfo])
  private def max: Int = tui.maxImages

  def staged: List[ImageInfo] = waiting.get.toList
  def count: Int = waiting.get.size
  /** How many more images the next message can take, with those in the prompt. */
  def room: Int = (max - count - tui.pastedImageCount).max(0)
  def clear(): Int = waiting.getAndSet(Vector.empty).size
  def keep(images: List[ImageInfo]): Unit = waiting.update(_ ++ images)

  /** Completion targets for `/image`. */
  def complete(words: List[String]): List[String] = words match
    case _ :: Nil => List("paste", "clear", "rm")
    case sub :: _ :: Nil if isRemove(sub) => "all" :: (1 to count).map(_.toString).toList
    case _ => Nil

  /** `/image [path|paste|clear|rm <n>]`. */
  def run(arg: String): Unit =
    SlashCommand.words(arg).map(_.lowerCase) match
      case Nil => list()
      case ("paste" | "clipboard") :: Nil =>
        read(ClientMessage.LoadImages(_, clipboard = true), confirm = true) match
          case Left(why) => tui.info(why)
          case Right(images) => images.foreach(stage)
      case "clear" :: Nil => clearAll()
      case sub :: target :: Nil if isRemove(sub) => remove(target)
      case sub :: _ if isRemove(sub) => tui.println("Usage: /image rm <number|all>")
      case _ => attach(List(arg.trim))

  /** Stage the image files at `paths`. */
  def attach(paths: List[String]): Unit =
    read(ClientMessage.LoadImages(_, paths = paths), confirm = true) match
      case Left(why) => tui.error(why)
      case Right(images) => images.foreach(stage)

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
    else
      target.toIntOption.filter(_ >= 1) match
        case None => tui.error(s"Invalid image number '$target' (use 1..$count or all).")
        case Some(n) =>
          waiting.modify(images => (images.patch(n - 1, Nil, 1), images.lift(n - 1))) match
            case Some(image) => tui.info(s"Removed image #$n: ${image.label}")
            case None => tui.error(s"No staged image #$n (staged: $count).")

  private def stage(image: ImageInfo): Unit =
    val added = waiting.modify: images =>
      if images.size >= max then (images, None) else (images :+ image, Some(images.size + 1))
    added match
      case None => tui.error(s"At most $max images can be attached to one message.")
      case Some(number) => tui.success(s"Attached #$number: ${describe(image)}")

  /** Ctrl-V: the image in the clipboard. No question can be asked while the prompt reads. */
  def paste(): Either[String, ImageInfo] =
    read(ClientMessage.LoadImages(_, clipboard = true), confirm = false)
      .flatMap(_.headOption.toRight("No image in clipboard."))

  /** The images a text pasted or dragged into the prompt names; `None` when it is just text. */
  def pastedPaths(text: String): Option[Either[String, List[ImageInfo]]] =
    if !StagedImages.mayName(text) then None
    else
      load(ClientMessage.LoadImages(_, text = Some(text))) match
        case Some(found: ServerEvent.ImagesLoaded) if found.matched =>
          Some(
            if found.images.size > room then
              Left(s"Too many images (${found.images.size} dropped, $max max per message).")
            else outcome(found)
          )
        case _ => None

  private def read(
    request: String => ClientMessage.LoadImages,
    confirm: Boolean,
  ): Either[String, List[ImageInfo]] = load(request) match
    case Some(found: ServerEvent.ImagesLoaded) if found.classified.nonEmpty && confirm =>
      val files = found.classified.map(file => s"'$file'").mkString(", ")
      val question = s"$files ${marked(found.classified)}. Attach to send to the main model anyway?"
      if tui.confirm(question) then read(id => request(id).copy(allowClassified = true), confirm = false)
      else Left(s"Cancelled attaching $files.")
    case Some(found: ServerEvent.ImagesLoaded) => outcome(found)
    case _ => Left("The images could not be read.")

  private def outcome(found: ServerEvent.ImagesLoaded): Either[String, List[ImageInfo]] =
    if found.classified.nonEmpty then
      val file = found.classified.head
      Left(
        s"'$file' ${marked(List(file))}; confirm explicitly with /image $file to send it to the main model."
      )
    else found.error.toLeft(found.images)

private[client] object StagedImages:
  private def isRemove(word: String): Boolean = word.equalsIgnoreCase("rm") || word.equalsIgnoreCase("remove")

  private def marked(files: List[String]): String =
    s"${if files.size == 1 then "is" else "are"} marked classified by ATC policy"

  private val Extensions = List(".png", ".jpg", ".jpeg", ".gif", ".webp")
  /** Whether `text` could be a list of image files, which is worth asking the server about. */
  private def mayName(text: String): Boolean =
    val lower = text.lowerCase
    text.length <= 16_384 && Extensions.exists(lower.contains)

  /** An image's label, media type, dimensions and size. */
  def describe(image: ImageInfo): String =
    val dims = if image.width > 0 && image.height > 0 then s", ${image.width}x${image.height}" else ""
    val size = if image.byteSize > 0 then s", ${bytes(image.byteSize)}" else ""
    s"${image.label} (${image.mediaType}$dims$size)"

  private def bytes(n: Int): String =
    if n < 1024 then s"$n B"
    else if n < 1024 * 1024 then s"${Format.oneDecimal(n / 1024.0)} KB"
    else s"${Format.oneDecimal(n / (1024.0 * 1024.0))} MB"
