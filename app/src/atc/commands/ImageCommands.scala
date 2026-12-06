package atc.commands

import atc.{App, Debug}
import atc.config.ConfigEdits
import atc.llm.{ImageInput, Images}
import atc.perms.ScopeId
import atc.platform.{Clipboard, PlatformPath}
import atc.ui.Format

import java.nio.file.Path
import java.util.Locale
import scala.collection.mutable.ListBuffer
import scala.util.control.NonFatal

/** Manages staged images for the next interactive turn (`/image`, `/attach`), OS clipboard paste
  * (`Ctrl-V`), dragged/pasted image paths, and CLI `-i` / `--image` attachments, enforcing
  * ATC's classified-file guard before any local image file is read for the main model. */
final class ImageCommands(app: App):
  import app.{cwd, policy, tui}

  private val stagedImages = ListBuffer[ImageInput]()

  /** Remaining image slots for the next message, counting both staged and inline prompt images. */
  def remainingImageSlots(): Int = (Images.MaxImagesPerMessage - stagedCount - tui.pastedImageCount).max(0)

  /** Currently staged images waiting for the next prompt. */
  def staged: List[ImageInput] = stagedImages.synchronized(stagedImages.toList)

  def stagedCount: Int = stagedImages.synchronized(stagedImages.size)

  /** Consume and return all staged images (called when a turn begins). */
  def takeStaged(): List[ImageInput] = stagedImages.synchronized:
    val out = stagedImages.toList
    stagedImages.clear()
    out

  /** Clear all staged images atomically and return the number removed. */
  def clearStaged(): Int = stagedImages.synchronized:
    val count = stagedImages.size
    stagedImages.clear()
    count

  /** Completion targets for `/image ...`. */
  def targetsFor(sub: String): List[String] =
    if sub.equalsIgnoreCase("rm") || sub.equalsIgnoreCase("remove") then
      "all" :: (1 to stagedCount).map(_.toString).toList
    else Nil

  /** Handle `/image [path|paste|clear|rm <n>]`. */
  def run(arg: String): Unit =
    val trimmed = arg.trim
    if trimmed.isEmpty then list()
    else
      val parts = SlashCommand.words(trimmed)
      val head = parts.headOption.map(_.toLowerCase(Locale.ROOT)).getOrElse("")
      head match
        case "paste" | "clipboard" if parts.size == 1 => pasteCommand()
        case "clear" if parts.size == 1 => clearAll()
        case ("rm" | "remove") if parts.size == 2 => remove(parts(1))
        case "rm" | "remove" => tui.println("Usage: /image rm <number|all>")
        case _ => attachPath(trimmed)

  private def clearAll(): Unit =
    val count = clearStaged()
    if count == 0 then tui.info("No images staged.")
    else tui.info(s"Cleared ${Format.plural(count, "staged image")}.")

  private def list(): Unit =
    val current = staged
    if current.isEmpty then
      tui.info("No images staged. Use /image <path>, /image paste, Ctrl-V, or drag-and-drop an image file.")
    else
      tui.println(s"Staged images (${current.size}/${Images.MaxImagesPerMessage}):")
      current.zipWithIndex.foreach: (img, idx) =>
        tui.println(s"  ${idx + 1}. ${ImageCommands.describe(img)}")
      tui.info("Send a message to include them, or use /image rm <n> or /image clear.")

  private def remove(target: String): Unit =
    if target.equalsIgnoreCase("all") then clearAll()
    else
      target.toIntOption match
        case Some(n) if n >= 1 =>
          val (removed, remaining) = stagedImages.synchronized:
            if n <= stagedImages.size then (Some(stagedImages.remove(n - 1)), stagedImages.size)
            else (None, stagedImages.size)
          removed match
            case Some(img) => tui.info(s"Removed image #$n: ${img.label}")
            case None => tui.error(s"No staged image #$n (staged: $remaining).")
        case _ => tui.error(s"Invalid image number '$target' (use 1..$stagedCount or all).")

  private def attachPath(raw: String): Unit =
    val path = Images.parsePathArg(raw, cwd)
    loadFile(path, interactiveConfirm = true, approveAll = app.approveAll) match
      case Left(err) => tui.error(err)
      case Right(img) => stage(img)

  private def pasteCommand(): Unit =
    readClipboard(interactiveConfirm = true) match
      case Left(err) => tui.info(err)
      case Right(img) => stage(img)

  private def stage(img: ImageInput): Unit =
    val added = stagedImages.synchronized:
      if stagedImages.size >= Images.MaxImagesPerMessage then
        Left(s"At most ${Images.MaxImagesPerMessage} images can be attached to one message.")
      else
        stagedImages += img
        Right(stagedImages.size)
    added match
      case Left(err) => tui.error(err)
      case Right(index) =>
        tui.success(s"Attached #$index: ${ImageCommands.describe(img)}")

  /** Stage CLI `-i` / `--image` files at startup (refuses classified paths unless `--approve-all`
    * or interactive confirmation succeeds). */
  def loadCliImages(paths: List[Path], nonInteractive: Boolean): List[ImageInput] =
    paths.map: path =>
      loadFile(path, interactiveConfirm = !nonInteractive && tui.menusAvailable, approveAll = app.approveAll) match
        case Right(img) => img
        case Left(err) => throw IllegalArgumentException(err)

  /** Stage CLI images for interactive start so the first prompt shows them ready. */
  def stageCliImages(paths: List[Path]): Unit =
    loadCliImages(paths, nonInteractive = false).foreach(stage)

  /** Callback for `Ctrl-V` inside `PromptReader`: reads an image from the OS clipboard without
    * opening a nested interactive confirmation menu while JLine owns the terminal. */
  def pasteForPrompt(): Either[String, ImageInput] =
    readClipboard(interactiveConfirm = false)

  /** Callback for bracketed paste inside `PromptReader`: auto-detects dragged/pasted local image
    * file paths. Returns `None` when the text is ordinary text, `Some(Right(imgs))` when loaded,
    * or `Some(Left(warning))` when an image path was blocked (e.g. classified) or invalid. */
  def handlePastedPaths(text: String): Option[Either[String, List[ImageInput]]] =
    Images.parsePastedPaths(text, cwd).map: paths =>
      val remainingRoom = remainingImageSlots()
      if paths.size > remainingRoom then
        Left(s"Too many images (${paths.size} dropped, ${Images.MaxImagesPerMessage} max per message).")
      else
        val loaded = List.newBuilder[ImageInput]
        var failure: Option[String] = None
        val iter = paths.iterator
        while iter.hasNext && failure.isEmpty do
          loadFile(iter.next(), interactiveConfirm = false, approveAll = app.approveAll) match
            case Right(img) => loaded += img
            case Left(err) => failure = Some(err)
        failure.toLeft(loaded.result())

  private def readClipboard(interactiveConfirm: Boolean): Either[String, ImageInput] =
    Clipboard.readImage().flatMap:
      case Clipboard.ClipData.Bytes(bytes, label) =>
        try Right(Images.prepare(bytes, label))
        catch case NonFatal(e) => Left(Debug.message(e))
      case Clipboard.ClipData.FilePath(path) =>
        loadFile(path, interactiveConfirm = interactiveConfirm, approveAll = app.approveAll)

  /** Load a local image file while guarding paths marked `classified` by ATC policy. */
  private[atc] def loadFile(
    path: Path,
    interactiveConfirm: Boolean,
    approveAll: Boolean,
  ): Either[String, ImageInput] =
    try
      val canonical = PlatformPath.canonical(path)
      val display = displayPath(canonical)
      val perm = policy.effective(ScopeId.Base, canonical)
      if !perm.classified || approveAll then Right(Images.fromFile(canonical, display))
      else if !interactiveConfirm then
        Left(
          s"'$display' is marked classified by ATC policy; confirm explicitly with /image $display to send it to the main model."
        )
      else if tui.confirm(
          s"'$display' is marked classified by ATC policy. Attach it to send to the main model anyway?"
        )
      then Right(Images.fromFile(canonical, display))
      else Left(s"Cancelled attaching classified image '$display'.")
    catch case NonFatal(e) => Left(Debug.message(e))

  private def displayPath(canonical: Path): String =
    val cwdCanonical = PlatformPath.canonical(cwd)
    if PlatformPath.within(canonical, cwdCanonical) && canonical.getNameCount > cwdCanonical.getNameCount then
      ConfigEdits.display(cwdCanonical, canonical)
    else PlatformPath.display(canonical)

object ImageCommands:
  val Subcommands: List[String] = List("paste", "clear", "rm")

  /** Format a staged image's label, dimensions, media type, and byte size for display. */
  private[commands] def describe(img: ImageInput): String =
    val dims = if img.width > 0 && img.height > 0 then s", ${img.width}x${img.height}" else ""
    val size = if img.byteSize > 0 then s", ${Images.formatBytes(img.byteSize.toLong)}" else ""
    s"${img.label} (${img.mediaType}$dims$size)"
