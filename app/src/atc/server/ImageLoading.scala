package atc.server

import atc.Debug
import atc.config.ConfigEdits
import atc.llm.{ImageInput, Images}
import atc.perms.{Policy, ScopeId}
import atc.platform.{Clipboard, PlatformPath}
import atc.protocol.ServerEvent

import java.nio.file.Path
import scala.util.control.NonFatal

/** Loads images for a terminal client's prompt from explicit file paths, the clipboard, or
  * dragged/pasted paths in text. Files marked classified by ATC policy are reported back without
  * reading until the user confirms sending them to the main model (or `--approve-all` is set). */
private[server] final class ImageLoading(cwd: Path, policy: Policy, approveAll: Boolean):
  import ImageLoading.{Loaded, Request}

  def load(request: Request): Loaded =
    def files(paths: List[Path]): Loaded = loadAll(paths, request.allowClassified || approveAll)
    def literalPath(raw: String): Path =
      val parsed = PlatformPath.parse(raw)
      if parsed.isAbsolute then parsed else cwd.resolve(parsed).nn
    try
      if request.clipboard then
        Clipboard.readImage() match
          case Left(why) => Loaded(error = Some(why))
          case Right(Clipboard.ClipData.FilePath(path)) => files(List(path))
          case Right(Clipboard.ClipData.Bytes(bytes, label)) => Loaded(images = List(Images.prepare(bytes, label)))
      else
        request.text match
          case Some(text) => Images.parsePastedPaths(text, cwd).fold(Loaded(matched = false))(files)
          case None =>
            val paths =
              if request.literal then request.paths.map(literalPath)
              else request.paths.map(Images.parsePathArg(_, cwd))
            files(paths)
    catch case NonFatal(e) => Loaded(error = Some(Debug.message(e)))

  private def loadAll(paths: List[Path], allowClassified: Boolean): Loaded =
    if paths.size > Images.MaxImagesPerMessage then
      Loaded(error = Some(s"Too many images (${paths.size}, ${Images.MaxImagesPerMessage} max per message)."))
    else
      val files = paths.map: path =>
        val canonical = PlatformPath.canonical(path)
        canonical -> displayPath(canonical)
      val blocked =
        if allowClassified then Nil
        else files.collect { case (path, shown) if policy.effective(ScopeId.Base, path).classified => shown }
      if blocked.nonEmpty then Loaded(classified = blocked)
      else Loaded(images = files.map(Images.fromFile(_, _)))

  private def displayPath(canonical: Path): String =
    val cwdCanonical = PlatformPath.canonical(cwd)
    if PlatformPath.within(canonical, cwdCanonical) && canonical.getNameCount > cwdCanonical.getNameCount then
      ConfigEdits.display(cwdCanonical, canonical)
    else PlatformPath.display(canonical)

private[server] object ImageLoading:
  /** Reads from `clipboard` if true, else pasted paths in `text` if present, else `paths`. */
  final case class Request(
    paths: List[String],
    text: Option[String],
    clipboard: Boolean,
    allowClassified: Boolean,
    literal: Boolean = false,
  )

  final case class Loaded(
    images: List[ImageInput] = Nil,
    error: Option[String] = None,
    classified: List[String] = Nil,
    matched: Boolean = true,
  ):
    def event(requestId: String): ServerEvent =
      ServerEvent.ImagesLoaded(requestId, images.map(ServerProtocol.imageInfo), error, classified, matched)
