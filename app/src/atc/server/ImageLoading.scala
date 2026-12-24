package atc.server

import atc.Debug
import atc.config.ConfigEdits
import atc.llm.{ImageInput, Images}
import atc.perms.{Policy, ScopeId}
import atc.platform.{Clipboard, PlatformPath}
import atc.protocol.ServerEvent

import java.nio.file.Path
import scala.util.control.NonFatal

/** Reads images for a terminal client's prompt: files it names, the clipboard, or the files a
  * pasted text names. A file ATC's policy marks classified is only read once the user confirmed
  * sending it to the main model (or runs with `--approve-all`). */
private[server] final class ImageLoading(cwd: Path, policy: Policy, approveAll: Boolean):
  import ImageLoading.{Loaded, Request}

  def load(request: Request): Loaded =
    def files(paths: List[Path]): Loaded = loadAll(paths, request.allowClassified || approveAll)
    if request.clipboard then
      Clipboard.readImage() match
        case Left(why) => Loaded(error = Some(why))
        case Right(Clipboard.ClipData.FilePath(path)) => files(List(path))
        case Right(Clipboard.ClipData.Bytes(bytes, label)) =>
          try Loaded(images = List(Images.prepare(bytes, label)))
          catch case NonFatal(e) => Loaded(error = Some(Debug.message(e)))
    else
      request.text match
        case Some(text) => Images.parsePastedPaths(text, cwd).fold(Loaded(matched = false))(files)
        case None => files(request.paths.map(Images.parsePathArg(_, cwd)))

  private def loadAll(paths: List[Path], allowClassified: Boolean): Loaded =
    if paths.size > Images.MaxImagesPerMessage then
      Loaded(error = Some(s"Too many images (${paths.size}, ${Images.MaxImagesPerMessage} max per message)."))
    else
      try
        val files = paths.map: path =>
          val canonical = PlatformPath.canonical(path)
          canonical -> displayPath(canonical)
        val blocked =
          if allowClassified then Nil
          else files.collect { case (path, shown) if policy.effective(ScopeId.Base, path).classified => shown }
        if blocked.nonEmpty then Loaded(classified = blocked)
        else Loaded(images = files.map(Images.fromFile(_, _)))
      catch case NonFatal(e) => Loaded(error = Some(Debug.message(e)))

  private def displayPath(canonical: Path): String =
    val cwdCanonical = PlatformPath.canonical(cwd)
    if PlatformPath.within(canonical, cwdCanonical) && canonical.getNameCount > cwdCanonical.getNameCount then
      ConfigEdits.display(cwdCanonical, canonical)
    else PlatformPath.display(canonical)

private[server] object ImageLoading:
  /** The first of `clipboard`, `text` and `paths` that is given says what to read. */
  final case class Request(paths: List[String], text: Option[String], clipboard: Boolean, allowClassified: Boolean)

  final case class Loaded(
    images: List[ImageInput] = Nil,
    error: Option[String] = None,
    classified: List[String] = Nil,
    matched: Boolean = true,
  ):
    def event(requestId: String): ServerEvent =
      ServerEvent.ImagesLoaded(requestId, images.map(ServerProtocol.imageInfo), error, classified, matched)
