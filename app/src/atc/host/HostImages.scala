package atc.host

import atc.lib.*
import atc.llm.{ImageInput, Images}

import scala.util.Try

/** Images read for agent code and registered for display in the agent's reply. */
private[host] trait HostImages:
  self: Host =>

  def readImage(path: String)(using fs: FileSystem): Image =
    val p = canonical(path)
    requireReadable(scopeOf(fs), p, "readImage", "readImageClassified")
    ImageImpl(Images.fromFile(p, fromCwd(p)))

  /** Like `FileEntry.readClassified`: the permission check and any failure stay inside the result. */
  def readImageClassified(path: String)(using fs: FileSystem): Classified[Image] =
    val scope = scopeOf(fs)
    ClassifiedImpl:
      ClassifiedImpl.attempt:
        val p = canonical(path)
        requireRead(scope, p, "readImageClassified")
        ImageImpl(Images.fromFile(p, fromCwd(p)))

  def showImages(images: Map[String, Image])(using user: UserIO): Unit =
    val prepared = checkedShare("showImages", images).map((key, image) => key -> ImageImpl.unwrap(image))
    val listed = prepared.toList.sortBy(_._1).map((key, img) => s"$key: ${img.description}")
    reportShared(output.imagesShared(prepared), listed)

  /** Failed or foreign values are left out silently: nothing reported depends on a secret. */
  def showClassifiedImages(images: Map[String, Classified[Image]])(using user: UserIO): Unit =
    val checked = checkedShare("showClassifiedImages", images)
    val prepared = checked.flatMap: (key, classified) =>
      ClassifiedImpl.unwrap(classified).flatMap(image => Try(ImageImpl.unwrap(image))).toOption.map(key -> _)
    reportShared(output.imagesShared(prepared), checked.keys.toList.sorted)

  private def checkedShare[V](operation: String, images: Map[String, V]): Map[String, V] =
    if Host.inMonitor then throw UnsupportedOperationException(s"$operation cannot be called from a background monitor")
    if ClassifiedImpl.running then
      throw SecurityException(s"$operation cannot be called inside a classified computation")
    if images.size > Images.MaxImagesPerMessage then
      throw IllegalArgumentException(s"$operation: at most ${Images.MaxImagesPerMessage} images per call")
    images.keys.find(!HostImages.KeyPattern.matches(_)).foreach: key =>
      throw IllegalArgumentException(
        s"$operation: invalid key \"$key\" (use 1-64 letters, digits, '.', '_' or '-')"
      )
    images

  private def reportShared(displayed: Boolean, listed: List[String]): Unit =
    val note =
      if listed.isEmpty then "[no images registered]\n"
      else if displayed then
        s"[images registered for your reply; put `![alt](key)` alone on a line to show one: ${listed.mkString("; ")}]\n"
      else
        "[the user's interface cannot display images inline; `![alt](key)` lines in your reply will show as text]\n"
    output.print(note, note)

private[host] object HostImages:
  /** Keys must survive Markdown image syntax unchanged: no spaces, brackets or parentheses. */
  val KeyPattern = """[A-Za-z0-9._-]{1,64}""".r
