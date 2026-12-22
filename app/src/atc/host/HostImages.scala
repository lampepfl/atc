package atc.host

import atc.lib.*
import atc.llm.Images

/** Images read for agent code. */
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
