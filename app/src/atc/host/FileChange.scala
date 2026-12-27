package atc.host

import atc.TextFiles
import atc.platform.PlatformPath

import java.nio.file.{Files, Path}
import scala.util.Using
import scala.util.control.NonFatal

/** A bounded preview of an unclassified file operation, for the terminal only. */
final case class FileChange(path: String, summary: String, preview: String, hasDiffPreview: Boolean = true)

private[atc] object FileChange:
  private val MaxBytes = 64000
  private val MaxPreviewLines = 40
  private val MaxPreviewLineChars = 240
  final case class Snapshot(exists: Boolean, text: Option[String])

  /** A final link is not followed: deleting one must not report, or read, what it reaches. */
  def snapshot(path: Path): Snapshot =
    try
      if PlatformPath.isLink(path) then Snapshot(true, None)
      else if !Files.exists(path) then Snapshot(false, Some(""))
      else if !Files.isRegularFile(path) || Files.size(path) > MaxBytes then Snapshot(true, None)
      else
        val bytes = Using.resource(Files.newInputStream(path).nn)(_.readNBytes(MaxBytes + 1).nn)
        if bytes.length > MaxBytes then Snapshot(true, None)
        else
          val text = TextFiles.decodeStrictUtf8(bytes).filter(!_.contains('\u0000'))
          Snapshot(true, text)
    catch case NonFatal(_) => Snapshot(true, None)

  def between(path: String, operation: String, before: Snapshot, after: Snapshot): Option[FileChange] =
    if before == after && before.text.isDefined then None
    else
      (before.text, after.text) match
        case (Some(old), Some(updated)) =>
          val a = TextFiles.splitLines(old).lines.toVector
          val b = TextFiles.splitLines(updated).lines.toVector
          val minLen = math.min(a.size, b.size)
          var prefix = 0
          while prefix < minLen && a(prefix) == b(prefix) do prefix += 1
          var suffix = 0
          while suffix < minLen - prefix && a(a.size - 1 - suffix) == b(b.size - 1 - suffix) do suffix += 1
          val removed = a.slice(prefix, a.size - suffix)
          val added = b.slice(prefix, b.size - suffix)
          val totalLines = removed.size + added.size
          // Share the preview budget when both sides are large so added lines stay visible.
          val half = MaxPreviewLines / 2
          val removedBudget =
            if removed.size > half && added.size > half then half
            else (MaxPreviewLines - added.size.min(half)).max(MaxPreviewLines - added.size)
          val shownRemoved =
            removed.take(removedBudget).map(line => TextFiles.takeChars("- " + line, MaxPreviewLineChars))
          val shownAdded = added
            .take(MaxPreviewLines - shownRemoved.size)
            .map(line => TextFiles.takeChars("+ " + line, MaxPreviewLineChars))
          val body =
            if totalLines == 0 then
              if !before.exists || !after.exists then "[empty file]" else "[line endings or final newline changed]"
            else (shownRemoved ++ shownAdded).mkString("\n")
          val note = if totalLines > MaxPreviewLines then "\n[diff preview truncated]" else ""
          val action = if !before.exists then "created" else if !after.exists then "deleted" else "updated"
          Some(FileChange(path, s"$action (+${added.size} -${removed.size})", s"@@ line ${prefix + 1} @@\n$body$note"))
        case _ =>
          Some(
            FileChange(
              path,
              operation,
              "[text preview unavailable: binary, directory or large file]",
              hasDiffPreview = false,
            )
          )
