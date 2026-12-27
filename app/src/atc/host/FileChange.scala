package atc.host

import atc.{LineChanges, TextFiles}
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
          val LineChanges(prefix, removed, added, _) = LineChanges.between(old, updated)
          val totalLines = removed.size + added.size
          // Reserve up to half of the preview for additions.
          val removedBudget = MaxPreviewLines - added.size.min(MaxPreviewLines / 2)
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
          Some(FileChange(
            path,
            s"$action (+${added.size} -${removed.size})",
            s"@@ line ${prefix.size + 1} @@\n$body$note"
          ))
        case _ =>
          Some(
            FileChange(
              path,
              operation,
              "[text preview unavailable: binary, directory or large file]",
              hasDiffPreview = false,
            )
          )
