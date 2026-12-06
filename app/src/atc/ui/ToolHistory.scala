package atc.ui

import atc.host.FileChange
import atc.sandbox.ExecutionResult

/** Recent model-visible output and file previews. Classified terminal text is never stored.
  * The count matches the default `maxToolCalls`, so a whole turn's calls stay reachable;
  * memory is bounded by `maxChars`. */
private[ui] final class ToolHistory(maxChars: Int = 8 * 1024 * 1024, maxEntries: Int = 200):
  import ToolHistory.Entry
  require(maxChars > 0 && maxEntries > 0, "Tool history limits must be positive")

  private var retained = Vector.empty[Entry]
  private var totalChars = 0L
  private var nextId = 0
  private def cap(text: String, limit: Int): String =
    if text.length <= limit then text else text.take(limit) + "\n[retained output limit reached]"

  /** Keep a finished call. The result and the command output share one output limit. */
  def add(
    title: String,
    code: String,
    texts: List[(String, String)],
    result: ExecutionResult,
    millis: Long,
    live: String,
    changes: List[FileChange]
  ): Entry = synchronized:
    nextId += 1
    val limit = math.min(maxChars / 2, 2 * 1024 * 1024)
    val output = cap(result.render, limit)
    val entry = Entry(
      nextId,
      title,
      cap(code, 32000),
      texts.map((name, text) => name -> cap(text, 32000)),
      output,
      cap(live, (limit - output.length).max(0)),
      result.success,
      millis,
      changes.take(50).map(c => c.copy(preview = cap(c.preview, 4000)))
    )
    retained :+= entry
    totalChars += entry.size
    while retained.size > maxEntries || (retained.size > 1 && totalChars > maxChars) do
      totalChars -= retained.head.size
      retained = retained.tail
    entry

  /** The retained calls, oldest first. */
  def entries: Vector[Entry] = synchronized(retained)
  /** Retained call IDs, newest first, for `/output` Tab completion. */
  def ids: List[Int] = synchronized(retained.reverseIterator.map(_.id).toList)
  def get(id: Int): Option[Entry] = synchronized(retained.find(_.id == id))
  def latest: Option[Entry] = synchronized(retained.lastOption)
  def clear(): Unit = synchronized:
    retained = Vector.empty
    totalChars = 0L

private[ui] object ToolHistory:
  /** One finished call: `texts` are those it sent, `output` is what the REPL returned,
    * without the hints and the cut of the model's copy, and `live` is what the commands
    * it ran wrote. */
  final case class Entry(
    id: Int,
    title: String,
    code: String,
    texts: List[(String, String)],
    output: String,
    live: String,
    success: Boolean,
    millis: Long,
    changes: List[FileChange]
  ):
    val size: Int = code.length + texts.map((name, text) => name.length + text.length).sum + output.length +
      live.length +
      changes.map(c => c.path.length + c.summary.length + c.preview.length).sum
