package atc.ui

import atc.TextFiles
import atc.concurrent.StateRef
import atc.protocol.ServerEvent.FileChanged

/** Recent model-visible output and file previews. Classified terminal text is never stored.
  * The count matches the default `maxToolCalls`, so a whole turn's calls stay reachable;
  * memory is bounded by `maxChars`. */
private[ui] final class ToolHistory(maxChars: Int = 8 * 1024 * 1024, maxEntries: Int = 200):
  import ToolHistory.{Entry, State}
  require(maxChars > 0 && maxEntries > 0, "Tool history limits must be positive")

  private val state = StateRef(State())

  private def cap(text: String, limit: Int): String =
    if text.length <= limit then text else TextFiles.takeChars(text, limit) + "\n[retained output limit reached]"

  /** Keep a finished call. The result and the command output share one output limit. */
  def add(
    title: String,
    code: String,
    texts: List[(String, String)],
    result: ToolResult,
    millis: Long,
    live: String,
    changes: List[FileChanged]
  ): Entry =
    val limit = math.min(maxChars / 2, 2 * 1024 * 1024)
    val output = cap(result.render, limit)
    val cappedCode = cap(code, 32000)
    val cappedTexts = texts.map((name, text) => name -> cap(text, 32000))
    val cappedLive = cap(live, (limit - output.length).max(0))
    val cappedChanges = changes.take(50).map(c => c.copy(preview = cap(c.preview, 4000)))
    state.modify: s =>
      val id = s.nextId + 1
      val entry = Entry(id, title, cappedCode, cappedTexts, output, cappedLive, result.success, millis, cappedChanges)
      var retained = s.retained :+ entry
      var totalChars = s.totalChars + entry.size
      while retained.size > maxEntries || (retained.size > 1 && totalChars > maxChars) do
        totalChars -= retained.head.size
        retained = retained.tail
      (State(retained, totalChars, id), entry)

  /** The retained calls, oldest first. */
  def entries: Vector[Entry] = state.get.retained
  /** Retained call IDs, newest first, for `/output` Tab completion. */
  def ids: List[Int] = state.get.retained.reverseIterator.map(_.id).toList
  def get(id: Int): Option[Entry] = state.get.retained.find(_.id == id)
  def latest: Option[Entry] = state.get.retained.lastOption
  def clear(): Unit = state.update(s => s.copy(retained = Vector.empty, totalChars = 0L))

private[ui] object ToolHistory:
  private final case class State(retained: Vector[Entry] = Vector.empty, totalChars: Long = 0L, nextId: Int = 0)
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
    changes: List[FileChanged]
  ):
    val size: Int = code.length + texts.map((name, text) => name.length + text.length).sum + output.length +
      live.length +
      changes.map(c => c.path.length + c.summary.length + c.preview.length).sum
