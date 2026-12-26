package atc.ui

/** The text being typed at a prompt and the cursor in it, a UTF-16 index that never falls
  * inside a surrogate pair. */
private[ui] final class LineBuffer:
  private var text = ""
  private var at = 0
  /** What the last kill removed, for Ctrl-Y. */
  private var killed = ""
  private var undoable = List.empty[(String, Int)]

  override def toString: String = text
  def cursor: Int = at
  def length: Int = text.length
  def beforeCursor: String = text.substring(0, at)

  def set(value: String): Unit =
    text = value
    at = value.length

  /** Start over with `value`, without anything to undo. */
  def reset(value: String): Unit =
    set(value)
    undoable = Nil

  def insert(value: String): Unit = replace(at, at, value)

  private def replace(from: Int, until: Int, value: String): Unit =
    text = text.substring(0, from) + value + text.substring(until)
    at = from + value.length

  /** Remove up to `count` UTF-16 code units before the cursor. */
  def deleteBefore(count: Int): Unit = replace((at - count).max(0), at, "")

  /** Run `edit` and remember the text it changed, for `undo`. */
  def undoably(edit: => Unit): Unit =
    val before = (text, at)
    edit
    if text != before._1 then undoable = (before :: undoable).take(LineBuffer.MaxUndo)

  def undo(): Unit = undoable match
    case (before, cursor) :: rest =>
      text = before
      at = cursor
      undoable = rest
    case Nil => ()

  private def before(i: Int): Int = if i <= 0 then 0 else text.offsetByCodePoints(i, -1)
  private def after(i: Int): Int = if i >= text.length then text.length else text.offsetByCodePoints(i, 1)
  private def lineStart(i: Int): Int = text.lastIndexOf('\n', i - 1) + 1
  private def lineEnd(i: Int): Int =
    val end = text.indexOf('\n', i)
    if end < 0 then text.length else end
  private def isWordCodePoint(cp: Int): Boolean = Character.isLetterOrDigit(cp)
  private def wordStart(isPart: Int => Boolean): Int =
    var i = at
    while i > 0 && !isPart(text.codePointBefore(i)) do i = before(i)
    while i > 0 && isPart(text.codePointBefore(i)) do i = before(i)
    i
  private def wordEnd: Int =
    var i = at
    while i < text.length && !isWordCodePoint(text.codePointAt(i)) do i = after(i)
    while i < text.length && isWordCodePoint(text.codePointAt(i)) do i = after(i)
    i

  def backspace(): Unit = replace(before(at), at, "")
  def delete(): Unit = { val end = after(at); val start = at; replace(start, end, "") }
  def left(): Unit = at = before(at)
  def right(): Unit = at = after(at)
  def home(): Unit = at = lineStart(at)
  def end(): Unit = at = lineEnd(at)
  def wordLeft(): Unit = at = wordStart(isWordCodePoint)
  def wordRight(): Unit = at = wordEnd

  /** The cursor one line up or down, at the same column where the line has it; false at the edge. */
  def up(): Boolean =
    val start = lineStart(at)
    start > 0 && { moveTo(lineStart(start - 1), at - start); true }
  def down(): Boolean =
    val end = lineEnd(at)
    end < text.length && { moveTo(end + 1, at - lineStart(at)); true }
  private def moveTo(start: Int, column: Int): Unit =
    val target = (start + column).min(lineEnd(start))
    val splits = target > 0 && target < text.length &&
      Character.isSurrogatePair(text.charAt(target - 1), text.charAt(target))
    at = if splits then target - 1 else target

  private def kill(from: Int, until: Int): Unit = if until > from then
    killed = text.substring(from, until)
    replace(from, until, "")
  def killWord(): Unit = kill(wordStart(cp => !Character.isWhitespace(cp)), at)
  def killWordBefore(): Unit = kill(wordStart(isWordCodePoint), at)
  def killWordAfter(): Unit = { val start = at; kill(start, wordEnd) }
  def killToStart(): Unit = kill(lineStart(at), at)
  /** To the end of the line, or the line break when the cursor is at one. */
  def killToEnd(): Unit =
    val end = lineEnd(at)
    kill(at, if end == at then after(at) else end)
  def yank(): Unit = insert(killed)

private[ui] object LineBuffer:
  private val MaxUndo = 200
