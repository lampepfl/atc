package atc.ui

/** Bounded output buffer with incremental line counts. `tail(n)` scans backward
  * for the requested lines. Overflow discards a prefix at a line boundary when
  * possible, or within a line when necessary to enforce the character limit.
  * The buffer grows to half as much again before it is cut back to `cap`, so a
  * stream of small appends does not move the whole text on each one. */
private[ui] final class TailBuffer(cap: Int):
  private val sb = StringBuilder()
  private var newlines = 0L
  def append(text: String): Unit =
    newlines += text.count(_ == '\n')
    sb.append(text)
    if sb.length > cap + cap / 2 then
      val minKeepStart = sb.length - cap
      val nl = sb.indexOf("\n", minKeepStart)
      val cut =
        if nl >= 0 && nl < sb.length - 1 then nl + 1
        else if minKeepStart > 0 && minKeepStart < sb.length && Character.isLowSurrogate(sb.charAt(minKeepStart)) then
          minKeepStart + 1
        else minKeepStart
      sb.delete(0, cut)
  /** Everything retained: the whole text while under the cap, then at least the lines of its last `cap` characters. */
  def text: String = sb.toString
  /** Whether the retained buffer ends with a newline, in O(1) without copying. */
  def endsWithNewline: Boolean = sb.nonEmpty && sb.charAt(sb.length - 1) == '\n'
  /** Complete newline-terminated lines ever appended (excludes any unfinished trailing line). */
  def completedLines: Long = newlines
  /** Lines ever appended (each `\n` ends one), plus an unfinished last line. */
  def lineCount: Long = newlines + (if sb.nonEmpty && sb.charAt(sb.length - 1) != '\n' then 1 else 0)
  /** Up to `max` leading retained lines together with the total number of retained lines,
    * without copying the entire buffer into a `String`. */
  def headLines(max: Int): (List[String], Int) =
    if sb.isEmpty then (Nil, 0)
    else
      val out = List.newBuilder[String]
      var count = 0
      var start = 0
      var i = 0
      val n = sb.length
      while i < n do
        if sb.charAt(i) == '\n' then
          if count < max then
            val end = if i > start && sb.charAt(i - 1) == '\r' then i - 1 else i
            out += sb.substring(start, end)
          count += 1
          start = i + 1
        i += 1
      if start < n then
        if count < max then out += sb.substring(start, n)
        count += 1
      (out.result(), count)
  /** The last `n` lines (an unfinished last line counts; a trailing newline is not a line). */
  def tail(n: Int): List[String] =
    if n <= 0 then Nil
    else
      var i = if sb.nonEmpty && sb.charAt(sb.length - 1) == '\n' then sb.length - 2 else sb.length - 1
      var nl = 0
      while i >= 0 && nl < n do
        if sb.charAt(i) == '\n' then nl += 1
        i -= 1
      // `nl < n` means we ran off the front before finding n newlines (return all);
      // otherwise `i` sits just before the n-th newline from the end, which is -1
      // when that newline is the first character, so `i + 2` is the correct start.
      val text = if nl < n then sb.toString else sb.substring(i + 2)
      text.split("\n", -1).toList match
        case init :+ "" => init
        case ls => ls
  def clear(): Unit =
    sb.clear()
    newlines = 0

private[ui] object TailBuffer:
  /** Cap on the text a live view retains (the front is dropped whole lines). */
  val MaxChars: Int = 1024 * 1024
