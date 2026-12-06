package atc.host

import atc.platform.Interruptible

import java.util.ArrayDeque
import java.util.concurrent.TimeUnit
import java.util.regex.Pattern

/** A bounded text buffer fed by a drain thread and read by the agent. A
  * [[OutputBuffer.Head]] keeps the first `cap` characters and drops the rest,
  * which suits a foreground command whose first megabytes carry the diagnostics;
  * a [[OutputBuffer.Tail]] drops the oldest text, which suits a long-running
  * process whose recent output matters. Reads may consume, so an interactive
  * session sees each chunk once. */
private[atc] sealed trait OutputBuffer:
  def append(text: String): Unit

  /** The unread text, left in place. */
  final def peek: String = synchronized(peekUnlocked())

  /** The unread text, consumed. */
  def take(): String

  /** The first `n` unread characters, consumed. */
  final def consume(n: Int): String = synchronized(consumeUnlocked(n))

  protected def peekUnlocked(): String
  protected def consumeUnlocked(n: Int): String

  /** A note to append once the cap has dropped text, else "". */
  def marker: String

  /** Monotonic mutation counter incremented whenever unread content changes. */
  private var version: Long = 0L

  protected final def bumpVersion(): Unit = version += 1L

  /** The unread text up to and including the first match of `pattern`, consumed; `None`
    * (nothing consumed) when it does not match. One critical section: a tail buffer
    * dropping its front between a peek and a consume would shift the offsets. */
  def consumeThrough(pattern: Pattern): Option[String] = synchronized:
    val matcher = pattern.matcher(Interruptible(peekUnlocked()))
    if matcher.find() then Some(consumeUnlocked(matcher.end())) else None

  /** Set once the process has exited and its output has all landed (`end()`). */
  private var ended = false

  /** Wait up to `ms` milliseconds for `pattern` to match unread output, scanning each buffer
    * version at most once with regex evaluation outside the buffer lock and re-checking
    * `version` before consuming. */
  def awaitMatch(pattern: Pattern, ms: Long): Option[String] =
    val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(math.max(1L, ms))
    var lastScanned = -1L
    var retries = 0
    var matched: Option[String] = None
    var done = false
    while !done && matched.isEmpty do
      val (ver, text, isEnded) = synchronized((version, peekUnlocked(), ended))
      if ver != lastScanned then
        lastScanned = ver
        val matcher = pattern.matcher(Interruptible(text))
        if matcher.find() then
          val end = matcher.end()
          val consumed = synchronized:
            if version == ver then Some(consumeUnlocked(end)) else None
          consumed match
            case some @ Some(_) => matched = some
            case None =>
              retries += 1
              if retries >= 2 then
                matched = consumeThrough(pattern)
                retries = 0
      if matched.isEmpty then
        if isEnded then
          val verNow = synchronized(version)
          if verNow == lastScanned then done = true
        else if System.nanoTime() - deadline >= 0L then done = true
        else
          synchronized:
            var timedOut = false
            while version == lastScanned && !ended && !timedOut do
              val remainingNanos = deadline - System.nanoTime()
              if remainingNanos <= 0L then timedOut = true
              else
                val millis = remainingNanos / 1_000_000L
                val nanos = (remainingNanos % 1_000_000L).toInt
                wait(millis, nanos)
            if timedOut then done = true
    matched

  def end(): Unit = synchronized:
    ended = true
    notifyAll()

private[atc] object OutputBuffer:
  def apply(cap: Int, keepHead: Boolean): OutputBuffer = if keepHead then Head(cap) else Tail(cap)

  /** Keeps the first `cap` characters. */
  final class Head(cap: Int) extends OutputBuffer:
    private val retained = java.lang.StringBuilder()
    private var truncated = false

    def append(text: String): Unit = synchronized:
      val room = cap - retained.length
      if text.length > room then truncated = true
      if room > 0 && text.nonEmpty then
        retained.append(text, 0, math.min(room, text.length))
        bumpVersion()
        notifyAll()

    protected def peekUnlocked(): String = retained.toString

    def take(): String = synchronized:
      val all = retained.toString
      if retained.length > 0 then
        retained.setLength(0)
        bumpVersion()
      all

    protected def consumeUnlocked(n: Int): String =
      if n <= 0 || retained.length == 0 then ""
      else
        val end = math.min(n, retained.length)
        val taken = retained.substring(0, end).nn
        retained.delete(0, end)
        bumpVersion()
        taken

    def marker: String = synchronized(if truncated then s"\n...[truncated: output exceeded $cap characters]..." else "")

  /** Keeps the last `cap` characters in bounded-size chunks, so dropping the
    * front is a constant-time list removal rather than a full-buffer shift.
    * Small appends share a chunk, so a process producing one character at a
    * time cannot turn the character cap into millions of retained `String`s. */
  final class Tail(cap: Int) extends OutputBuffer:
    private val MaxChunkChars = 8 * 1024
    private val chunkChars = math.max(1, math.min(cap, MaxChunkChars))
    private val chunks = ArrayDeque[java.lang.StringBuilder]()
    /** Characters already dropped from the front of the first chunk. */
    private var headSkip = 0
    /** Total retained characters, excluding [[headSkip]]. */
    private var length = 0
    private var truncated = false

    def append(text: String): Unit = synchronized:
      if text.nonEmpty then
        var offset = 0
        while offset < text.length do
          val last = chunks.peekLast()
          val chunk =
            if last != null && last.length < chunkChars then last
            else
              val fresh = java.lang.StringBuilder(chunkChars)
              chunks.addLast(fresh)
              fresh
          val copied = math.min(chunkChars - chunk.length, text.length - offset)
          chunk.append(text, offset, offset + copied)
          offset += copied
          length += copied
          while length > cap do
            truncated = true
            val first = chunks.peekFirst().nn
            val firstLength = first.length - headSkip
            val excess = length - cap
            if firstLength <= excess then
              chunks.removeFirst()
              length -= firstLength
              headSkip = 0
            else
              headSkip += excess
              length -= excess
        bumpVersion()
        notifyAll()

    protected def peekUnlocked(): String =
      val out = java.lang.StringBuilder(length)
      var first = true
      chunks.forEach: chunk =>
        if first then
          out.append(chunk, headSkip, chunk.length)
          first = false
        else out.append(chunk)
      out.toString

    def take(): String = synchronized:
      val all = peekUnlocked()
      if length > 0 then
        chunks.clear()
        headSkip = 0
        length = 0
        bumpVersion()
      all

    protected def consumeUnlocked(n: Int): String =
      if n <= 0 || length == 0 then ""
      else
        val out = java.lang.StringBuilder(math.min(n, length))
        var remaining = n
        while remaining > 0 && !chunks.isEmpty do
          val first = chunks.peekFirst().nn
          val available = first.length - headSkip
          if available <= remaining then
            out.append(first, headSkip, first.length)
            chunks.removeFirst()
            headSkip = 0
            length -= available
            remaining -= available
          else
            out.append(first, headSkip, headSkip + remaining)
            headSkip += remaining
            length -= remaining
            remaining = 0
        bumpVersion()
        out.toString

    def marker: String =
      synchronized(if truncated then s"\n...[older output dropped: exceeded $cap characters]...\n" else "")

    /** Exposed only for a focused invariant test: retained storage must be
      * bounded by chunks, not by the number of append calls. */
    private[atc] def retainedChunkCount: Int = synchronized(chunks.size)
