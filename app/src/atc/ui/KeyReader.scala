package atc.ui

import atc.Threads
import atc.concurrent.Locks.withLock

import org.jline.terminal.{Attributes, Terminal}
import org.jline.utils.NonBlockingReader

import java.io.IOException
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

/** During turns, read corrections and Ctrl-O in raw mode on a thread of its own.
  * Enter submits a correction (`onSubmit`); unsent text changes are reported as a draft
  * (`onDraft`) and handed to the next prompt, while `onTick` fires on idle poll intervals
  * to refresh the elapsed clock and flush throttled live views. Pop-ups take exclusive
  * control of input with `withPaused`. */
private[ui] final class KeyReader(
  terminal: Terminal,
  plain: Boolean,
  alerts: Alerts,
  onToggle: () => Unit,
  onSubmit: String => Unit,
  onDraft: String => Unit,
  emit: Option[String => Unit] = None,
  onTick: () => Unit = () => (),
):
  private val out = terminal.writer()
  private val writeControl: String => Unit = emit.getOrElse: text =>
    out.print(text)
    out.flush()
  private var thread: Option[Thread] = None
  private var saved: Option[Attributes] = None
  @volatile private var running = false
  /** The pop-up handshake, with `pauseDepth` and `reading` guarded by `pauseLock`. A pop-up
    * may not read while the key thread is inside `read`, and the key thread may not start
    * a read once a pop-up asked for the pause. Every change of `reading`, `pauseDepth` and
    * `running` signals `pauseChanged`, so the waits below have no timeout. */
  private val pauseLock = ReentrantLock()
  private val pauseChanged = pauseLock.newCondition().nn
  private var pauseDepth = 0
  private var reading = false
  private val typeAheadLock = ReentrantLock()
  private val typeAhead = StringBuilder()
  /** Inside a bracketed paste. The key thread reads it; a pause clears it under pauseLock. */
  private var pasting = false

  def start(): Unit = if !plain && thread.isEmpty then
    saved = Some(terminal.enterRawMode())
    alerts.reportFocus(true)
    writeControl(Ansi.PasteOn)
    pasting = false
    running = true
    thread = Some(Threads.startVirtual("atc-keys")(() => loop()))

  /** Stop the thread and restore the terminal. Call without the screen's lock:
    * the key thread may be waiting for it. */
  def stop(): Unit =
    running = false
    pauseLock.withLock(pauseChanged.signalAll())
    try
      thread.foreach: t =>
        try t.join(2500)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
    finally
      thread = None
      // Still in raw mode: a report arriving now waits unechoed for the next reader.
      try alerts.reportFocus(false)
      catch case NonFatal(_) => ()
      saved.foreach: attrs =>
        try terminal.setAttributes(attrs)
        catch case NonFatal(_) => ()
      saved = None
      if !plain then
        try writeControl(Ansi.PasteOff)
        catch case NonFatal(_) => ()

  /** Run `body` with the key thread idle (a pop-up is about to read the terminal). */
  def withPaused[T](body: => T): T =
    pauseLock.withLock(pauseDepth += 1)
    try
      pauseLock.withLock:
        while reading do pauseChanged.await()
      body
    finally
      val resume = pauseLock.withLock:
        pauseDepth -= 1
        // The pop-up read what followed, including the end of a paste the key thread was in.
        pasting = false
        val active = pauseDepth == 0 && running
        pauseChanged.signalAll()
        active
      if resume then
        alerts.reportFocus(true) // an answer read by the line reader turned it off
        writeControl(Ansi.PasteOn)

  /** Number of UTF-16 code units occupied by the last code point ending at `end`. */
  private def charStepBack(sb: StringBuilder, end: Int): Int =
    if end >= 2 && Character.isSurrogatePair(sb.charAt(end - 2), sb.charAt(end - 1)) then 2 else 1

  /** Remove trailing spaces/tabs and the preceding word from the unsent draft. */
  private def deleteLastWord(): Unit = typeAheadLock.withLock:
    var end = typeAhead.length
    while end > 0 && (typeAhead.charAt(end - 1) == ' ' || typeAhead.charAt(end - 1) == '\t') do end -= 1
    while end > 0 && !typeAhead.charAt(end - 1).isWhitespace do
      end -= charStepBack(typeAhead, end)
    typeAhead.setLength(end)

  /** Hand the type-ahead to the next prompt. */
  def takeTypeAhead(): String = typeAheadLock.withLock:
    val text = typeAhead.toString
    typeAhead.clear()
    text

  private def loop(): Unit =
    val in: NonBlockingReader = terminal.reader()
    var skipLf = false // a CR already added the newline of a CRLF
    var lastReportedDraft = ""
    /** Enter, typed: a `\` right before it continues the line, as at the prompt. A terminal
      * that cannot report Shift-Enter is set up to send that pair. Returns submitted text if any. */
    def enter(): Option[String] = typeAheadLock.withLock:
      val last = typeAhead.length - 1
      if last >= 0 && typeAhead.charAt(last) == '\\' then
        typeAhead.setCharAt(last, '\n')
        None
      else
        val text = typeAhead.toString.trim
        if text.nonEmpty then
          typeAhead.clear()
          Some(text)
        else None
    while running do
      val mayRead = pauseLock.withLock:
        while pauseDepth > 0 && running do pauseChanged.await()
        reading = running
        reading
      if mayRead then
        var toggle = false
        var tick = false
        var submitted = Option.empty[String]
        var draftUpdate = Option.empty[String]
        try
          val c =
            try in.read(100L)
            catch case NonFatal(_) => -1
          if c >= 0 && c != 27 then alerts.touch()
          c match
            case NonBlockingReader.READ_EXPIRED => tick = true // no key read: leave skipLf pending
            case -1 => running = false
            case '\r' =>
              if pasting then typeAheadLock.withLock(typeAhead.append('\n'))
              else submitted = enter()
              skipLf = true
            // Only an LF right after a CR completes a CRLF; any other key clears `skipLf`.
            case '\n' =>
              if !skipLf then
                if pasting then typeAheadLock.withLock(typeAhead.append('\n'))
                else submitted = enter()
              skipLf = false
            case other =>
              skipLf = false
              other match
                case 15 if !pasting => toggle = true // Ctrl-O
                case 21 if !pasting => typeAheadLock.withLock(typeAhead.clear()) // Ctrl-U
                case 23 if !pasting => deleteLastWord() // Ctrl-W
                // Swallow escape sequences (arrow and function keys) so their bytes do not
                // enter the type-ahead buffer; a lone Esc discards the unsent draft.
                case 27 => KeyReader.readEscapeSequence(() => in.read(30L)) match
                    case "[I" => alerts.focusChanged(true)
                    case "[O" => alerts.focusChanged(false)
                    case "" if !pasting =>
                      alerts.touch()
                      typeAheadLock.withLock(typeAhead.clear())
                    case sequence =>
                      alerts.touch()
                      if sequence == "[200~" then pasting = true
                      else if sequence == "[201~" then pasting = false
                case (127 | 8) if !pasting =>
                  typeAheadLock.withLock:
                    if typeAhead.nonEmpty then
                      val end = typeAhead.length
                      typeAhead.setLength(end - charStepBack(typeAhead, end))
                // ch.toChar alone would truncate a non-BMP code point; UTF-16 units
                // (a reader that delivers surrogates) pass through reassembled.
                case ch if ch > 0xffff => typeAheadLock.withLock(typeAhead.append(String(Character.toChars(ch))))
                case ch if (ch >= 32 && ch != 127 && (ch < 0x80 || ch > 0x9f)) || ch == '\t' =>
                  typeAheadLock.withLock(typeAhead.append(ch.toChar))
                case _ => ()
          // A paste reports its text once, at its end, not with every byte; a pause
          // in the input still reports it, while idle ticks use `onTick`.
          if !pasting || tick then
            val current = typeAheadLock.withLock(typeAhead.toString)
            if current != lastReportedDraft then
              lastReportedDraft = current
              draftUpdate = Some(current)
        finally
          pauseLock.withLock:
            reading = false
            pauseChanged.signalAll()
        // Dispatch UI callbacks after releasing `reading` so a pop-up waiting on `withPaused` never stalls.
        if toggle then onToggle()
        submitted.foreach(onSubmit)
        draftUpdate.foreach(onDraft)
        if tick then onTick()

private[ui] object KeyReader:
  /** Consume CSI/SS3 bytes after ESC, stopping on a final byte, EOF or timeout. */
  private[ui] def readEscapeSequence(read: () => Int): String =
    val result = StringBuilder()
    def next(): Int =
      try
        val char = read()
        if char >= 0 then result.append(char.toChar)
        char
      catch case _: IOException => -1
    next() match
      case '[' =>
        var char = next()
        while result.length < 64 && char >= 0 && !(char >= 0x40 && char <= 0x7e) do char = next()
      case 'O' => next(); ()
      case _ => ()
    result.toString
