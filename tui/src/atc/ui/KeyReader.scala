package atc.ui

import atc.concurrent.Locks.withLock

import java.util.concurrent.locks.ReentrantLock

/** Reads the keys while no prompt or pop-up does. During a turn (`busy`) typed text is a
  * correction: Enter submits it (`onSubmit`), unsent text is reported as a draft (`onDraft`)
  * and handed to the next prompt, and `onTick` fires on idle polls to refresh the elapsed
  * clock and flush throttled live views. Between turns, as while a command runs, keys are
  * kept for whatever reads next. Ctrl-C always reports an interrupt. Pop-ups take exclusive
  * control of input with `withPaused`. `onEof`: the terminal is gone. */
private[ui] final class KeyReader(
  terminal: Terminal,
  alerts: Alerts,
  busy: () => Boolean,
  onInterrupt: () => Unit,
  onToggle: () => Unit,
  onSubmit: String => Unit,
  onDraft: String => Unit,
  onTick: () => Unit = () => (),
  onEof: () => Unit = () => (),
):
  private var thread: Option[Thread] = None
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
  /** Keys read between turns, latest first; guarded by `reading`. */
  private var held = List.empty[Int]

  def start(): Unit = if !terminal.plain && thread.isEmpty then
    pasting = false
    running = true
    thread = Some(Background.start("atc-keys")(loop()))

  /** Stop reading. Call without the screen's lock: the key thread may be waiting for it. */
  def stop(): Unit = if thread.isDefined then
    running = false
    pauseLock.withLock(pauseChanged.signalAll())
    try thread.foreach(_.join())
    finally
      thread = None
      giveBack()

  private def giveBack(): Unit = pauseLock.withLock:
    if held.nonEmpty then
      terminal.unread(held.reverse)
      held = Nil

  /** Run `body` with the key thread idle (a pop-up is about to read the terminal). */
  def withPaused[T](body: => T): T =
    pauseLock.withLock(pauseDepth += 1)
    try
      pauseLock.withLock:
        while reading do pauseChanged.await()
        giveBack()
      body
    finally
      pauseLock.withLock:
        pauseDepth -= 1
        // The pop-up read what followed, including the end of a paste the key thread was in.
        pasting = false
        pauseChanged.signalAll()

  /** Number of UTF-16 code units occupied by the last code point ending at `end`. */
  private def charStepBack(sb: StringBuilder, end: Int): Int =
    if end >= 2 && Character.isSurrogatePair(sb.charAt(end - 2), sb.charAt(end - 1)) then 2 else 1

  /** Remove trailing whitespace and the preceding word from the unsent draft. */
  private def deleteLastWord(): Unit = typeAheadLock.withLock:
    var end = typeAhead.length
    while end > 0 && typeAhead.charAt(end - 1).isWhitespace do end -= 1
    while end > 0 && !typeAhead.charAt(end - 1).isWhitespace do
      end -= charStepBack(typeAhead, end)
    typeAhead.setLength(end)

  /** Continue `text`, which the user was typing at a prompt that a turn ended. */
  def continueWith(text: String): Unit = typeAheadLock.withLock(typeAhead.insert(0, text))

  /** Hand the type-ahead to the next prompt. */
  def takeTypeAhead(): String = typeAheadLock.withLock:
    val text = typeAhead.toString
    typeAhead.clear()
    text

  private def doneReading(): Unit = pauseLock.withLock:
    reading = false
    pauseChanged.signalAll()

  private def loop(): Unit =
    var skipLf = false // a CR already added the newline of a CRLF
    var lastReportedDraft = ""
    var eof = false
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
    while running && !eof do
      val mayRead = pauseLock.withLock:
        while pauseDepth > 0 && running do pauseChanged.await()
        reading = running
        reading
      if mayRead && !busy() then
        val key =
          try
            val c = terminal.read(KeyReader.PollMillis)
            if c == Terminal.Eof then eof = true
            else if c >= 0 && c != KeyReader.CtrlC then held ::= c
            c
          finally doneReading()
        if key == KeyReader.CtrlC then onInterrupt()
      else if mayRead then
        giveBack()
        var toggle = false
        var interrupt = false
        var tick = false
        var submitted = Option.empty[String]
        var draftUpdate = Option.empty[String]
        try
          val c = terminal.read(KeyReader.PollMillis)
          if c >= 0 && c != 27 then alerts.touch()
          c match
            case Terminal.Expired => tick = true // no key read: leave skipLf pending
            case Terminal.Eof => eof = true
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
                case KeyReader.CtrlC => interrupt = true
                case 15 if !pasting => toggle = true // Ctrl-O
                case 21 if !pasting => typeAheadLock.withLock(typeAhead.clear()) // Ctrl-U
                case 23 if !pasting => deleteLastWord() // Ctrl-W
                // Swallow escape sequences (arrow and function keys) so their bytes do not
                // enter the type-ahead buffer; a lone Esc discards the unsent draft.
                case 27 => KeyReader.readEscapeSequence(() => terminal.read(30L)) match
                    case "[I" => alerts.focusChanged(true)
                    case "[O" => alerts.focusChanged(false)
                    // Ctrl-C pressed right after Esc, not the end of a sequence.
                    case "\u0003" => interrupt = true
                    case "" if !pasting =>
                      alerts.touch()
                      typeAheadLock.withLock(typeAhead.clear())
                    case "[13;2u" | "[27;2;13~" | "\r" if !pasting =>
                      alerts.touch()
                      typeAheadLock.withLock(typeAhead.append('\n'))
                    case sequence =>
                      alerts.touch()
                      if sequence == "[200~" then pasting = true
                      else if sequence == "[201~" then pasting = false
                case (127 | 8) if !pasting =>
                  typeAheadLock.withLock:
                    if typeAhead.nonEmpty then
                      val end = typeAhead.length
                      typeAhead.setLength(end - charStepBack(typeAhead, end))
                // ch.toChar alone would truncate a non-BMP code point.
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
          doneReading()
        // Dispatch UI callbacks after releasing `reading` so a pop-up waiting on `withPaused` never stalls.
        if interrupt then onInterrupt()
        if toggle then onToggle()
        submitted.foreach(onSubmit)
        draftUpdate.foreach(onDraft)
        if tick then onTick()
    if eof then onEof()

private[ui] object KeyReader:
  private val CtrlC = 3
  private val PollMillis = 40L

  /** Consume CSI/SS3 bytes after ESC, stopping on a final byte, unexpected control, EOF, or timeout. */
  private[ui] def readEscapeSequence(read: () => Int): String =
    val result = StringBuilder()
    def next(): Int =
      val cp = read()
      if cp >= 0 then result.append(String(Character.toChars(cp)))
      cp
    next() match
      case '[' =>
        var cp = next()
        // CSI parameter and intermediate bytes occupy 0x20..0x3f; final bytes are 0x40..0x7e.
        while result.length < 64 && cp >= 0x20 && cp <= 0x3f do cp = next()
      case 'O' =>
        val _ = next()
      case _ => ()
    result.toString
