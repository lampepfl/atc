package atc.ui

import atc.commands.SlashCommand
import atc.concurrent.Locks.withLock
import atc.llm.{ImageInput, Images}

import org.jline.keymap.KeyMap
import org.jline.reader.{
  Binding,
  Candidate,
  Completer,
  EOFError,
  EndOfFileException,
  LineReader,
  MaskingCallback,
  ParsedLine,
  Parser,
  Reference,
  UserInterruptException,
  Widget,
}
import org.jline.reader.impl.{DefaultHighlighter, DefaultParser, LineReaderImpl}
import org.jline.reader.impl.history.DefaultHistory
import org.jline.terminal.Terminal
import org.jline.utils.{AttributedString, AttributedStringBuilder, AttributedStyle, InfoCmp}

import java.nio.file.Path
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import Ansi.{Bold, Cyan}

/** The JLine line reader for the prompt and for typed answers: history, ghost
  * text for the predicted next message, slash-command completion, multi-line
  * input ([[Continuation]]), placeholders for long pastes ([[PastedText]]) and
  * the key bindings that go with them. A changed buffer and focus reports go
  * to `alerts`. */
private[ui] final class PromptReader(screen: Screen, historyPath: Path, alerts: Alerts):
  private val terminal: Terminal = screen.terminal
  private val plain = screen.plain

  /** Ctrl-O in a read: `Tui` switches between the compact and the expanded view. */
  @volatile var onToggle: () => Unit = () => ()
  /** Ctrl-V at the main prompt: attempt to read an image from the OS clipboard. */
  @volatile var onPasteImage: () => Either[String, ImageInput] = () => Left("No image in clipboard.")
  /** Bracketed paste at the main prompt: detect dragged/pasted local image file paths. */
  @volatile var onPastedPaths: String => Option[Either[String, List[ImageInput]]] = _ => None
  /** Remaining image attachment slots for this message (staged + inline). */
  @volatile var remainingImageSlots: () => Int = () => (Images.MaxImagesPerMessage - pastedImages.size).max(0)

  /** What [[whileReading]] hands its widget; set and cleared under `actionLock`. */
  private var action: () => Unit = () => ()
  private val actionLock = ReentrantLock()

  /** The predicted next message (`suggest`), drawn as ghost text after what
    * is typed as long as that is a prefix of it, at the main prompt only. */
  @volatile var suggestion: Option[String] = None
  /** Set while a read ends: its final redraw is what stays on screen, without a list or ghost text. */
  @volatile private var closing = false
  /** What the ghost text would add to `typed`: the rest of the suggestion. Answers and
    * secrets get none, so Tab or → cannot put the prediction into an API key. */
  private def ghost(typed: String): Option[String] =
    suggestion.filter(s => mainPrompt && s.length > typed.length && s.startsWith(typed)).map(_.drop(typed.length))

  /** The line reader's highlighter, with the ghost text appended in faint
    * style. The cursor is positioned from the buffer, not from this string,
    * so the extra text is display only. */
  private object ghostHighlighter extends DefaultHighlighter:
    /** The buffer at the last redraw: a change means the user is typing. */
    var seen = ""
    override def highlight(r: LineReader, buffer: String): AttributedString =
      if buffer != seen then
        seen = buffer
        alerts.touch()
      val text = super.highlight(r, buffer).nn
      val withText =
        pasted.pattern.filter(_ => !plain).fold(text)(text.styleMatches(_, PromptReader.PlaceholderStyle).nn)
      val base =
        pastedImages.pattern.filter(_ => !plain).fold(withText)(withText.styleMatches(
          _,
          PromptReader.PlaceholderStyle
        ).nn)
      ghost(buffer) match
        case Some(rest) if !plain && !closing =>
          AttributedStringBuilder().append(base).styled(AttributedStyle.DEFAULT.faint(), rest).toAttributedString.nn
        case _ => base

  /** Tab completion for slash commands, by plain string matching: given the
    * words typed so far (the last one possibly empty or partial), the values
    * the last word may take. The app fills this in with its commands and
    * their arguments; nothing else on the line is completed. Values can be
    * model aliases from a project config or ids a provider listed, so terminal
    * controls are removed from what is listed and inserted. */
  @volatile var completions: List[String] => List[String] = _ => Nil
  private val commandCompleter: Completer = (_, line, candidates) =>
    val words = line.words.asScala.toList
    if mainPrompt && words.headOption.exists(_.startsWith("/")) then
      completions(words.take(line.wordIndex + 1)).foreach(c => candidates.add(Candidate(Ansi.sanitize(c))))

  /** `readBlock` is reading: Enter continues until an empty line. */
  @volatile var blockMode = false

  /** The long pastes of the current read, which the buffer shows as placeholders. */
  private val pasted = PastedText()
  /** Inline image attachments inserted via clipboard paste or dragged file paths during this read. */
  private val pastedImages = PastedImages()
  /** Number of inline images currently attached to the active prompt read. */
  def pastedImageCount: Int = pastedImages.size
  /** Whether a long paste gets a placeholder: not in a code block, which is there to be
    * read and edited, nor in a secret, whose every character shows as `*`. */
  private var collapsePastes = false
  /** Multi-line input ([[Continuation]]): on Enter, an `EOFError` tells JLine
    * to insert a newline (indented by the open-bracket depth) instead of
    * accepting; everything else is the default word splitting the completer uses. */
  private val continuationParser: Parser = new DefaultParser:
    override def parse(line: String, cursor: Int, context: Parser.ParseContext): ParsedLine =
      if context == Parser.ParseContext.ACCEPT_LINE then
        // The pasted text itself: its brackets, not the placeholder's, say whether the input is complete.
        Continuation
          .pending(pasted.expand(line), blockMode)
          .foreach(depth => throw EOFError(-1, -1, "incomplete", "", depth, null))
      super.parse(line, cursor, context)

  private val popup = CommandPopup()
  /** The slash commands and skills offered under the prompt while typing a `/` command. */
  def commandList: List[Tui.CommandEntry] = popup.commandList
  def commandList_=(value: List[Tui.CommandEntry]): Unit = popup.commandList = value

  /** The main prompt is reading, not an answer, a secret or a block: it lists commands and shows ghost text. */
  private var mainPrompt = false
  /** Reading a secret (`readSecret`): disables `\`+Enter continuation so trailing backslashes stay literal. */
  private var secretMode = false

  private def warnTooManyImages(): Unit =
    reader.printAbove(
      screen.styled(
        s"${screen.g.warn} At most ${Images.MaxImagesPerMessage} images may be attached to one message.",
        Ansi.Yellow,
      )
    )

  /** Insert `images` as inline placeholder chips at the cursor (optionally replacing the pasted
    * text span `[replaceFrom, cursor)`), enforcing [[remainingImageSlots]]. */
  private def insertImages(images: List[ImageInput], replaceFrom: Int = -1): Unit =
    if images.size > remainingImageSlots() then warnTooManyImages()
    else
      val buf = reader.getBuffer
      val chips = images.map(pastedImages.add).mkString(" ")
      if replaceFrom >= 0 then buf.backspace(buf.cursor - replaceFrom)
      val at = buf.cursor
      if at > 0 && !Character.isWhitespace(buf.atChar(at - 1)) then buf.write(" ")
      buf.write(chips)

  /** JLine draws `post` under the buffer; the list is ours when `post` holds
    * `commandRows`, and other users of it (completion lists, history search)
    * keep it while they have it. The list is not drawn into the final display
    * `doCleanup` leaves behind when the read ends. */
  private final class Reader extends LineReaderImpl(terminal, terminal.getName, java.util.HashMap[String, Object]()):
    private val commandRows: java.util.function.Supplier[AttributedString] = () =>
      val (rows, index) = popup.listState(getBuffer.toString, mainPrompt)
      val size = getTerminal.getSize
      CommandPopup.renderCommands(
        rows.map(r => r.usage -> r.help),
        index,
        screen.g.pointer,
        size.getColumns,
        (size.getRows / 2).max(3).min(12),
      )
    override protected def redisplay(flush: Boolean): Unit =
      if post == null || (post eq commandRows) then
        post = if !closing && popup.listState(getBuffer.toString, mainPrompt)._1.nonEmpty then commandRows else null
      super.redisplay(flush)
    override protected def doCleanup(nl: Boolean): Unit =
      closing = true
      try super.doCleanup(nl)
      finally closing = false

    /** A bracketed paste: JLine writes it into the buffer. At the main prompt, dragged or pasted
      * local image paths become numbered image chips; otherwise a long text paste becomes a
      * text placeholder. */
    override def beginPaste(): Boolean =
      val start = buf.cursor
      val read = super.beginPaste()
      if read && collapsePastes && buf.cursor > start then
        val chunk = buf.substring(start, buf.cursor).nn
        val before = buf.substring(0, start).nn.trim
        val imageResult =
          if mainPrompt && !plain && !before.startsWith("/") then onPastedPaths(chunk) else None
        imageResult match
          case Some(Right(images)) if images.nonEmpty =>
            insertImages(images, replaceFrom = start)
          case Some(Left(warning)) =>
            reader.printAbove(screen.styled(s"${screen.g.warn} ${Ansi.sanitize(warning)}", Ansi.Yellow))
          case _ =>
            pasted.collapse(chunk).foreach: placeholder =>
              buf.backspace(buf.cursor - start)
              buf.write(placeholder)
      read

    /** Backspace after a placeholder removes all of it: a part would stand for nothing. */
    override protected def backwardDeleteChar(): Boolean =
      val prefix = buf.substring(0, buf.cursor).nn
      pasted.endingWith(prefix).orElse(pastedImages.endingWith(prefix)) match
        case Some(placeholder) => buf.backspace(placeholder.length); true
        case None => super.backwardDeleteChar()

    /** What the read returns and the history keeps is the pasted text, not its placeholder,
      * which only this read can resolve. The line left on screen keeps the placeholder. */
    override protected def finish(line: String): String = super.finish(pasted.expand(line))

  val reader: LineReaderImpl = Reader()

  private def configureReader(): Unit =
    reader.setHistory(DefaultHistory())
    reader.setHighlighter(ghostHighlighter)
    reader.setCompleter(commandCompleter)
    reader.setParser(continuationParser)
    reader.setVariable(LineReader.HISTORY_FILE, historyPath)
    reader.setVariable(LineReader.INDENTATION, 2)
    reader.option(LineReader.Option.DISABLE_EVENT_EXPANSION, true)
    // Continuation lines: a bar under the prompt, padded (`%P`) to the prompt's
    // width. ASCII, because JLine turns box glyphs in a prompt into DEC
    // line-drawing escapes.
    reader.setVariable(LineReader.SECONDARY_PROMPT_PATTERN, "%P " + screen.styled("| ", Cyan, Bold))

  private def bindInteractiveKeys(keyMap: KeyMap[Binding]): Unit =
    // At the main prompt only: the key map is shared with answers and secrets, where the
    // line this submits would be taken as the answer, the instructions or the key.
    // On the command list the key goes back through it instead, as Tab goes forward.
    val cycle: Widget = () =>
      val buf = reader.getBuffer
      if mainPrompt && buf.length == 0 then
        buf.write(PromptReader.CycleModeLine)
        reader.callWidget(LineReader.ACCEPT_LINE)
      else popup.cycleSelection(buf, mainPrompt, -1)
      true
    reader.getWidgets.put("atc-cycle-mode", cycle)
    // JLine binds Ctrl-O to accept-line-and-down-history, which would send a half-typed
    // request; here it switches the view, as it does during a turn.
    reader.getWidgets.put("atc-toggle-view", (() => { onToggle(); true }): Widget)
    keyMap.bind(Reference("atc-toggle-view"), "\u000f")
    // Ctrl-V (and Alt-V, helpful on Windows Terminal where Ctrl-V pastes text) reads an
    // image from the OS clipboard at the main prompt and inserts an inline placeholder chip.
    val pasteImage: Widget = () =>
      if mainPrompt then
        if remainingImageSlots() <= 0 then warnTooManyImages()
        else
          onPasteImage() match
            case Right(img) => insertImages(List(img))
            case Left(msg) => reader.printAbove(screen.styled(Ansi.sanitize(msg), Ansi.Dim))
      true
    reader.getWidgets.put("atc-paste-image", pasteImage)
    keyMap.bind(Reference("atc-paste-image"), "\u0016", "\u001bv")
    /** What `capability` sends according to the terminfo, when it says, then the usual `fallbacks`. */
    def key(capability: InfoCmp.Capability, fallbacks: String*): List[String] =
      (Option(KeyMap.key(terminal, capability)).toList ++ fallbacks).distinct.filter(_.nonEmpty)
    keyMap.bind(Reference("atc-cycle-mode"), key(InfoCmp.Capability.back_tab, "\u001b[Z")*) // Shift-Tab
    def fallback(previous: Binding | Null): Boolean = previous match
      case r: Reference => reader.callWidget(r.name); true
      case w: Widget => w.apply()
      case _ => true
    /** Bind `keys` to `action`; when it declines, they do what they did before. */
    def intercept(name: String, keys: List[String], previous: Binding | Null)(action: () => Boolean): Unit =
      reader.getWidgets.put(name, (() => action() || fallback(previous)): Widget)
      keyMap.bind(Reference(name), keys*)
    // Tab goes through the command list while it is shown; Tab and → accept
    // the ghost text (when the cursor is at the end and there is some);
    // otherwise they do what they did before.
    def acceptGhost(): Boolean =
      val buf = reader.getBuffer
      ghost(buf.toString) match
        case Some(rest) if buf.cursor == buf.length => buf.write(rest); true
        case _ => false
    intercept("atc-accept-suggestion-tab", List("\t"), keyMap.getBound("\t")): () =>
      popup.cycleSelection(reader.getBuffer, mainPrompt, 1) || acceptGhost()
    intercept(
      "atc-accept-suggestion-right",
      key(InfoCmp.Capability.key_right, "\u001b[C", "\u001bOC"),
      Reference(LineReader.FORWARD_CHAR),
    )(() => acceptGhost())
    // ↑ and ↓ move through the command list while it is shown, and otherwise
    // browse the history as before.
    def arrow(name: String, keys: List[String], delta: Int): Unit =
      val previous = keyMap.getBound(keys.head)
      intercept(name, keys, previous): () =>
        popup.moveSelection(reader.getBuffer, mainPrompt, delta) || {
          fallback(previous)
          popup.markRecalled(reader.getBuffer.toString, mainPrompt)
          true
        }
    arrow("atc-command-up", key(InfoCmp.Capability.key_up, "\u001b[A", "\u001bOA"), -1)
    arrow("atc-command-down", key(InfoCmp.Capability.key_down, "\u001b[B", "\u001bOB"), 1)

  private def bindNewlineKeys(keyMap: KeyMap[Binding]): Unit =
    // Multi-line input by key (the parser handles open brackets, block mode and
    // pastes): Enter on a line ending in `\` turns the backslash into a newline
    // (typed by hand, or how terminals set up to send `\`+Enter for Shift+Enter
    // arrive), and a Shift+Enter / Alt+Enter the terminal reports as such
    // inserts one directly. Bound in every mode: piped input uses it too.
    val newline: Widget = () =>
      if !secretMode then reader.getBuffer.write("\n")
      true
    val enter: Widget = () =>
      val buf = reader.getBuffer
      if !secretMode && buf.cursor > 0 && buf.cursor == buf.length && buf.atChar(buf.length - 1) == '\\' then
        buf.backspace()
        buf.write("\n")
        // VS Code's Shift+Enter (as Claude Code's terminal setup binds it)
        // sends `\`, CR, LF: drop the LF, or it would submit the new empty line.
        if reader.getLastBinding == "\r" && reader.peekCharacter(50) == '\n' then reader.readCharacter()
        true
      else
        popup.fillSelected(buf, mainPrompt, withSpace = false)
        reader.callWidget(LineReader.ACCEPT_LINE)
        true
    reader.getWidgets.put("atc-newline", newline)
    reader.getWidgets.put("atc-enter", enter)
    keyMap.bind(Reference("atc-enter"), "\r", "\n")
    // Shift+Enter as CSI u (kitty, Ghostty, WezTerm, foot, iTerm2 with it
    // on), as xterm's modifyOtherKeys, and Alt/Option+Enter as ESC CR.
    keyMap.bind(Reference("atc-newline"), "\u001b[13;2u", "\u001b[27;2;13~", "\u001b\r")

  private def installLifecycleWidgets(): Unit =
    // Called in raw mode: after `readLine` enters it (and installs its SIGINT
    // handler, which it restores on leaving), and on Enter before it leaves it.
    // In raw mode JLine's Unix terminals turn a Ctrl-C byte into both SIGINT and
    // a key, and each ends a read: one would end the read after it, leaving an
    // empty prompt line. Only the key remains, as on Windows, where it is the only one.
    reader.getWidgets.put(
      LineReader.CALLBACK_INIT,
      (() =>
        terminal.handle(Terminal.Signal.INT, _ => ())
        if alerts.focusSupported then alerts.reportFocus(true)
        true
      ): Widget,
    )
    // Ctrl-L: JLine clears the window and redraws the footer, which VS Code shows twice unless
    // the footer's scroll region is lifted first (see `Screen.beforeClear`).
    if !plain then
      Option(reader.getWidgets.get(LineReader.CLEAR_SCREEN)).foreach: clear =>
        reader.getWidgets.put(
          LineReader.CLEAR_SCREEN,
          (() =>
            screen.resized()
            terminal.writer().write(screen.beforeClear)
            clear.apply()
          ): Widget,
        )
    if alerts.focusSupported then
      reader.getWidgets.put(LineReader.FOCUS_IN, (() => { alerts.focusChanged(true); true }): Widget)
      reader.getWidgets.put(LineReader.FOCUS_OUT, (() => { alerts.focusChanged(false); true }): Widget)
      reader.getWidgets.put(LineReader.CALLBACK_FINISH, (() => { alerts.reportFocus(false); true }): Widget)
    reader.getWidgets.put("atc-run", (() => { action(); true }): Widget)

  locally:
    configureReader()
    val keyMap = reader.getKeyMaps.get(LineReader.MAIN)
    if keyMap != null then
      if !plain then bindInteractiveKeys(keyMap)
      bindNewlineKeys(keyMap)
    installLifecycleWidgets()

  /** Read a line with `typed` already in the buffer (the turn's type-ahead). */
  def read(prompt: String, typed: String): String = read(prompt, typed, commands = !blockMode)

  private def read(prompt: String, typed: String, commands: Boolean): String =
    ghostHighlighter.seen = typed
    mainPrompt = commands && !plain
    pasted.clear()
    pastedImages.clear()
    popup.reset()
    collapsePastes = !blockMode
    try reader.readLine(prompt, null: String | Null, null: MaskingCallback | Null, typed)
    finally
      mainPrompt = false
      collapsePastes = false
      alerts.reportFocus(false) // Ctrl-C and Ctrl-D leave without `callback-finish`

  /** Read a typed answer, kept out of the prompt history; `None` when it is empty or cancelled. */
  def readAnswer(prompt: String): Option[String] =
    withoutHistory(PromptReader.answerOf(read(prompt, "", commands = false)))

  /** Read a secret: echoed as `*` and kept out of the history. */
  def readSecret(prompt: String): Option[String] =
    ghostHighlighter.seen = ""
    mainPrompt = false
    collapsePastes = false
    secretMode = true
    pasted.clear()
    pastedImages.clear()
    popup.reset()
    try withoutHistory(PromptReader.answerOf(reader.readLine(prompt, Character.valueOf('*'))))
    finally
      secretMode = false
      alerts.reportFocus(false)

  private def withoutHistory[T](body: => T): T =
    // JLine's DISABLE_HISTORY only suppresses History.add(); Up/Down/Ctrl-R still browse the
    // attached history unless we swap in an empty throwaway history for the duration of the read.
    val saved = reader.getHistory
    reader.setHistory(DefaultHistory())
    reader.setVariable(LineReader.DISABLE_HISTORY, true)
    try body
    finally
      reader.setVariable(LineReader.DISABLE_HISTORY, false)
      reader.setHistory(saved)

  /** Run `body` under the reader's lock while it reads, where JLine's own redisplay cannot
    * interleave with it; false, without running it, when it is not reading. */
  def whileReading(body: => Unit): Boolean = actionLock.withLock:
    action = () => body
    try
      reader.callWidget("atc-run")
      true
    catch case _: IllegalStateException => false
    finally action = () => ()

  /** Whether JLine is currently inside a read call. */
  def isReading: Boolean = reader.isReading

  /** Whether the user has text at the prompt (read from another thread: a hint, not a lock). */
  def typing: Boolean = reader.isReading && reader.getBuffer.length > 0

  /** `line` with the text its paste placeholders stand for, as a read that ended returns it. */
  def expandPastes(line: String): String = pasted.expand(line)

  /** Extract surviving inline image attachments from a finished read line. */
  def extractPastedImages(line: String): (String, List[ImageInput]) = pastedImages.extract(line)

  /** Write `line` above the prompt while it reads, keeping the user's input; false when it is not reading. */
  def printAbove(line: String): Boolean = whileReading(reader.printAbove(line))

  /** Redraw the prompt (new ghost text), under the reader's lock and only while it is reading. */
  def redisplay(): Unit =
    try reader.callWidget(LineReader.REDISPLAY)
    catch case _: IllegalStateException => ()

  def saveHistory(): Unit =
    try reader.getHistory.save()
    catch case NonFatal(_) => ()

private[ui] object PromptReader:
  /** The line `readLine` returns when the user presses Shift-Tab on an empty
    * prompt: the app treats it as the `/mode next` command (cycle the sandbox mode). */
  val CycleModeLine: String = SlashCommand.Mode.name + " next"

  /** How a placeholder for pasted text is drawn, to tell it from text that was typed. */
  private val PlaceholderStyle = AttributedStyle.DEFAULT.foreground(AttributedStyle.CYAN).nn

  /** What `read` returns, trimmed; `None` when it is empty or cancelled. A cancelled read's
    * interrupt is consumed, so another prompt can read. */
  private[ui] def answerOf(read: => String): Option[String] =
    try Some(read).map(_.trim).filter(_.nonEmpty)
    catch
      case _: UserInterruptException =>
        Thread.interrupted()
        None
      case _: EndOfFileException => None
