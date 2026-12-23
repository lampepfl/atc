package atc.ui

import atc.{Debug, ProcessEnvironment, TextFiles}
import atc.agent.{AgentMessages, AgentUI, ContextManager, ScalaToolRunner, TurnOutcome}
import atc.concurrent.Locks.{withInterruptibleLock, withLock}
import atc.concurrent.StateRef
import atc.host.FileChange
import atc.lib.Todo
import atc.llm.{ImageInput, Images, Msg, TokenUsage}
import atc.perms.*
import atc.platform.OwnerOnlyFiles
import atc.sandbox.ExecutionResult
import atc.skills.SkillWritePreview

import org.jline.reader.{EndOfFileException, UserInterruptException}
import org.jline.terminal.{Terminal, TerminalBuilder}
import org.jline.terminal.impl.DumbTerminal

import java.io.{InputStream, OutputStream, PrintStream}
import java.nio.charset.{Charset, StandardCharsets}
import java.nio.file.Path
import java.util.Locale
import java.util.concurrent.CompletableFuture
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

import Ansi.{Blue, Bold, Cyan, Dim, Green, Red, Yellow}

/** JLine terminal interface for input, streaming responses, tool output and menus.
  * Ctrl-O toggles expanded output; non-interactive terminals print all output.
  * The views it composes ([[StatusLine]], [[ThinkingView]], [[ToolBlock]], [[Dialogs]],
  * [[TodoView]], [[ProcessLog]]) write through one [[Screen]], whose lock serializes
  * TUI rendering. See `doc/development.md` for the layout and keyboard controls. */
final class Tui private (
  historyFile: Path,
  private val terminal: Terminal,
  answerStream: Option[PrintStream],
  enterDelayNanos: Long,
  /** Probes the terminal for inline image support (kitty graphics), once, before input is read. */
  detectGraphics: Terminal => Option[KittyGraphics.CellSize],
) extends AgentUI:
  def this(historyFile: Path, nonInteractive: Boolean = false) = this(
    historyFile,
    Tui.openTerminal(nonInteractive),
    Option.when(nonInteractive)(PrintStream(System.out, true, StandardCharsets.UTF_8)),
    ListMenu.EnterDelayNanos,
    if nonInteractive then _ => None else KittyGraphics.detect,
  )

  private val historyPath = OwnerOnlyFiles.secureHistoryFile(historyFile)
  Debug.log(
    s"terminal: ${terminal.getClass.getSimpleName} type=${terminal.getType} size=${terminal.getSize} encoding=${terminal.encoding()}"
  )
  /** Not a real terminal (piped / `-p` in a script): no spinner, no cursor tricks, no menus, nothing folded. */
  private val plain: Boolean = terminal.getType == Terminal.TYPE_DUMB || terminal.getType == Terminal.TYPE_DUMB_COLOR
  private val screen =
    Screen(
      terminal,
      plain,
      Tui.glyphs(terminal.encoding(), ProcessEnvironment.contains("ATC_ASCII")),
      // A scripted run's terminal is its standard error; the answer alone goes to standard output.
      answerStream,
    )
  import screen.{Indent, blankLine, ensureNewline, frame, g, styled, width, write, writeGuttered}

  /** The terminal's cell size when it draws inline images; colorless output has no Markdown to draw them in. */
  private val graphics: Option[KittyGraphics.CellSize] =
    if plain || screen.colors <= 0 then None else detectGraphics(terminal)
  Debug.log(s"terminal: inline images ${graphics.fold("off")(c => s"on (cell ${c.width}x${c.height} px)")}")
  /** Images the agent registered this turn (`showImages`) for its reply's `![alt](key)` lines. */
  private val replyImages = StateRef(Map.empty[String, ImageInput])

  private val alerts = Alerts(terminal, plain, text => screen.frame(screen.writeStyle(text)))
  private val prompt = PromptReader(screen, historyPath, alerts)

  /** Notifies the user when a turn ends or a question waits (config `notifications`). */
  def notifier: Notifier = alerts.notifier
  def notifier_=(value: Notifier): Unit = alerts.notifier = value

  /** Tab completion for slash commands (see [[PromptReader.completions]]). */
  def completions: List[String] => List[String] = prompt.completions
  def completions_=(value: List[String] => List[String]): Unit = prompt.completions = value

  /** The commands listed under a prompt holding a partial command (see [[PromptReader.commandList]]). */
  def commandList: List[Tui.CommandEntry] = prompt.commandList
  def commandList_=(value: List[Tui.CommandEntry]): Unit = prompt.commandList = value

  /** Ctrl-V at the main prompt: read an image from the OS clipboard. */
  def onPasteImage: () => Either[String, ImageInput] = prompt.onPasteImage
  def onPasteImage_=(value: () => Either[String, ImageInput]): Unit = prompt.onPasteImage = value

  /** Bracketed paste at the main prompt: detect dragged/pasted local image file paths. */
  def onPastedPaths: String => Option[Either[String, List[ImageInput]]] = prompt.onPastedPaths
  def onPastedPaths_=(value: String => Option[Either[String, List[ImageInput]]]): Unit = prompt.onPastedPaths = value

  /** Inline images currently attached in the active prompt read. */
  private[atc] def pastedImageCount: Int = prompt.pastedImageCount

  /** Shared remaining image capacity (staged + inline) for prompt image attachment. */
  private[atc] def remainingImageSlots: () => Int = prompt.remainingImageSlots
  private[atc] def remainingImageSlots_=(value: () => Int): Unit = prompt.remainingImageSlots = value

  // ── state ─────────────────────────────────────────────────────────

  /** Set by Ctrl-C during a turn; `beginTurn` clears it. */
  private val interrupted = AtomicBoolean(false)
  @volatile private var busy = false
  private val closed = AtomicBoolean(false)
  /** Whether an assistant prose block is open (bullet already printed), and its optional Markdown stream. */
  private var proseOpen = false
  private var markdown: Option[MarkdownStream] = None
  private var popupDepth = 0
  /** Ctrl-O: show thinking in full and never fold output. Sticks for the session. */
  @volatile private var expanded = false

  private val thinking = ThinkingView(screen, () => expanded, () => beginBlock())
  private val tool = ToolBlock(screen, () => expanded)
  private val todoView = TodoView(screen)

  /** Extra action on Ctrl-C during a turn (e.g. interrupt the REPL evaluation). */
  @volatile var onInterrupt: () => Unit = () => ()
  /** A correction the user sent during a turn. */
  @volatile var onSubmit: String => Unit = _ => ()
  /** How many corrections wait for the next tool boundary; the footer shows the count. */
  @volatile var queuedInputs: () => Int = () => 0

  private def updateDraft(text: String): Unit = frame:
    if busy then
      statusLine.draft = text
      statusLine.refresh()

  private val keys = KeyReader(
    terminal,
    plain,
    alerts,
    onToggle = () => toggleExpanded(),
    onSubmit = text => onSubmit(text),
    onDraft = updateDraft,
    emit = Some(text => frame(screen.writeStyle(text))),
    onTick = () =>
      frame:
        if busy then
          thinking.flushPending()
          tool.flushPending()
          statusLine.refresh(),
  )
  private val statusLine =
    StatusLine(
      screen,
      () => busy,
      () => popupDepth > 0,
      () => queuedInputs(),
      if plain then None else TmuxWindow.current(ProcessEnvironment.get),
    )
  private val dialogs = Dialogs(screen, alerts, statusLine, prompt, enterDelayNanos)
  private val processLog =
    ProcessLog(screen, prompt, tool, () => busy, () => popupDepth > 0, () => closed.get(), renderedLine)

  def fileChanged(change: FileChange): Unit = screen.withLock(tool.fileChanged(change))

  /** Clear the window and its scrollback (`/new`): what follows starts at the top,
    * above a footer drawn again. A plain terminal has nothing to clear. */
  def clearScreen(): Unit = if !plain then
    frame:
      screen.clear()
      statusLine.redraw()

  def clearOutputHistory(): Unit = screen.withLock(tool.history.clear())

  /** The results kept for `/output`. */
  def outputHistory: ToolHistory = tool.history

  /** `/output`: a row per retained result. */
  def listOutput(): Unit = frame:
    ensureNewline()
    tool.writeIndex()

  /** `/output <id> [line]`: `entry` from line `from` on, a page at a time. */
  def showOutput(entry: ToolHistory.Entry, from: Int): Unit = frame:
    ensureNewline()
    val lines = tool.writeRetained(entry, from)
    if from > lines then error(s"Tool ${entry.id} has ${Format.plural(lines, "line")} of retained output.")

  def setContext(mode: String, model: String, directory: String): Unit = screen.withLock:
    statusLine.setContext(mode, model, directory)
    alerts.title = statusLine.currentDirectoryTitle

  /** Update the context usage indicator shown in the footer between turns. */
  def setContextUsage(tokens: Long, window: Option[Int]): Unit = frame:
    statusLine.contextUsage = Option.when(tokens > 0)(tokens -> window)
    statusLine.refresh()

  /** Whether atc names the terminal tab, and the tmux window (config `terminalTitle`). */
  def terminalTitle: Boolean = statusLine.terminalTitle
  def terminalTitle_=(on: Boolean): Unit = statusLine.terminalTitle = on

  /** `/title` and the agent's `setTitle`: name the terminal tab `name` until the session ends,
    * or give it its own name back (empty). The name in use, on one line; `None` when this
    * terminal's tab is not named. */
  def nameTab(name: String): Option[String] = statusLine.nameTab(name)
  private[atc] def customTitle: Option[String] = statusLine.customTitle

  override def inputAccepted(text: String): Unit = frame:
    beginBlock()
    write(styled(s"${g.arrow} applying update: ${Ansi.sanitize(text)}", Cyan) + "\n")
    statusLine.refresh()

  override def monitorMessage(text: String): Unit = frame:
    beginBlock()
    val shown =
      if text.length <= Tui.MonitorShownChars then text else TextFiles.takeChars(text, Tui.MonitorShownChars) + " …"
    write(styled(s"${g.arrow} ${Ansi.sanitize(shown)}", Cyan) + "\n")
    statusLine.refresh()

  // ── turns ─────────────────────────────────────────────────────────

  /** Whether an exhausted tool budget asks the human to continue (off for `-p` runs). */
  @volatile var askToContinue: Boolean = true

  override def confirmMoreToolCalls(used: Int, budget: Int): Boolean =
    if !askToContinue then false
    else
      val reached = s"Tool limit reached after ${Format.plural(used, "call")}."
      val question = s"$reached Allow ${Format.plural(budget, "more call")}?"
      popupBlock("question", question):
        alerts.alert(s"$reached Continue?")
        statusLine.withOperation("waiting for confirmation")(dialogs.confirm(question))

  private def interruptTurn(): Unit =
    alerts.touch()
    if busy then
      interrupted.set(true)
      onInterrupt()

  private def resized(): Unit = frame:
    screen.resized()
    redrawSized()

  /** JLine's line reader takes the terminal's resize signal while it reads, so a size
    * changed meanwhile is caught up with when a prompt or pop-up returns. */
  private def catchUpOnResize(): Unit = if screen.resized() then frame(redrawSized())

  /** Redraw what depends on the terminal's size. */
  private def redrawSized(): Unit =
    statusLine.refresh()
    thinking.resize()
    tool.resize()

  def beginTurn(): Unit =
    replyImages.set(Map.empty)
    frame:
      interrupted.set(false)
      alerts.beginTurn()
      busy = true
      statusLine.beginTurn()
    keys.start()

  /** End the turn: close open blocks, say what the turn cost (`stats`) and
    * leave one blank line before the next prompt. */
  def endTurn(stats: Option[Tui.TurnStats] = None): Unit =
    frame:
      endText()
      busy = false
      statusLine.operation = stats.fold("ready")(_.outcome.label)
      tool.endTurn()
      todoView.flush()
      processLog.flush()
      stats.foreach: s =>
        statusLine.contextUsage = Option.when(s.context > 0)(s.context -> s.window)
        blankLine()
        val calls = Format.plural(s.toolCalls, "tool call")
        val context = Format.contextUsage(s.context, s.window)
        val summary =
          s"${g.bullet} ${s.outcome.label} in ${Format.duration(s.seconds)} ${g.dot} $calls ${g.dot} ${Format.count(s.tokens)} tokens ${g.dot} $context"
        val lines = if plain then List(summary) else TextLayout.wrap(summary, width - Indent.length - 1)
        lines.zipWithIndex.foreach: (line, index) =>
          write((if index == 0 then "" else Indent) + styled(line, Dim) + "\n")
      blankLine()
      statusLine.turnEnded(stats.map(s => s.outcome -> alerts.turnText(s)))
      statusLine.refresh()
    keys.stop() // outside the lock: the key thread may be waiting for it
    stats.foreach(alerts.turnEnded)

  def isInterrupted: Boolean = interrupted.get()

  /** Start a new block: blank line before it, and no prose/thinking block is open any more. */
  private def beginBlock(): Unit =
    endText()
    blankLine()

  // ── plain lines (banner, slash commands, notices) ─────────────────

  private def renderedLine(s: String): Unit = frame:
    screen.stopSpinner()
    thinking.detach() // a notice must not collide with a live thinking window
    tool.endOutput() // a running block's live region stays above the line
    ensureNewline()
    val lines = if plain then s.split("\n", -1).toList else TextLayout.wrap(s, width - 1)
    lines.foreach(line => write(line + "\n"))

  /** A plain line supplied by the application. Config values, policy summaries
    * and paths may be repository-controlled, so terminal controls never pass. */
  def println(s: String = ""): Unit = renderedLine(Ansi.sanitize(s))

  /** Print Scala source (such as `/interface`) with syntax highlighting when the
    * terminal supports color; sanitizes input before highlighting. */
  def showScala(code: String): Unit =
    val clean = Ansi.sanitize(code.stripTrailing)
    val lines = if screen.colors > 0 then Highlight.scala(clean) else clean.split("\n", -1).toList
    renderedLine(lines.mkString("\n"))

  /** Draw the saved transcript without starting a turn, replaying tools or triggering notifications. */
  private[atc] def showHistory(history: List[Msg]): Unit = frame:
    if history.nonEmpty || customTitle.nonEmpty then
      beginBlock()
      info("Saved conversation" + customTitle.fold("")(title => s" ${g.dot} $title"))
    val messages = history.iterator.buffered
    while messages.hasNext do
      messages.next() match
        case Msg.User(text, images) =>
          val input = ImageInput.withPlaceholders(AgentMessages.displayedInput(text), images)
          beginBlock()
          Ansi.sanitize(input).linesIterator.zipWithIndex.foreach: (line, index) =>
            write(styled(if index == 0 then "> " else "| ", Cyan, Bold) + line + "\n")
        case _: Msg.Continuation => () // internal provider prompt
        case Msg.Monitor(text) => monitorMessage(text)
        case Msg.Assistant(text, calls, _) =>
          val clean = Ansi.sanitize(text).dropWhile(_ == '\n')
          if clean.nonEmpty then
            beginProse() match
              case Some(md) =>
                clean.linesWithSeparators.foreach(line => writeGuttered(md.push(line), Indent))
                writeGuttered(md.finish(), Indent)
              case None => writeGuttered(clean, Indent)
            ensureNewline()
          if calls.nonEmpty then
            // IDs need only be unique within one batch. The session reader validates the pairing.
            val results = messages.headOption.collect:
              case Msg.ToolResults(items) => items.map(r => r.callId -> r).toMap
            for
              call <- calls
              result <- results.flatMap(_.get(call.id))
            do
              val (code, texts) = ScalaToolRunner.displayInput(call)
              val output = ImageInput.withPlaceholders(result.output, result.images)
              beginBlock()
              tool.showSaved(code, Notifier.clean(call.name), texts, ExecutionResult(!result.isError, output))
        case _: Msg.ToolResults => () // displayed beside their calls
    blankLine()

  /** Print an indented line whose added and removed spans are colored green and red;
    * their `+ ` / `- ` prefixes stay visible on terminals without color. */
  def diffLine(spans: List[Tui.DiffSpan]): Unit =
    renderedLine(Tui.formatDiffLine(spans, (text, code) => styled(text, code)))

  override def info(s: String): Unit = renderedLine(styled(Ansi.sanitize(s), Dim))
  /** One dim line of context, set apart from what came before. */
  def preview(s: String): Unit = frame:
    blankLine()
    info(screen.fit(Ansi.sanitize(s), 0))
  def success(s: String): Unit = frame:
    renderedLine(styled(Ansi.sanitize(s), Green))
    blankLine()
  def warn(s: String): Unit = renderedLine(styled(s"${g.warn} ${Ansi.sanitize(s)}", Yellow))
  def error(s: String): Unit =
    if busy then alerts.turnError(s)
    renderedLine(styled(s"${g.cross} ${Ansi.sanitize(s)}", Red))

  def showHelpSections(sections: List[(String, List[(String, String)])]): Unit = frame:
    sections.filter(_._2.nonEmpty).zipWithIndex.foreach:
      case ((heading, rows), idx) =>
        if idx > 0 then blankLine()
        println(s"$heading:")
        val fields =
          rows.map((command, description) => styled(Ansi.sanitize(command), Cyan) -> Ansi.sanitize(description))
        TextLayout.fields(fields, width).foreach(renderedLine)
    val rightKey = if g == Glyphs.ascii then "Right" else "→"
    val shortcuts = List(
      "Shift-Tab" -> "Cycle sandbox mode (or move backward in completions)",
      "Shift-Enter / Alt-Enter / \\ + Enter" -> "Insert a newline without sending",
      s"Tab / $rightKey" -> "Complete a command or accept a suggestion",
      "1..9" -> "Pick a menu item directly (in short single-choice popups)",
      "Ctrl-O" -> "Toggle expanded tool output and reasoning",
      "Ctrl-V" -> "Paste an image from the clipboard (or drag-and-drop image files)",
      "Ctrl-C" -> "Interrupt the current turn, or clear the prompt",
      "Ctrl-U / Ctrl-W / Esc" -> "Clear draft or delete a word while steering mid-turn",
      "Ctrl-L" -> "Clear the screen",
      "Ctrl-D" -> "Quit on an empty prompt",
    )
    blankLine()
    println("Shortcuts:")
    val shortcutFields = shortcuts.map((keys, description) => styled(keys, Cyan) -> description)
    TextLayout.fields(shortcutFields, width).foreach(renderedLine)

  /** The startup banner: ATC tower emblem, title, aligned metadata rows and key hints. */
  def banner(
    title: String,
    version: String,
    subtitle: String,
    rows: List[Tui.BannerRow],
    hints: List[(String, String)],
  ): Unit = frame:
    screen.stopSpinner()
    blankLine()
    Banner.render(screen, title, version, subtitle, rows, hints).foreach(line => write(line + "\n"))

  /** Structured `/cost` display: context usage gauge, session tokens, and per-purpose breakdown. */
  def showCost(
    modelRef: String,
    byPurpose: List[(String, TokenUsage)],
    toolCalls: Int,
    breakdown: ContextManager.ContextBreakdown,
    autoCompactThreshold: Double,
  ): Unit = frame:
    screen.stopSpinner()
    thinking.detach()
    tool.endOutput()
    blankLine()
    StatusViews.renderCost(screen, modelRef, byPurpose, toolCalls, breakdown, autoCompactThreshold)
      .foreach(line => write(line + "\n"))

  /** Structured `/perms` display: sandbox mode, session grants, file/command/host/env rules. */
  def showPermissions(
    mode: Mode,
    snapshot: Policy.Snapshot,
    grants: List[SessionGrant],
    approveAll: Boolean = false,
  ): Unit = frame:
    screen.stopSpinner()
    thinking.detach()
    tool.endOutput()
    blankLine()
    StatusViews.renderPermissions(screen, mode, snapshot, grants, approveAll)
      .foreach(line => write(line + "\n"))

  // ── model output: reasoning and prose ─────────────────────────────

  def thinkingDelta(text: String): Unit = frame:
    statusLine.setOperation("reasoning", text)
    thinking.delta(Ansi.sanitize(text))

  /** Live and saved replies use the same bullet, Markdown styles, highlighting and wrapping. */
  private def beginProse(): Option[MarkdownStream] =
    beginBlock()
    write(styled(g.bullet, Bold) + " ")
    Option.when(screen.colors > 0):
      MarkdownStream(
        MarkdownStream.Glyphs(g.bullet2, g.quote, g.rule, styled(g.bar, Blue) + " ", g.bar, g.junction),
        Highlight.scalaTail,
        () => width - Indent.length - 1,
        graphics.map(cell => (_, key) => replyImages.get.get(key).flatMap(drawImage(_, cell))),
      )

  /** Register images for the reply's `![alt](key)` lines; whether they can be drawn inline. */
  def shareImages(images: Map[String, ImageInput]): Boolean =
    graphics.isDefined && { replyImages.update(_ ++ images); true }

  /** Draw `img` inside the prose gutter, at its natural size up to the width and most of the height. */
  private def drawImage(img: ImageInput, cell: KittyGraphics.CellSize): Option[String] =
    val maxRows = (screen.height - 6).min(Tui.MaxImageRows)
    val maxColumns = width - Indent.length - 1
    if img.width <= 0 || img.height <= 0 || maxRows < 2 || maxColumns < 4 then None
    else
      Images.pngBytes(img).map: png =>
        val (columns, rows) = KittyGraphics.cells(img.width, img.height, cell, maxColumns, maxRows)
        KittyGraphics.draw(png, Indent.length, columns, rows)

  def assistantDelta(text: String): Unit = frame:
    statusLine.setOperation("responding", text)
    screen.stopSpinner()
    val clean = Ansi.sanitize(text) // model text: no terminal control may reach the screen
    if proseOpen then
      alerts.proseDelta(clean, newBlock = false)
      writeGuttered(markdown.fold(clean)(_.push(clean)), Indent, isAnswer = true)
    else
      val t = clean.dropWhile(_ == '\n')
      if t.nonEmpty then
        alerts.proseDelta(t, newBlock = true)
        markdown = beginProse()
        proseOpen = true
        writeGuttered(markdown.fold(t)(_.push(t)), Indent, isAnswer = true)

  /** Stop the spinner and end the reasoning and prose blocks; the Markdown renderer
    * writes what it still holds. */
  private def endText(): Unit =
    screen.stopSpinner()
    thinking.end()
    if proseOpen then
      markdown.foreach(md => writeGuttered(md.finish(), Indent, isAnswer = true))
      // The answer's own line end, so that its blocks stay on lines of their own where the
      // answer is written apart from the rest.
      if !screen.atLineStart then screen.writeAnswer("\n")
      proseOpen = false
      markdown = None

  /** Out-of-band note during streaming ("web search"): a spinner until the
    * next text; empty = paragraph break within the same prose block. */
  def assistantNote(text: String): Unit = frame:
    screen.stopSpinner()
    thinking.end()
    if text.isEmpty then
      if proseOpen then writeGuttered(markdown.fold("\n")(_.push("\n")), Indent, isAnswer = true)
      else ensureNewline()
    else
      statusLine.endStream()
      ensureNewline()
      status(text)

  def assistantEnd(): Unit = frame:
    statusLine.endStream()
    endText()
    ensureNewline()

  /** Show progress ("model is thinking"); ends the current prose block. */
  def status(text: String): Unit = frame:
    statusLine.setOperation(text)
    endText()
    ensureNewline()
    if plain then write(styled(s"~ ${Ansi.sanitize(text)}...", Dim) + "\n")
    else if !statusLine.shown then screen.spin("", Ansi.sanitize(text))

  // ── tool blocks ───────────────────────────────────────────────────

  def toolStart(code: String, texts: List[(String, String)]): Unit =
    toolStart(code, "run_scala", texts, inlineOutput = false)

  /** Open a code block titled `title`: the agent's `run_scala`, or the user's own `/run`. */
  def toolStart(code: String, title: String, inlineOutput: Boolean = false): Unit =
    toolStart(code, title, Nil, inlineOutput)

  private def toolStart(code: String, title: String, texts: List[(String, String)], inlineOutput: Boolean): Unit =
    frame:
      statusLine.setOperation("running Scala")
      beginBlock()
      tool.start(code, title, texts, inlineOutput)
      processLog.flush()
      if !plain && !statusLine.shown then screen.spin(Indent, "running")

  /** Live output of the agent's `println` (see `HostOutput.print`); `userText` differs
    * from `agentText` for classified content. */
  def agentPrint(agentText: String, userText: String): Unit = frame(tool.print(agentText, userText))

  /** A command the agent runs (`exec`) is taking a while: name it, then show
    * what it writes as it comes (`commandOutput`), in the same output section
    * as the prints. */
  def commandRunning(commandLine: String): Unit = frame:
    statusLine.setOperation(s"running $commandLine")
    tool.emit(styled(s"$$ ${Ansi.sanitize(commandLine)}", Cyan) + "\n")

  def commandOutput(text: String): Unit = frame(tool.commandOutput(text))

  /** Process notifications wait while a menu is open, and during a turn until a tool
    * block opens or the turn ends: written into streaming prose they would break its
    * lines. A tool block shows them in its output, and the prompt keeps its input. */
  def processEvent(text: String): Unit = processLog.enqueue(text)

  def toolEnd(r: ExecutionResult, millis: Long): Unit = frame:
    statusLine.setOperation(if r.success then "tool completed" else "tool failed")
    tool.end(r, millis)
    todoView.flush()

  /** Ctrl-O: switch between the compact and the expanded view. */
  private def toggleExpanded(): Unit = frame:
    expanded = !expanded
    statusLine.expandedView = expanded
    // Take down what is live, say what happened, then re-render it in the new view.
    val wasThinking = thinking.active
    thinking.detach()
    tool.detach()
    info(viewNote)
    if wasThinking then thinking.render() // the whole reasoning (expanded) or a window over it (compact)
    tool.reattach()
    statusLine.refresh()

  private def viewNote: String =
    if expanded then "expanded view (Ctrl-O to collapse)" else "compact view (Ctrl-O to expand)"

  /** Ctrl-O while a prompt reads: nothing is live, so the view changes for what comes next,
    * and the note goes above the line being typed. */
  prompt.onToggle = () =>
    val note = frame:
      expanded = !expanded
      statusLine.expandedView = expanded
      statusLine.refresh()
      styled(viewNote, Dim)
    prompt.printAbove(note)
    ()

  // ── pop-ups: permission requests and questions from the agent ─────

  /** Whether pop-up menus can be drawn (a real terminal). */
  def menusAvailable: Boolean = !plain

  /** Pop-ups from different threads (`parallel` tasks asking or requesting permission)
    * take turns; a waiter that is interrupted meanwhile never shows its pop-up. */
  private val popupLock = ReentrantLock()

  /** A pop-up is a block of its own: a pending TODO panel is drawn first, then
    * `body` (which reads the terminal), then the blank line that ends the block.
    * During a turn the program status is `blocked` on `kind` (`permission`,
    * `question` or `auth`), with `message` saying what the pop-up asks. */
  private def popupBlock[T](kind: String, message: String)(body: => T): T =
    popupLock.withInterruptibleLock:
      keys.withPaused:
        val outer = statusLine.waitingFor
        frame:
          popupDepth += 1
          statusLine.waitingFor = (kind, message)
          statusLine.refreshTitle()
          tool.endOutput()
          tool.hold()
          todoView.flush()
          beginBlock()
        try body
        finally frame:
            catchUpOnResize()
            alerts.touch()
            blankLine()
            popupDepth -= 1
            statusLine.waitingFor = outer
            statusLine.refreshTitle()
            if popupDepth == 0 then
              tool.release()
              processLog.flush()

  /** A single-choice pop-up for a slash command (`/model`, `/classifiedmodel`).
    * `None` when there is no terminal for menus, no options, or the user
    * left it with Esc, Ctrl-C or Ctrl-D. */
  def choose(title: String, options: List[String]): Option[String] = choose(title, options, 0)

  /** As [[choose]], the menu opening on the option at `initial` (the value in use). */
  def choose(title: String, options: List[String], initial: Int): Option[String] =
    chooseIndex(title, options, initial).flatMap(options.lift)

  /** Choose one action, optionally ticking the checkbox below the actions. */
  def chooseWithToggle(title: String, options: List[String], toggle: String): Option[(String, Boolean)] =
    if plain || options.isEmpty then None
    else popupBlock("question", title)(dialogs.menuWithToggle(title, options, toggle))

  /** A sub-menu: `options` and a last Back row. The chosen index; `None` for Back,
    * Esc or no menus, which return to the menu that opened it. */
  def chooseOrBack(title: String, options: List[String], initial: Int = 0): Option[Int] =
    chooseIndex(title, options :+ Menus.BackLabel, initial).filter(_ < options.size)

  /** A menu the user comes back to after each choice: `entries`, labels with what
    * choosing them does, are built again every time, and the last row, Done, or
    * Esc leaves it. It comes back with the cursor on the row last chosen (clamped when
    * entries shrink). When `exitWhenEmpty` is true, an empty entry list closes the menu.
    * Without menus it does nothing: see [[menusAvailable]]. */
  def menuLoop(title: String, exitWhenEmpty: Boolean = false)(entries: () => List[(String, () => Unit)]): Unit =
    var open = true
    var last = 0
    while open do
      val current = entries()
      if exitWhenEmpty && current.isEmpty then open = false
      else
        val initial = if current.isEmpty then 0 else math.min(last, current.size - 1)
        chooseIndex(title, current.map(_._1) :+ Menus.DoneLabel, initial)
          .flatMap(i => current.lift(i).map(i -> _)) match
          case Some((i, (_, act))) =>
            last = i
            act()
          case None => open = false

  def chooseIndex(title: String, options: List[String], initial: Int = 0): Option[Int] =
    if plain || options.isEmpty then None
    else
      popupBlock("question", title):
        dialogs.menuIndex(title, options, escape = "back", initial)

  /** A multi-choice pop-up with the `checked` options ticked at first: the
    * indices ticked when confirmed, `None` when left with Esc or without menus. */
  def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]] =
    if plain || options.isEmpty then None
    else
      val ticked = popupBlock("question", title):
        dialogs.checkboxIndices(title, options, checked, escape = "back")
      ticked.map(_.toSet)

  // The operation is set inside the pop-up, under its lock: pop-ups that `parallel` tasks
  // open take turns, and each restores the operation it found when its turn came.
  def askPermission(req: PermissionRequest, saveTarget: Option[String] = None): Decision =
    val summary = s"${req.title} (${req.details.mkString(", ")})"
    popupBlock("permission", summary):
      alerts.alert(s"Permission needed: $summary")
      statusLine.withOperation("waiting for permission")(dialogs.permission(req, saveTarget))

  /** Ask the user to approve creating or updating a project skill, with full content/diff preview. */
  def confirmSkill(preview: SkillWritePreview): Decision =
    val verb = if preview.isUpdate then "Update" else "Create"
    val summary = s"$verb project skill /${preview.name} (${preview.displayDir})"
    popupBlock("permission", summary):
      alerts.alert(s"Skill approval needed: $summary")
      statusLine.withOperation("waiting for skill approval")(dialogs.confirmSkill(preview))

  /** A yes/no question from the app itself (see [[Dialogs.confirm]]). */
  def confirm(question: String): Boolean = popupBlock("question", question)(dialogs.confirm(question))

  /** Ask for a secret such as an API key (see [[Dialogs.secret]]). */
  def askSecret(question: String): Option[String] = popupBlock("auth", question)(dialogs.secret(question))

  /** Ask for a secret while automatically returning `None` if `done` completes in the background
    * (e.g., a browser OAuth callback arriving while offering manual callback URL paste). */
  def askSecretOrWait(question: String, done: CompletableFuture[?]): Option[String] =
    if done.isDone then None
    else
      popupBlock("auth", question):
        val lock = ReentrantLock()
        var active: Thread | Null = Thread.currentThread
        val hook = done.whenComplete: (_, _) =>
          lock.withLock:
            val t = active
            if t != null then t.interrupt()
        try
          if done.isDone then None
          else dialogs.secret(question)
        finally
          lock.withLock:
            active = null
          hook.cancel(false)
          Thread.interrupted()
          ()

  /** Ask for a line of text in setup (see [[Dialogs.text]]). */
  def askText(question: String): Option[String] = popupBlock("question", question)(dialogs.text(question))

  /** Ask the user a question on behalf of the agent (see [[Dialogs.answer]]). */
  def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
    popupBlock("question", question):
      alerts.alert(s"Question: $question")
      statusLine.withOperation("waiting for your answer")(dialogs.answer(question, options, multiple))

  // ── TODO panel ────────────────────────────────────────────────────

  def showTodos(todos: List[Todo]): Unit = todoView.record(todos)

  def resetTodos(todos: List[Todo] = Nil): Unit = todoView.reset(todos)

  def showTodosNow(todos: List[Todo]): Unit = todoView.showNow(todos)

  // ── input ─────────────────────────────────────────────────────────

  /** Read one input; `None` on EOF (Ctrl-D). Ctrl-C clears it. Keys typed
    * during the previous turn are pre-filled. The input may span lines (a
    * pasted block, Shift+Enter or `\`+Enter, a `/run` with brackets still
    * open: [[Continuation]]); the trailing empty line that submits is removed. */
  def readLine(promptText: String): Option[String] = readInput(promptText).map(_.text)

  /** Read one input together with any inline images pasted (`Ctrl-V`) or dragged into the prompt. */
  def readInput(promptText: String): Option[Tui.UserInput] =
    readBufferWithImages(promptText).map(in => in.copy(text = in.text.stripTrailing))

  /** Read a block of code: Enter adds a line until one is left empty, which
    * submits the block (without that line); `None` on EOF. */
  def readBlock(promptText: String): Option[String] =
    prompt.blockMode = true
    try readBufferWithImages(promptText).map(_.text.stripTrailing)
    finally prompt.blockMode = false

  /** Text the next prompt starts with, before any keys typed ahead. */
  @volatile private var nextDraft = ""

  /** How many spawned processes and monitors are live, for the footer. While the prompt
    * reads, the footer is redrawn under its reader's lock, as JLine redraws it itself; a key
    * widget takes that lock before the screen's, so this does too. */
  def backgroundChanged(processes: Int, monitors: Int): Unit =
    statusLine.background = (processes, monitors)
    if !prompt.whileReading(frame(statusLine.refresh())) then frame(statusLine.refresh())

  /** Whether input waits that should end the main prompt's read (App: monitor messages). */
  @volatile var wakeWanted: () => Boolean = () => false
  /** Ctrl-C at the main prompt, where it otherwise only clears the line. */
  @volatile var onPromptInterrupt: () => Unit = () => ()
  /** Guards [[readingThread]], [[woken]], and [[readInitialNonEmpty]]. */
  private val readLock = ReentrantLock()
  /** The thread in the main prompt's read, which [[wake]] interrupts. */
  private var readingThread: Thread | Null = null
  /** Whether [[wake]], not the user, interrupted the read. */
  private var woken = false
  /** Whether the active wakeable read started with pre-filled draft text. */
  private var readInitialNonEmpty = false

  /** End the main prompt's read unless the user is typing in it: the read returns "" and the
    * next prompt starts with any text that was there. JLine ends a read whose thread is
    * interrupted with the partial line. */
  def wake(): Unit = readLock.withLock:
    val thread = readingThread
    if thread != null && !prompt.typing && !(readInitialNonEmpty && !prompt.isReading) then
      woken = true
      thread.interrupt()

  /** `prompt.read`, which [[wake]] can end: `Left` with the partial line when it did. */
  private def readWakeable(text: String, typed: String): Either[String, String] =
    val wakeable = !prompt.blockMode
    readLock.withLock:
      woken = false
      readInitialNonEmpty = typed.nonEmpty
      if wakeable then readingThread = Thread.currentThread
    try
      // Input that waited before the read began ends it at once, unless text is there.
      if wakeable && typed.isEmpty && wakeWanted() then Left("")
      else Right(prompt.read(text, typed))
    catch case e: UserInterruptException if readLock.withLock(woken) => Left(Option(e.getPartialLine).getOrElse(""))
    finally
      readLock.withLock:
        readingThread = null
        woken = false
        readInitialNonEmpty = false
        Thread.interrupted() // a wake that came as the read returned

  /** Start the next prompt with `text`, for the user to edit or send. */
  def draft(text: String): Unit = nextDraft = text

  private def readBufferWithImages(promptText: String): Option[Tui.UserInput] =
    var result: Option[Tui.UserInput] = None
    var again = true
    while again do
      try
        // A line apart, as queued corrections are joined.
        val typed = List(nextDraft, keys.takeTypeAhead()).filter(_.nonEmpty).mkString("\n")
        nextDraft = ""
        frame:
          statusLine.draft = ""
          statusLine.refresh()
        result = readWakeable(styled(promptText, Cyan, Bold), typed) match
          case Right(line) =>
            val (text, images) = prompt.extractPastedImages(line)
            Some(Tui.UserInput(text, images))
          case Left(partial) =>
            nextDraft = prompt.expandPastes(partial)
            Some(Tui.UserInput(""))
        again = false
      catch
        case _: UserInterruptException =>
          Thread.interrupted()
          if !prompt.blockMode then onPromptInterrupt()
          again = !prompt.blockMode
        case e: EndOfFileException =>
          Debug.log(s"EOF on input: ${e.getMessage}")
          Debug.trace(e)
          result = None
          again = false
        case NonFatal(e) =>
          Debug.log(s"readLine failed: $e")
          Debug.trace(e)
          throw e
      finally
        screen.markNewline() // the reader echoed the line and moved to the next one
        alerts.touch()
        catchUpOnResize()
    result

  /** Offer `text` as the predicted next message: ghost text at the prompt,
    * redrawn at once if the user is already at it. `None` withdraws it. */
  def suggest(text: Option[String]): Unit =
    // Model-generated text: strip terminal control before it is drawn as ghost text
    // (and, on Tab/→, inserted into the input buffer), like every other model output.
    prompt.suggestion = if plain then None else text.map(t => Ansi.sanitize(t.trim)).filter(_.nonEmpty)
    if !plain then prompt.redisplay()

  /** Whether the terminal can show ghost text (a real terminal). */
  def suggestionsAvailable: Boolean = !plain

  def close(): Unit = if closed.compareAndSet(false, true) then
    def step(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    step(screen.stopSpinner())
    step(keys.stop())
    step(alerts.close())
    step(statusLine.close())
    step(prompt.saveHistory())
    step(terminal.close())

  // Install signal handlers last, after all views and state are initialized.
  terminal.handle(Terminal.Signal.INT, _ => interruptTurn())
  terminal.handle(Terminal.Signal.WINCH, _ => resized())

object Tui:
  /** The most rows an inline image in a reply takes. */
  private val MaxImageRows = 30
  /** One user submission read from the prompt: text plus any inline pasted/dropped images. */
  final case class UserInput(text: String, images: List[ImageInput] = Nil)

  /** How much of a monitor's message the window shows; the model reads all of it. */
  private val MonitorShownChars = 500

  /** A non-interactive plain TUI writing to `out` without claiming `System.out` for answers.
    * Used by `--output json`, where stdout carries the JSONL event stream exclusively. */
  def plainOn(out: OutputStream, historyFile: Path): Tui =
    new Tui(
      historyFile,
      openTerminal(nonInteractive = true, InputStream.nullInputStream().nn, out),
      None,
      ListMenu.EnterDelayNanos,
      _ => None,
    )

  /** A TUI attached to a caller-supplied terminal (for UI and command tests with color support). */
  private[atc] def onTerminal(
    terminal: Terminal,
    historyFile: Path,
    enterDelayNanos: Long = ListMenu.EnterDelayNanos,
    answerStream: Option[PrintStream] = None,
    graphics: Option[KittyGraphics.CellSize] = None,
  ): Tui =
    new Tui(historyFile, terminal, answerStream, enterDelayNanos, _ => graphics)

  /** A scripted `-p` run never needs console discovery or raw mode, and its terminal is its
    * standard error: standard output is kept for the answer ([[Screen.writeAnswer]]). Giving it
    * a known dumb UTF-8 terminal also avoids platform-specific null encodings
    * when Windows redirects stdin/stdout (as CI and normal pipelines do).
    * There is no grapheme-cluster probing: it sends a DECRQM query to the terminal
    * and waits for a reply, which swallows early input on ptys that do not answer. */
  private[ui] def openTerminal(
    nonInteractive: Boolean,
    input: InputStream = System.in.nn,
    output: OutputStream = System.err.nn,
  ): Terminal =
    if nonInteractive then DumbTerminal("atc", Terminal.TYPE_DUMB, input, output, StandardCharsets.UTF_8)
    else TerminalBuilder.builder().system(true).graphemeCluster(false).build().nn

  /** Choose safe layout characters. Dumb/non-interactive terminals may report
    * no encoding at all, in which case ASCII is the only sound default. */
  private[ui] def glyphs(encoding: Charset | Null, forceAscii: Boolean): Glyphs =
    if !forceAscii && Option(encoding).exists(_.name.nn.toUpperCase(Locale.ROOT).contains("UTF")) then Glyphs.unicode
    else Glyphs.ascii

  /** Semantic color role for a startup banner field value. */
  enum BannerTone:
    case Default, Accent, Safe, Caution, Warning

  /** One metadata row in the startup banner: `label`, its `value` (optionally colored by
    * `tone`), and any unstyled `rest` that follows on the same value line. */
  final case class BannerRow(
    label: String,
    value: String,
    tone: BannerTone = BannerTone.Default,
    rest: String = "",
  )

  /** Semantic color for a sandbox mode (`read-only`, `local`, `full`). */
  private[ui] def modeColor(mode: Mode): Int = mode match
    case Mode.ReadOnly => Green
    case Mode.Local => Cyan
    case Mode.Full => Yellow

  /** Semantic color for a mode label parsed via [[Mode.parse]]. */
  private[ui] def modeColor(mode: String): Option[Int] =
    try Some(modeColor(Mode.parse(mode)))
    catch case _: IllegalArgumentException => None

  /** One span of an inline diff line: unchanged text, an addition (`+ `), or a removal (`- `). */
  enum DiffSpan(val text: String):
    case Plain(value: String) extends DiffSpan(value)
    case Added(value: String) extends DiffSpan("+ " + value)
    case Removed(value: String) extends DiffSpan("- " + value)

  private[ui] def formatDiffLine(spans: List[DiffSpan], style: (String, Int) => String): String =
    val line = spans.map: span =>
      val text = PermissionRequest.visible(span.text)
      span match
        case _: DiffSpan.Added => style(text, Green)
        case _: DiffSpan.Removed => style(text, Red)
        case _: DiffSpan.Plain => text
    "    " + line.mkString

  /** One command offered by the `/` prompt popup: its `usage`, `help` text, and optional `aliases`. */
  final case class CommandEntry(usage: String, help: String, aliases: List[String] = Nil)

  /** What a turn cost, for the summary line `endTurn` prints. */
  final case class TurnStats(
    seconds: Double,
    toolCalls: Int,
    tokens: Long,
    context: Long,
    window: Option[Int],
    outcome: TurnOutcome = TurnOutcome.Finished,
  )
