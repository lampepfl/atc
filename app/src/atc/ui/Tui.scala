package atc.ui

import atc.{Debug, ProcessEnvironment, TextFiles}
import atc.agent.{AgentUI, ContextManager, TurnOutcome}
import atc.lib.{Todo, TodoStatus}
import atc.llm.{ImageInput, TokenUsage}
import atc.perms.*
import atc.host.FileChange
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
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable
import scala.util.control.NonFatal

import Ansi.{Blue, Bold, Cyan, Dim, Green, Red, Yellow}

/** JLine terminal interface for input, streaming responses, tool output and menus.
  * Ctrl-O toggles expanded output; non-interactive terminals print all output.
  * The views it composes ([[StatusLine]], [[ThinkingView]], [[ToolBlock]], [[Dialogs]])
  * write through one [[Screen]], whose monitor is the TUI's lock. See
  * `doc/development.md` for the layout and keyboard controls. */
final class Tui private (
  historyFile: Path,
  private val terminal: Terminal,
  answerStream: Option[PrintStream],
) extends AgentUI:
  def this(historyFile: Path, nonInteractive: Boolean = false) = this(
    historyFile,
    Tui.openTerminal(nonInteractive),
    Option.when(nonInteractive)(PrintStream(System.out, true, StandardCharsets.UTF_8)),
  )

  private val historyPath = PromptReader.secureHistoryFile(historyFile)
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

  // ── state ─────────────────────────────────────────────────────────

  /** Set by Ctrl-C during a turn; `beginTurn` clears it. */
  private val interrupted = AtomicBoolean(false)
  @volatile private var busy = false
  private val closed = AtomicBoolean(false)
  /** The open assistant prose block (bullet already printed), rendering Markdown as it streams. */
  private var prose: Option[MarkdownStream] = None
  private var popupDepth = 0
  private val pendingProcessEvents = mutable.Queue[String]()
  /** TODO list changed during the current tool call; drawn once when it ends. */
  @volatile private var pendingTodos: Option[List[Todo]] = None
  /** Ctrl-O: show thinking in full and never fold output. Sticks for the session. */
  @volatile private var expanded = false

  private val thinking = ThinkingView(screen, () => expanded, () => beginBlock())
  private val tool = ToolBlock(screen, () => expanded)

  /** Extra action on Ctrl-C during a turn (e.g. interrupt the REPL evaluation). */
  @volatile var onInterrupt: () => Unit = () => ()
  /** A correction the user sent during a turn. */
  @volatile var onSubmit: String => Unit = _ => ()
  /** How many corrections wait for the next tool boundary; the footer shows the count. */
  @volatile var queuedInputs: () => Int = () => 0

  private val keys = KeyReader(
    terminal,
    plain,
    alerts,
    () => toggleExpanded(),
    text => onSubmit(text),
    text => frame { if busy then { statusLine.draft = text; statusLine.refresh() } },
    Some(text => frame(screen.writeStyle(text))),
  )
  private val statusLine =
    StatusLine(
      screen,
      () => busy,
      () => popupDepth > 0,
      () => queuedInputs(),
      if plain then None else TmuxWindow.current(ProcessEnvironment.get),
    )
  private val dialogs = Dialogs(screen, alerts, statusLine, prompt)

  def fileChanged(change: FileChange): Unit = screen.synchronized(tool.fileChanged(change))

  /** Clear the window and its scrollback (`/new`): what follows starts at the top,
    * above a footer drawn again. A plain terminal has nothing to clear. */
  def clearScreen(): Unit = if !plain then
    frame:
      screen.clear()
      statusLine.redraw()

  def clearOutputHistory(): Unit = screen.synchronized(tool.history.clear())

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

  def setContext(mode: String, model: String, directory: String): Unit = screen.synchronized:
    directoryTitle = s"atc ${g.dot} $directory"
    alerts.title = directoryTitle
    statusLine.setContext(mode, model, directory)
    showTitle()

  /** Update the context usage indicator shown in the footer between turns. */
  def setContextUsage(tokens: Long, window: Option[Int]): Unit = frame:
    statusLine.contextUsage = Option.when(tokens > 0)(tokens -> window)
    statusLine.refresh()

  /** Whether atc names the terminal tab, and the tmux window (config `terminalTitle`). */
  @volatile private var showTerminalTitle: Boolean = true
  def terminalTitle: Boolean = showTerminalTitle
  def terminalTitle_=(on: Boolean): Unit = screen.synchronized:
    showTerminalTitle = on
    showTitle()
  /** The tab's name unless `/title` or the agent gave it one: `atc · <directory>`. */
  private var directoryTitle = "atc"
  private var givenTitle: Option[String] = None

  private def showTitle(): Unit =
    statusLine.setTitle(Option.when(showTerminalTitle)(givenTitle.getOrElse(directoryTitle)))

  /** `/title` and the agent's `setTitle`: name the terminal tab `name` until the session ends,
    * or give it its own name back (empty). The name in use, on one line; `None` when this
    * terminal's tab is not named. */
  def nameTab(name: String): Option[String] = screen.synchronized:
    givenTitle = Some(Notifier.clean(name)).filter(_.nonEmpty)
    showTitle()
    Option.when(showTerminalTitle && !plain)(givenTitle.getOrElse(directoryTitle))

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
      flushTodos()
      flushProcessEvents()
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
  /** Print an indented line whose added and removed spans are colored green and red;
    * their `+ ` / `- ` prefixes stay visible on terminals without color. */
  def diffLine(spans: List[Tui.DiffSpan]): Unit =
    renderedLine(Tui.formatDiffLine(spans, (text, code) => styled(text, code)))

  override def info(s: String): Unit = renderedLine(styled(Ansi.sanitize(s), Dim))
  /** One dim line of context, set apart from what came before. */
  def preview(s: String): Unit = frame:
    blankLine()
    info(screen.fit(Ansi.sanitize(s), 0))
  def success(s: String): Unit = renderedLine(styled(Ansi.sanitize(s), Green))
  def warn(s: String): Unit = renderedLine(styled(s"${g.warn} ${Ansi.sanitize(s)}", Yellow))
  def error(s: String): Unit =
    if busy then alerts.turnError(s)
    renderedLine(styled(s"${g.cross} ${Ansi.sanitize(s)}", Red))

  /** Print a multi-line block with hanging-indent wrapping on interactive terminals. */
  def showIndented(s: String): Unit = frame:
    val clean = Ansi.sanitize(s)
    val lines = if plain then clean.split("\n", -1).toList else TextLayout.hanging(clean, width)
    lines.foreach(renderedLine)

  def showHelp(rows: List[(String, String)]): Unit = showHelpSections(List("Commands" -> rows))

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
      "1..9" -> "Pick a menu item directly (in short single-choice pop-ups)",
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

  /** The start-up banner: ATC tower emblem, title, aligned metadata rows and key hints. */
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
    statusLine.setOperation("reasoning")
    thinking.delta(Ansi.sanitize(text))

  def assistantDelta(text: String): Unit = frame:
    statusLine.setOperation("responding")
    screen.stopSpinner()
    val clean = Ansi.sanitize(text) // model text: no terminal control may reach the screen
    prose match
      case Some(md) =>
        alerts.proseDelta(clean, newBlock = false)
        writeGuttered(md.push(clean), Indent, isAnswer = true)
      case None =>
        val t = clean.dropWhile(_ == '\n')
        if t.nonEmpty then
          alerts.proseDelta(t, newBlock = true)
          beginBlock()
          write(styled(g.bullet, Bold) + " ")
          val md = newProse()
          prose = Some(md)
          writeGuttered(md.push(t), Indent, isAnswer = true)

  /** Markdown renderer for one prose block; plain pass-through when styling is disabled. */
  private def newProse(): MarkdownStream =
    if screen.colors > 0 then
      MarkdownStream(
        MarkdownStream.Glyphs(g.bullet2, g.quote, g.rule, styled(g.bar, Blue) + " ", g.bar, g.junction),
        Highlight.scalaTail,
        () => width - Indent.length - 1,
      )
    else MarkdownStream.plain

  /** Stop the spinner and end the reasoning and prose blocks; the Markdown renderer
    * writes what it still holds. */
  private def endText(): Unit =
    screen.stopSpinner()
    thinking.end()
    prose.foreach: md =>
      writeGuttered(md.finish(), Indent, isAnswer = true)
      // The answer's own line end, so that its blocks stay on lines of their own where the
      // answer is written apart from the rest.
      if !screen.atLineStart then screen.writeAnswer("\n")
    prose = None

  /** Out-of-band note during streaming ("web search"): a spinner until the
    * next text; empty = paragraph break within the same prose block. */
  def assistantNote(text: String): Unit = frame:
    screen.stopSpinner()
    thinking.end()
    if text.isEmpty then
      prose match
        case Some(md) => writeGuttered(md.push("\n"), Indent, isAnswer = true)
        case None => ensureNewline()
    else
      ensureNewline()
      status(text)

  def assistantEnd(): Unit = frame:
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
      flushProcessEvents()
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
  def processEvent(text: String): Unit =
    if !closed.get() then
      val above = screen.synchronized:
        if pendingProcessEvents.size >= 100 then pendingProcessEvents.dequeue()
        pendingProcessEvents.enqueue(text.take(2000))
        if popupDepth == 0 && !busy && !tool.isOpen then
          val items = pendingProcessEvents.toList
          pendingProcessEvents.clear()
          items.map(e => e -> styled(Ansi.sanitize(e), Cyan))
        else
          flushProcessEvents()
          Nil
      // Call `prompt.printAbove` outside `screen`'s lock so it never inverts lock order with JLine widgets.
      above.foreach: (raw, line) =>
        if !prompt.printAbove(line) then
          frame:
            if popupDepth == 0 && !busy && !tool.isOpen then renderedLine(line)
            else if tool.isOpen && popupDepth == 0 then tool.emit(line + "\n")
            else
              if pendingProcessEvents.size >= 100 then pendingProcessEvents.dequeue()
              pendingProcessEvents.enqueue(raw)

  private def flushProcessEvents(): Unit =
    if popupDepth == 0 && (!busy || tool.isOpen) then
      while pendingProcessEvents.nonEmpty do
        val line = styled(Ansi.sanitize(pendingProcessEvents.dequeue()), Cyan)
        if tool.isOpen then tool.emit(line + "\n")
        else renderedLine(line)

  def toolEnd(r: ExecutionResult, millis: Long): Unit = frame:
    statusLine.setOperation(if r.success then "tool completed" else "tool failed")
    tool.end(r, millis)
    flushTodos()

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
    expanded = !expanded
    prompt.printAbove(styled(viewNote, Dim))
    frame:
      statusLine.expandedView = expanded
      statusLine.refresh()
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
    popupLock.lockInterruptibly()
    try
      keys.withPaused:
        val outer = statusLine.waitingFor
        frame:
          popupDepth += 1
          statusLine.waitingFor = (kind, message)
          statusLine.refreshTitle()
          tool.endOutput()
          tool.hold()
          flushTodos()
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
              flushProcessEvents()
    finally popupLock.unlock()

  /** A single-choice pop-up for a slash command (`/model`, `/classifiedmodel`).
    * `None` when there is no terminal for menus, no options, or the user
    * left it with Esc, Ctrl-C or Ctrl-D. */
  def choose(title: String, options: List[String]): Option[String] = choose(title, options, 0)

  /** As [[choose]], the menu opening on the option at `initial` (the value in use). */
  def choose(title: String, options: List[String], initial: Int): Option[String] =
    chooseIndex(title, options, initial).flatMap(options.lift)

  /** A sub-menu: `options` and a last Back row. The chosen index; `None` for Back,
    * Esc or no menus, which return to the menu that opened it. */
  def chooseOrBack(title: String, options: List[String], initial: Int = 0): Option[Int] =
    chooseIndex(title, options :+ Menus.BackLabel, initial).filter(_ < options.size)

  /** A menu the user comes back to after each choice: `entries`, labels with what
    * choosing them does, are built again every time, and the last row, Done, or
    * Esc leaves it. It comes back with the cursor on the row last chosen. Without
    * menus it does nothing: see [[menusAvailable]]. */
  def menuLoop(title: String)(entries: () => List[(String, () => Unit)]): Unit =
    var open = true
    var last = 0
    while open do
      val current = entries()
      chooseIndex(title, current.map(_._1) :+ Menus.DoneLabel, last).flatMap(i => current.lift(i).map(i -> _)) match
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
        val lock = new AnyRef
        var active: Thread | Null = Thread.currentThread
        val hook = done.whenComplete: (_, _) =>
          lock.synchronized:
            val t = active
            if t != null then t.interrupt()
        try
          if done.isDone then None
          else dialogs.secret(question)
        finally
          lock.synchronized:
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

  /** Record a change; the panel is drawn once when the current tool call
    * ends (or before the next pop-up), not on every `markTodo`. Under the
    * screen lock, which `flushTodos` holds: a change from a `parallel` task
    * while it draws must not be cleared unseen. */
  def showTodos(todos: List[Todo]): Unit = screen.synchronized { pendingTodos = Some(todos) }

  /** Synchronize displayed TODO state after `/new` or `/resume` without printing a panel. */
  def resetTodos(todos: List[Todo] = Nil): Unit = screen.synchronized:
    pendingTodos = None
    shownTodos = todos

  /** The list the panel last showed, to tell a status change from a new list. */
  private var shownTodos: List[Todo] = Nil

  /** A new list is shown whole; when only statuses changed, the changed items are shown
    * with the progress, since the agent marks one item per call and the whole list again
    * each time buries the work between. */
  private def flushTodos(): Unit =
    pendingTodos.foreach: todos =>
      if todos.isEmpty || todos.map(_.text) != shownTodos.map(_.text) then showTodosNow(todos)
      else
        val changed = todos.zip(shownTodos).collect { case (now, before) if now.status != before.status => now }
        if changed.nonEmpty then drawTodos(todos, changed)
    pendingTodos = None

  def showTodosNow(todos: List[Todo]): Unit = drawTodos(todos, todos)

  /** The panel: its header, then `rows`, the whole list or the items that changed. */
  private def drawTodos(todos: List[Todo], rows: List[Todo]): Unit = frame:
    shownTodos = todos
    screen.stopSpinner()
    ensureNewline()
    val note =
      if todos.isEmpty then " (empty)"
      else if rows.size < todos.size then s" ${g.dot} ${todos.count(_.status == TodoStatus.Done)} of ${todos.size} done"
      else ""
    write(Indent + styled(s"${g.todo} TODO", Blue, Bold) + styled(note, Dim) + "\n")
    rows.foreach: t =>
      val text = Ansi.sanitize(t.text) // model-written
      val line = t.status match
        case TodoStatus.Done => styled(s"${g.done} $text", Dim)
        case TodoStatus.InProgress => styled(s"${g.inProgress} $text", Yellow)
        case TodoStatus.Pending => s"${g.pending} $text"
      TextLayout.wrap(line, width - 5, 2 * Indent.length).foreach(row => write(Indent + Indent + row + "\n"))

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
  /** The thread in the main prompt's read, which [[wake]] interrupts; guarded by itself, as is
    * [[woken]]. */
  private val reading = AtomicReference[Thread | Null](null)
  /** Whether [[wake]], not the user, interrupted the read. */
  private var woken = false
  /** Whether the active wakeable read started with pre-filled draft text. */
  private var readInitialNonEmpty = false

  /** End the main prompt's read unless the user is typing in it: the read returns "" and the
    * next prompt starts with any text that was there. JLine ends a read whose thread is
    * interrupted with the partial line. */
  def wake(): Unit = reading.synchronized:
    val thread = reading.get()
    if thread != null && !prompt.typing && !(readInitialNonEmpty && !prompt.isReading) then
      woken = true
      thread.interrupt()

  /** `prompt.read`, which [[wake]] can end: `Left` with the partial line when it did. */
  private def readWakeable(text: String, typed: String): Either[String, String] =
    val wakeable = !prompt.blockMode
    reading.synchronized:
      woken = false
      readInitialNonEmpty = typed.nonEmpty
      if wakeable then reading.set(Thread.currentThread)
    try
      // Input that waited before the read began ends it at once, unless text is there.
      if wakeable && typed.isEmpty && wakeWanted() then Left("")
      else Right(prompt.read(text, typed))
    catch case e: UserInterruptException if reading.synchronized(woken) => Left(Option(e.getPartialLine).getOrElse(""))
    finally
      reading.synchronized:
        reading.set(null)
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
        frame { statusLine.draft = ""; statusLine.refresh() }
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
        screen.tail = "\n" // the reader echoed the line and moved to the next one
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
  /** One user submission read from the prompt: text plus any inline pasted/dropped images. */
  final case class UserInput(text: String, images: List[ImageInput] = Nil)

  /** How much of a monitor's message the window shows; the model reads all of it. */
  private val MonitorShownChars = 500

  /** A non-interactive plain TUI writing to `out` without claiming `System.out` for answers.
    * Used by `--output json`, where stdout carries the JSONL event stream exclusively. */
  def plainOn(out: OutputStream, historyFile: Path): Tui =
    new Tui(historyFile, openTerminal(nonInteractive = true, InputStream.nullInputStream().nn, out), None)

  /** A TUI attached to a caller-supplied terminal (for UI tests with color support). */
  private[ui] def onTerminal(terminal: Terminal, historyFile: Path): Tui =
    new Tui(historyFile, terminal, None)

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
    if nonInteractive then new DumbTerminal("atc", Terminal.TYPE_DUMB, input, output, StandardCharsets.UTF_8)
    else TerminalBuilder.builder().system(true).graphemeCluster(false).build().nn

  /** Choose safe layout characters. Dumb/non-interactive terminals may report
    * no encoding at all, in which case ASCII is the only sound default. */
  private[ui] def glyphs(encoding: Charset | Null, forceAscii: Boolean): Glyphs =
    if !forceAscii && Option(encoding).exists(_.name.nn.toUpperCase(Locale.ROOT).contains("UTF")) then Glyphs.unicode
    else Glyphs.ascii

  /** Semantic color role for a start-up banner field value. */
  enum BannerTone:
    case Default, Accent, Safe, Caution, Warning

  /** One metadata row in the start-up banner: `label`, its `value` (optionally colored by
    * `tone`), and any unstyled `rest` that follows on the same value line. */
  final case class BannerRow(
    label: String,
    value: String,
    tone: BannerTone = BannerTone.Default,
    rest: String = "",
  )

  /** Semantic color for a sandbox mode label (`read-only`, `local`, `full`). */
  private[ui] def modeColor(mode: String): Option[Int] = mode match
    case "read-only" => Some(Green)
    case "local" => Some(Cyan)
    case "full" => Some(Yellow)
    case _ => None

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
