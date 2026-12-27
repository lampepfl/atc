package atc.ui

import atc.{Debug, TextFiles}
import atc.agent.TurnOutcome
import atc.concurrent.Locks.withInterruptibleLock
import atc.concurrent.StateRef
import atc.protocol.{ContextInfo, GrantInfo, ImageInfo, PolicyInfo, RestoredMessage, RestoredResult, TodoItem, ToolText}
import atc.protocol.{Usage, DiffSpan as WireSpan}
import atc.protocol.ServerEvent.{FileChanged, PermissionRequest, SkillRequest}

import java.nio.file.Path
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.locks.ReentrantLock
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.control.NonFatal

import Ansi.{Blue, Bold, Cyan, Dim, Green, Red, Yellow}
import PromptReader.Outcome

/** The terminal interface: input, streaming responses, tool output and menus.
  * Ctrl-O toggles expanded output; a plain terminal prints all output.
  * The views it composes ([[StatusLine]], [[ThinkingView]], [[ToolBlock]], [[Dialogs]],
  * [[TodoView]], [[ProcessLog]]) write through one [[Screen]], whose lock serializes
  * rendering. See `doc/terminal-and-ide.md` for the layout and keyboard controls.
  *
  * `answer` takes the model's own answer where that is not the terminal, as in a scripted run. */
final class Tui(
  terminal: Terminal,
  historyFile: Option[Path],
  answer: Option[Utf8Output] = None,
  enterDelayNanos: Long = ListMenu.EnterDelayNanos,
  env: String => Option[String] = name => Option(System.getenv(name)),
):
  /** Not a real terminal (piped, or `-p`): no spinner, no cursor tricks, no menus, nothing folded. */
  private val plain: Boolean = terminal.plain
  private val screen = Screen(terminal, Glyphs.of(terminal, forceAscii = env("ATC_ASCII").isDefined), answer)
  import screen.{Indent, blankLine, ensureNewline, frame, g, styled, width, write, writeGuttered}

  private val alerts = Alerts(plain, text => screen.frame(screen.writeStyle(text)))
  /** Set when the open popup's server prompt has been withdrawn. */
  private val dismissed = AtomicBoolean(false)
  private val safeHistory: Option[Path] = historyFile.flatMap: path =>
    try Some(PromptHistory.secure(path))
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        None
  private val prompt = PromptReader(screen, safeHistory, alerts, () => dismissed.get())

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
  def onPasteImage: () => Either[String, ImageInfo] = prompt.onPasteImage
  def onPasteImage_=(value: () => Either[String, ImageInfo]): Unit = prompt.onPasteImage = value

  /** Bracketed paste at the main prompt: detect dragged/pasted local image file paths. */
  def onPastedPaths: String => Option[Either[String, List[ImageInfo]]] = prompt.onPastedPaths
  def onPastedPaths_=(value: String => Option[Either[String, List[ImageInfo]]]): Unit = prompt.onPastedPaths = value

  /** Inline images currently attached in the active prompt read. */
  private[atc] def pastedImageCount: Int = prompt.pastedImageCount

  /** Shared remaining image capacity (staged + inline) for prompt image attachment. */
  private[atc] def remainingImageSlots: () => Int = prompt.remainingImageSlots
  private[atc] def remainingImageSlots_=(value: () => Int): Unit = prompt.remainingImageSlots = value
  private[atc] def maxImages_=(value: Int): Unit = prompt.maxImages = value
  private[atc] def maxImages: Int = prompt.maxImages

  // ── state ─────────────────────────────────────────────────────────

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

  /** Ctrl-C while no prompt or pop-up reads. */
  @volatile var onInterrupt: () => Unit = () => ()
  /** A correction the user sent during a turn. */
  @volatile var onSubmit: String => Unit = _ => ()
  /** The terminal is gone: nobody can type any more. */
  @volatile var onEof: () => Unit = () => ()
  /** How many corrections wait for the next tool boundary; the footer shows the count. */
  @volatile var queuedInputs: () => Int = () => 0

  private def updateDraft(text: String): Unit = frame:
    if busy then
      statusLine.draft = text
      statusLine.refresh()

  private val keys = KeyReader(
    terminal,
    alerts,
    () => busy,
    onInterrupt = () =>
      alerts.touch()
      onInterrupt()
    ,
    onToggle = () => toggleExpanded(),
    onSubmit = text => onSubmit(text),
    onDraft = updateDraft,
    onTick = () =>
      frame:
        if busy then
          thinking.flushPending()
          tool.flushPending()
          statusLine.refresh()
    ,
    onEof = () => onEof(),
  )
  private val statusLine =
    StatusLine(
      screen,
      () => busy,
      () => popupDepth > 0,
      () => queuedInputs(),
      if plain then None else TmuxWindow.current(env),
    )
  private val dialogs = Dialogs(screen, alerts, statusLine, prompt, enterDelayNanos, () => dismissed.get())
  private val processLog =
    ProcessLog(screen, tool, () => busy, () => popupDepth > 0, () => closed.get(), renderedLine)

  def fileChanged(change: FileChanged): Unit = screen.withLock(tool.fileChanged(change))

  /** Clear the window and its scrollback (`/new`): what follows starts at the top,
    * above a footer drawn again. A plain terminal has nothing to clear. */
  def clearScreen(): Unit = if !plain then
    frame:
      screen.clear()
      statusLine.redraw()

  /** Ctrl-L at a prompt, which draws itself again. */
  prompt.onClear = () =>
    frame:
      screen.clear(scrollback = false)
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
    alerts.title = s"atc ${g.dot} $directory"

  /** Update the context usage indicator shown in the footer between turns. */
  def setContextUsage(tokens: Long, window: Option[Int]): Unit = frame:
    statusLine.contextUsage = Option.when(tokens > 0)(tokens -> window)
    statusLine.refresh()

  /** Whether atc names the terminal tab, and the tmux window (config `terminalTitle`). */
  def terminalTitle: Boolean = statusLine.terminalTitle
  def terminalTitle_=(on: Boolean): Unit = statusLine.terminalTitle = on

  /** The session's title, which names the terminal tab. */
  def nameTab(name: String): Unit = statusLine.nameTab(name)

  def inputAccepted(text: String): Unit = frame:
    beginBlock()
    write(styled(s"${g.arrow} applying update: ${Ansi.sanitize(text)}", Cyan) + "\n")
    statusLine.refresh()

  def monitorMessage(text: String): Unit = frame:
    beginBlock()
    val shown =
      if text.length <= Tui.MonitorShownChars then text
      else TextFiles.takeChars(text, Tui.MonitorShownChars) + s" ${g.ellipsis}"
    write(styled(s"${g.arrow} ${Ansi.sanitize(shown)}", Cyan) + "\n")
    statusLine.refresh()

  // ── turns ─────────────────────────────────────────────────────────

  /** The tool budget is used up: whether the agent may go on. */
  def confirmMoreToolCalls(used: Int, budget: Int): Boolean =
    val reached = s"Tool limit reached after ${Format.plural(used, "call")}."
    val question = s"$reached Allow ${Format.plural(budget, "more call")}?"
    popupBlock("question", question):
      alerts.alert(s"$reached Continue?")
      statusLine.withOperation("waiting for confirmation")(dialogs.confirm(question))

  /** Redraw sized components after a terminal resize. */
  terminal.onResize = () =>
    frame:
      screen.resized()
      redrawSized()
      prompt.redisplay(anew = true)

  /** Clear transient regions and release the scroll region before returning control to the shell on Ctrl-Z. */
  terminal.onBeforeSuspend = () =>
    frame:
      prompt.beforeSuspend()
      dialogs.beforeSuspend()
      thinking.beforeSuspend()
      tool.beforeSuspend()
      statusLine.suspend()

  /** Re-establish the footer and redraw after resuming from Ctrl-Z. */
  terminal.onResume = () =>
    frame:
      screen.markNewline()
      screen.resized()
      statusLine.redraw()
      thinking.resize()
      tool.resize()
      dialogs.resume()
      prompt.redisplay(anew = true)

  /** Redraw what depends on the terminal's size. */
  private def redrawSized(): Unit =
    statusLine.refresh()
    thinking.resize()
    tool.resize()
    dialogs.resize()

  def beginTurn(): Unit =
    frame:
      alerts.beginTurn()
      busy = true
      statusLine.beginTurn()

  /** Whether a turn, or other work Ctrl-C stops, is under way. */
  def isBusy: Boolean = busy

  /** Run `body`, during which no prompt reads, with the keys typed meanwhile watched. */
  def whileWaiting[A](body: => A): A =
    keys.start()
    try body
    finally keys.stop()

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
    stats.foreach(alerts.turnEnded)

  /** Start a new block: blank line before it, and no prose/thinking block is open any more. */
  private def beginBlock(): Unit =
    endText()
    blankLine()

  // ── plain lines (banner, slash commands, notices) ─────────────────

  private def renderedLine(s: String): Unit =
    val lines = if plain then s.split("\n", -1).toList else TextLayout.wrap(s, width - 1)
    printLines(lines)

  /** Write `lines` below what is on the screen, or above the prompt while it reads. */
  private def printLines(lines: List[String], apart: Boolean = false): Unit = prompt.above:
    screen.stopSpinner()
    thinking.detach() // a notice must not collide with a live thinking window
    tool.endOutput() // a running block's live region stays above the line
    if apart then blankLine() else ensureNewline()
    lines.foreach(line => write(line + "\n"))

  /** A plain line supplied by the application. Config values, policy summaries
    * and paths may be repository-controlled, so terminal controls never pass. */
  def println(s: String = ""): Unit = renderedLine(Ansi.sanitize(s))

  /** Print Scala source (such as `/interface`) with syntax highlighting when the
    * terminal supports color; sanitizes input before highlighting. */
  def showScala(code: String): Unit =
    val clean = Ansi.sanitize(code.stripTrailing)
    val lines = if screen.colors then Highlight.scala(clean) else clean.split("\n", -1).toList
    printLines(if plain then lines else lines.flatMap(TextLayout.wrap(_, width - 1)))

  /** Draw the saved transcript without starting a turn, replaying tools or triggering notifications. */
  def showHistory(history: List[RestoredMessage], title: Option[String]): Unit = frame:
    if history.nonEmpty || title.nonEmpty then
      beginBlock()
      info("Saved conversation" + title.fold("")(name => s" ${g.dot} $name"))
    val messages = history.iterator.buffered
    while messages.hasNext do
      val message = messages.next()
      val text = message.text.getOrElse("")
      message.role match
        case "user" => showInput(text, message.imageLabels.getOrElse(Nil))
        case "monitor" => monitorMessage(text)
        case "assistant" =>
          val clean = Ansi.sanitize(text).dropWhile(_ == '\n')
          if clean.nonEmpty then
            beginProse() match
              case Some(md) =>
                clean.linesWithSeparators.foreach(line => writeGuttered(md.push(line), Indent))
                writeGuttered(md.finish(), Indent)
              case None => writeGuttered(clean, Indent)
            ensureNewline()
          // IDs need only be unique within one batch. The session reader validates the pairing.
          val results: Map[String, RestoredResult] =
            messages.headOption.flatMap(_.results).getOrElse(Nil).map(r => r.callId -> r).toMap
          for
            call <- message.calls.getOrElse(Nil)
            result <- results.get(call.id)
          do
            beginBlock()
            val shown = ToolResult(!result.isError, result.output)
            tool.showSaved(call.code, Ansi.headline(call.name), Tui.texts(call.texts), shown)
        case _ => () // results, displayed beside their calls, and internal prompts
    blankLine()

  /** What the user sent, as the prompt shows it. */
  private def showInput(text: String, images: List[String]): Unit =
    beginBlock()
    val input = (Some(text).filter(_.nonEmpty).toList ++ images.map(label => s"[image: $label]")).mkString("\n")
    Ansi.sanitize(input).linesIterator.zipWithIndex.foreach: (line, index) =>
      write(styled(if index == 0 then "> " else "| ", Cyan, Bold) + line + "\n")

  /** Print an indented line whose added and removed spans are colored green and red;
    * their `+ ` / `- ` prefixes stay visible on terminals without color. */
  def diffLine(spans: List[Tui.DiffSpan]): Unit =
    renderedLine(Tui.formatDiffLine(spans, (text, code) => styled(text, code)))

  def info(s: String): Unit = renderedLine(styled(Ansi.sanitize(s), Dim))
  /** One dim line of context, set apart from what came before. */
  def preview(s: String): Unit =
    printLines(List(styled(screen.fit(Ansi.sanitize(s), 0), Dim)), apart = true)
  def success(s: String): Unit = renderedLine(styled(Ansi.sanitize(s), Green))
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
        printLines(TextLayout.fields(fields, width))
    val rightKey = if g == Glyphs.ascii then "Right" else "→"
    val shortcuts = List(
      "Shift-Tab" -> "Cycle sandbox mode on an empty prompt (or move backward in completions)",
      "Shift-Enter / Alt-Enter / \\ + Enter" -> "Insert a newline without sending",
      s"Tab / $rightKey" -> "Complete a command or accept a suggestion",
      "1..9" -> "Pick a menu item directly (in short single-choice popups)",
      "Ctrl-R" -> "Search prompt history",
      "Ctrl-O" -> "Toggle expanded tool output and reasoning",
      "Ctrl-V / Alt-V" -> "Paste an image from the clipboard (or drag-and-drop image files)",
      "Ctrl-_" -> "Undo last prompt edit",
      "Ctrl-C" -> "Interrupt the current turn, or clear the prompt",
      "Ctrl-U / Ctrl-W / Esc" -> "Clear draft or delete a word while steering mid-turn",
      "Ctrl-L" -> "Clear the screen",
      "Ctrl-D" -> "Quit on an empty prompt",
    )
    blankLine()
    println("Shortcuts:")
    val shortcutFields = shortcuts.map((keys, description) => styled(keys, Cyan) -> description)
    printLines(TextLayout.fields(shortcutFields, width))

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
  def showCost(modelRef: String, usage: Usage.Session, context: ContextInfo, autoCompactThreshold: Double): Unit =
    val purposes = usage.byPurpose.map(p => p.purpose -> p.usage)
    printLines(
      StatusViews.renderCost(screen, modelRef, purposes, usage.toolCalls, context, autoCompactThreshold),
      apart = true,
    )

  /** Structured `/perms` display: sandbox mode, session grants, file/command/host/env rules. */
  def showPermissions(
    mode: String,
    modeDescription: String,
    policy: PolicyInfo,
    grants: List[GrantInfo],
    approveAll: Boolean,
    autoRejectSeconds: Option[Int] = None,
  ): Unit =
    printLines(
      StatusViews.renderPermissions(screen, mode, modeDescription, policy, grants, approveAll, autoRejectSeconds),
      apart = true,
    )

  // ── model output: reasoning and prose ─────────────────────────────

  def thinkingDelta(text: String): Unit = frame:
    statusLine.setOperation("reasoning", text)
    thinking.delta(Ansi.sanitize(text))

  /** Live and saved replies use the same bullet, Markdown styles, highlighting and wrapping. */
  private def beginProse(): Option[MarkdownStream] =
    beginBlock()
    write(styled(g.bullet, Bold) + " ")
    Option.when(screen.colors):
      MarkdownStream(
        MarkdownStream.Glyphs(g.bullet2, g.quote, g.rule, styled(g.bar, Blue) + " ", g.bar, g.junction),
        Highlight.scalaTail,
        () => width - Indent.length - 1,
      )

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

  /** Open a code block titled `title`: the agent's `run_scala`, or the user's own `/run`,
    * whose output the compact view keeps (`inlineOutput`). */
  def toolStart(code: String, title: String, texts: List[(String, String)] = Nil, inlineOutput: Boolean = false): Unit =
    frame:
      statusLine.setOperation("running Scala")
      beginBlock()
      tool.start(code, title, texts, inlineOutput)
      processLog.flush()
      if !plain && !statusLine.shown then screen.spin(Indent, "running")

  /** Live output of the agent's `println`; `classified` content is not shown to the model. */
  def agentPrint(text: String, classified: Boolean): Unit = frame(tool.print(text, classified))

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

  def toolEnd(r: ToolResult, millis: Long): Unit = frame:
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
    frame:
      expanded = !expanded
      statusLine.expandedView = expanded
      statusLine.refresh()
      info(viewNote)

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
            alerts.touch()
            blankLine()
            popupDepth -= 1
            statusLine.waitingFor = outer
            statusLine.refreshTitle()
            if popupDepth == 0 then
              tool.release()
              processLog.flush()

  /** End the open pop-up as if the user had left it: its question was withdrawn. The next
    * pop-up opens only after [[clearDismissal]]. */
  def dismissPopup(): Unit = dismissed.set(true)
  def clearDismissal(): Unit = dismissed.set(false)

  /** Choose one action, optionally ticking the checkbox below the actions. */
  def chooseWithToggle(title: String, options: List[String], toggle: String): Option[(Int, Boolean)] =
    if plain || options.isEmpty then None
    else popupBlock("question", title)(dialogs.menuWithToggle(title, options, toggle))

  /** Single-choice popup opening on `initial`; returns the chosen index, or `None` if dismissed
    * or when menus are unavailable. */
  def chooseIndex(title: String, options: List[String], initial: Int = 0, escape: String = "back"): Option[Int] =
    if plain || options.isEmpty then None
    else
      popupBlock("question", title):
        dialogs.menuIndex(title, options, escape = escape, initial)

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
  def askPermission(req: PermissionRequest): Decision =
    askPermissionAnswer(req).decision

  def askPermissionAnswer(req: PermissionRequest): PermissionDecision =
    val summary = s"${req.title} (${req.details.mkString(", ")})"
    popupBlock("permission", summary):
      alerts.alert(s"Permission needed: $summary")
      val countdown = req.timeoutSeconds.filter(_ > 0).map(s => Countdown(s.seconds))
      statusLine.withOperation("waiting for permission")(dialogs.permissionAnswer(req, countdown))

  /** Ask the user to approve creating or updating a project skill, with full content/diff preview. */
  def confirmSkill(preview: SkillRequest): Decision =
    val verb = if preview.isUpdate then "Update" else "Create"
    val summary = s"$verb project skill /${preview.name} (${preview.displayDir})"
    popupBlock("permission", summary):
      alerts.alert(s"Skill approval needed: $summary")
      val countdown = preview.timeoutSeconds.filter(_ > 0).map(s => Countdown(s.seconds))
      statusLine.withOperation("waiting for skill approval")(dialogs.confirmSkill(preview, countdown))

  /** A yes/no question from the app itself (see [[Dialogs.confirm]]). */
  def confirm(question: String): Boolean = popupBlock("question", question)(dialogs.confirm(question))

  /** Ask for a secret such as an API key (see [[Dialogs.secret]]). */
  def askSecret(question: String): Option[String] = popupBlock("auth", question)(dialogs.secret(question))

  /** Ask for a line of text in setup (see [[Dialogs.text]]). */
  def askText(question: String): Option[String] = popupBlock("question", question)(dialogs.text(question))

  /** Ask the user a question on behalf of the agent (see [[Dialogs.answer]]). */
  def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
    popupBlock("question", question):
      alerts.alert(s"Question: $question")
      statusLine.withOperation("waiting for your answer")(dialogs.answer(question, options, multiple))

  // ── TODO panel ────────────────────────────────────────────────────

  def showTodos(todos: List[TodoItem]): Unit = todoView.record(todos)

  def resetTodos(todos: List[TodoItem] = Nil): Unit = todoView.reset(todos)

  def showTodosNow(todos: List[TodoItem]): Unit = prompt.above(todoView.showNow(todos))

  // ── input ─────────────────────────────────────────────────────────

  /** Read one input; `None` on EOF (Ctrl-D). Ctrl-C clears it. Keys typed
    * during the previous turn are pre-filled. The input may span lines (a
    * pasted block, Shift+Enter or `\`+Enter, a `/run` with brackets still
    * open: [[Continuation]]); the trailing empty line that submits is removed.
    * [[wake]] ends it early. */
  def readInput(promptText: String): Option[Tui.Input] = readBuffer(promptText).map:
    case Tui.Input.Sent(text, images) => Tui.Input.Sent(text.stripTrailing, images)
    case woken => woken

  /** Read a block of code: Enter adds a line until one is left empty, which
    * submits the block (without that line); `None` on EOF or when a turn ended the read. */
  def readBlock(promptText: String): Option[String] =
    prompt.blockMode = true
    try
      readBuffer(promptText).flatMap:
        case Tui.Input.Sent(text, _) => Some(text.stripTrailing)
        case Tui.Input.Woken(_) => None
    finally prompt.blockMode = false

  /** Draft text queued for the next prompt before any turn type-ahead. */
  private val nextDraft = StateRef("")

  /** How many spawned processes and monitors are live, for the footer. */
  def backgroundChanged(processes: Int, monitors: Int): Unit = frame:
    if statusLine.background != (processes, monitors) then
      statusLine.background = (processes, monitors)
      statusLine.refresh()

  /** Ctrl-C at the main prompt, where it otherwise only clears the line. */
  @volatile var onPromptInterrupt: () => Unit = () => ()

  /** Interrupt the active prompt read when a server turn or dialog needs the terminal. */
  def wake(): Unit = prompt.wake()
  /** Clear a pending [[wake]] that was not consumed by a prompt read. */
  def clearWake(): Unit = prompt.clearWake()

  /** Queue `text` as the initial draft for the next prompt. */
  def draft(text: String): Unit =
    nextDraft.update(cur => List(cur, text).filter(_.nonEmpty).mkString("\n"))

  private def readBuffer(promptText: String): Option[Tui.Input] =
    // Separate queued drafts by a newline, matching how steering messages are joined.
    val typed = List(nextDraft.getAndSet(""), keys.takeTypeAhead()).filter(_.nonEmpty).mkString("\n")
    frame:
      statusLine.draft = ""
      statusLine.refresh()
    @tailrec def read(typed: String): Option[Tui.Input] =
      prompt.read(styled(promptText, Cyan, Bold), typed) match
        case Outcome.Line(line) =>
          val (text, images) = prompt.extractPastedImages(line)
          Some(Tui.Input.Sent(text, images))
        case Outcome.Woken(partial) =>
          val (text, images) = prompt.extractPastedImages(partial, keepChips = false)
          if !prompt.blockMode then keys.continueWith(text)
          Some(Tui.Input.Woken(images))
        case Outcome.Interrupted if prompt.blockMode => None
        case Outcome.Interrupted =>
          onPromptInterrupt()
          read("")
        case Outcome.Eof => None
    try read(typed)
    finally alerts.touch()

  /** Offer `text` as the predicted next message: ghost text at the prompt,
    * redrawn at once if the user is already at it. `None` withdraws it. */
  def suggest(text: Option[String]): Unit =
    // Model-generated text: strip terminal control before it is drawn as ghost text
    // (and, on Tab/→, inserted into the input buffer), like every other model output.
    prompt.suggestion = if plain then None else text.map(t => Ansi.sanitize(t.trim)).filter(_.nonEmpty)
    if !plain then prompt.redisplay()

  def close(): Unit = if closed.compareAndSet(false, true) then
    def step(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    step(screen.stopSpinner())
    step(keys.stop())
    step(alerts.close())
    step(statusLine.close())
    step(terminal.close())

object Tui:
  /** How the prompt's read ended. */
  enum Input:
    /** The user sent `text` with the images pasted into it. */
    case Sent(text: String, images: List[ImageInfo] = Nil)
    /** A turn started; `images` were pasted into the text typed so far. */
    case Woken(images: List[ImageInfo])

  /** The mode in which nothing is changed or run, and the one that allows everything. */
  private[atc] val ReadOnlyMode = "read-only"
  private[atc] val FullMode = "full"

  /** The texts a tool call sent beside its code. */
  private[atc] def texts(sent: List[ToolText]): List[(String, String)] =
    sent.map(text => text.name -> text.content.getOrElse(""))

  /** How much of a monitor's message the window shows; the model reads all of it. */
  private val MonitorShownChars = 500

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

  /** Semantic color for a mode's name (ignoring any trailing status tags like `auto-reject`). */
  private[ui] def modeColor(mode: String): Option[Int] = mode.takeWhile(_ != ' ') match
    case ReadOnlyMode => Some(Green)
    case "local" => Some(Cyan)
    case FullMode => Some(Yellow)
    case _ => None

  /** One span of an inline diff line: unchanged text, an addition (`+ `), or a removal (`- `). */
  enum DiffSpan(val text: String):
    case Plain(value: String) extends DiffSpan(value)
    case Added(value: String) extends DiffSpan("+ " + value)
    case Removed(value: String) extends DiffSpan("- " + value)

  object DiffSpan:
    def of(span: WireSpan): DiffSpan = span.kind match
      case "added" => Added(span.text.stripPrefix("+ "))
      case "removed" => Removed(span.text.stripPrefix("- "))
      case _ => Plain(span.text)

  private[ui] def formatDiffLine(spans: List[DiffSpan], style: (String, Int) => String): String =
    val line = spans.map: span =>
      val text = Ansi.sanitizeInline(span.text)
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
