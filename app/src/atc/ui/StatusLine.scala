package atc.ui

import atc.TextFiles
import atc.agent.{StreamRate, TurnOutcome}
import atc.concurrent.StateRef

import org.jline.terminal.{Size, Terminal}
import org.jline.utils.{AttributedString, InfoCmp, Status}

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.jdk.CollectionConverters.*

/** The footer (JLine `Status`), the window title, and the program status. The footer shows
  * what the turn is doing, an unsent correction, or the keys a pop-up takes; between turns
  * it shows the mode, model, directory, live processes and monitors, and an expanded-view
  * indicator on the left, with context usage on the right alongside the live streaming
  * speed during turns. The title is `atc · <directory>`, or the name `/title` gave the tab,
  * marked while a turn runs (`●`) or a pop-up waits during one (`?`), so a tab that needs
  * the user stands out. The terminal's own title is saved first (xterm's title stack) and
  * restored by `close`. Inside tmux the title also names the `window`, which is what tmux
  * shows. The program status (OSC 7501) says the same to terminals that track it:
  * `working`, `blocked` on a pop-up, then `done`, `error` or `idle` when the turn ends.
  *
  * Updates run under `screen`'s lock and redraw only what changed. */
private[ui] final class StatusLine(
  screen: Screen,
  busy: () => Boolean,
  popupOpen: () => Boolean,
  queuedInputs: () => Int,
  window: Option[TmuxWindow] = None,
  streamRate: StreamRate = StreamRate(),
):
  import screen.{g, plain, terminal, width}

  /** JLine hands out a status on any terminal but draws it only where the terminal can set a
    * scroll region and move the cursor, a check it keeps to itself; elsewhere the spinner line
    * shows progress instead. */
  private val footer =
    val capable = StatusLine.FooterCapabilities.forall(terminal.getStringCapability(_) != null)
    val size = terminal.getSize
    val validSize = size != null && size.getRows > 0 && size.getRows < 1000 &&
      size.getColumns > 0 && size.getColumns < 1000
    if plain || !capable || !validSize then None else Option(Status.getStatus(terminal))
  // Physical terminal diff cache, owned strictly by `screen`'s lock.
  private var footerSize = (0, 0)
  private var lastFooter = ""
  private var titlePushed = false
  private var lastTitle = ""
  private var lastStatus: StatusLine.Program = ("", "", "")

  // Coherent immutable status model updated atomically; readers see one snapshot.
  private val state = StateRef(StatusLine.ViewState())

  def operation: String = state.get.operation
  def operation_=(value: String): Unit = state.update(_.copy(operation = value))

  def draft: String = state.get.draft
  def draft_=(value: String): Unit = state.update(_.copy(draft = value))

  def background: (processes: Int, monitors: Int) = state.get.background
  def background_=(value: (processes: Int, monitors: Int)): Unit = state.update(_.copy(background = value))

  def contextUsage: Option[(tokens: Long, window: Option[Int])] = state.get.contextUsage
  def contextUsage_=(value: Option[(tokens: Long, window: Option[Int])]): Unit =
    state.update(_.copy(contextUsage = value))

  def expandedView: Boolean = state.get.expandedView
  def expandedView_=(value: Boolean): Unit = state.update(_.copy(expandedView = value))

  def waitingFor: (kind: String, message: String) = state.get.waitingFor
  def waitingFor_=(value: (kind: String, message: String)): Unit = state.update(_.copy(waitingFor = value))

  footer.foreach: status =>
    status.setBorder(false)
    // Reserve the footer before writing content; growing it later scrolls the first lines away.
    StatusLine.draw(terminal, status, "")

  /** Whether there is a footer to show progress in (otherwise a spinner line shows it). */
  def shown: Boolean = footer.isDefined

  def terminalTitle: Boolean = state.get.showTerminalTitle
  def terminalTitle_=(on: Boolean): Unit = screen.withLock:
    state.update(_.copy(showTerminalTitle = on).withSyncedTitle)
    refresh()

  def currentDirectoryTitle: String = state.get.directoryTitle
  def customTitle: Option[String] = state.get.givenTitle

  /** `/title` and the agent's `setTitle`: name the terminal tab `name` until the session ends,
    * or give it its own name back (empty). Returns the active title, or `None` when disabled. */
  def nameTab(name: String): Option[String] = screen.withLock:
    val next = state.updateAndGet(_.copy(givenTitle = Some(Notifier.clean(name)).filter(_.nonEmpty)).withSyncedTitle)
    refresh()
    Option.when(next.showTerminalTitle && !plain)(next.givenTitle.getOrElse(next.directoryTitle))

  /** What the footer shows between turns: a plain label. */
  def setContext(label: String): Unit = screen.withLock:
    state.update(_.copy(context = label, contextFields = None))
    refresh()

  /** What the footer shows between turns: the mode, model and directory, styled individually. */
  def setContext(mode: String, model: String, directory: String): Unit = screen.withLock:
    state.update: s =>
      s.copy(
        context = s"$mode ${g.dot} $model ${g.dot} $directory",
        contextFields = Some((mode, model, directory)),
        directoryTitle = s"atc ${g.dot} $directory",
      ).withSyncedTitle
    refresh()

  /** Name the tab `title`; `None` leaves the terminal's title and the tmux window's name alone. */
  def setTitle(title: Option[String]): Unit = screen.withLock:
    state.update(_.copy(titleBase = title))
    refresh()

  /** A turn starts: the elapsed time counts from now. */
  def beginTurn(): Unit = screen.withLock:
    state.update(_.copy(turnStarted = System.nanoTime(), operation = "starting turn"))
    refresh()

  def setOperation(label: String, delta: String = ""): Unit = screen.withLock:
    val sampled = streamRate.record(delta)
    val changed = state.modify: s =>
      if s.operation == label then (s, false) else (s.copy(operation = label), true)
    if changed || sampled.nonEmpty then refresh()

  def endStream(): Unit = screen.withLock:
    val visible = streamRate.current.nonEmpty
    streamRate.reset()
    if visible then refresh()

  def withOperation[A](label: String)(body: => A): A =
    showing(_.operation, (s, v) => s.copy(operation = v), label)(body)

  def withHint[A](keys: String)(body: => A): A =
    showing(_.hint, (s, v) => s.copy(hint = v), keys)(body)

  /** Run `body` with the footer field that `set` changes showing `value`, then what it held before. */
  private def showing[A](
    get: StatusLine.ViewState => String,
    set: (StatusLine.ViewState, String) => StatusLine.ViewState,
    value: String,
  )(body: => A): A =
    val previous = screen.withLock:
      val old = state.modify(s => (set(s, value), get(s)))
      refresh()
      old
    try body
    finally screen.withLock:
        state.update(set(_, previous))
        refresh()

  /** Redraw the window title and send the program status where they changed. */
  def refreshTitle(): Unit = screen.withLock:
    val s = state.get
    if !plain && !s.closed then
      val waiting = busy() && popupOpen()
      val marker = if waiting then "? " else if busy() then s"${g.bullet} " else ""
      val title = s.titleBase
        .map(base => Ansi.sanitizeInline(marker + base))
        .filter(_ != lastTitle)
      val status: StatusLine.Program =
        if waiting then ("blocked", s.waitingFor.kind, s.waitingFor.message)
        else if busy() then ("working", "", s.operation)
        else s.resting
      if title.isDefined || status != lastStatus then
        title.foreach: name =>
          if !titlePushed then
            screen.writeStyle(s"${Ansi.Esc}[22;0t")
            titlePushed = true
          screen.writeStyle(s"${Ansi.Esc}]0;$name${Ansi.Bel}")
          window.foreach(_.rename(name))
          lastTitle = name
        if status != lastStatus then
          screen.writeStyle(StatusLine.programStatus(status.state, status.kind, status.message))
        lastStatus = status
        screen.flush()

  /** Report how a turn ended until the next one starts: `done` with `summary` when it
    * finished, `error` when it stopped otherwise, `idle` after an interruption or for
    * work that is not a turn (`None`). */
  def turnEnded(result: Option[(TurnOutcome, String)]): Unit = screen.withLock:
    val nextResting: StatusLine.Program = result match
      case Some((TurnOutcome.Finished, summary)) => ("done", "", summary)
      case Some((TurnOutcome.Interrupted, _)) | None => ("idle", "", "")
      case Some((_, summary)) => ("error", "", summary)
    state.update(_.copy(resting = nextResting))

  /** Redraw the title and the footer where they changed; the footer also after a resize,
    * at the size the screen measured when the terminal said it changed. */
  def refresh(): Unit = screen.withLock:
    refreshTitle()
    if !state.get.closed then
      footer.foreach: status =>
        val dimensions = (width, screen.height)
        val resized = dimensions != footerSize
        if resized then
          status.resize(Size.of(width, screen.height))
          footerSize = dimensions
        val text = screen.fit(renderedLabel, 0)
        if resized || text != lastFooter then
          screen.flush()
          StatusLine.draw(terminal, status, text)
          lastFooter = text

  /** Draw the footer again from nothing, after the screen was cleared under it. */
  def redraw(): Unit = screen.withLock:
    footer.foreach(_.reset())
    footerSize = (0, 0)
    lastFooter = ""
    refresh()

  private def sep: String = screen.styled(s" ${g.dot} ", Ansi.Dim)

  private def formatContext(s: StatusLine.ViewState): String =
    s.contextFields match
      case Some((mode, model, directory)) =>
        val cleanMode = Ansi.sanitizeInline(mode)
        val cleanModel = Ansi.sanitizeInline(model)
        val cleanDir = Ansi.sanitizeInline(directory)
        val styledMode = Tui.modeColor(cleanMode).fold(cleanMode)(screen.styled(cleanMode, _))
        val styledModel = screen.styled(cleanModel, Ansi.Cyan)
        val styledDir = screen.styled(cleanDir, Ansi.Dim)
        s"$styledMode$sep$styledModel$sep$styledDir"
      case None => Ansi.sanitizeInline(s.context)

  private def contextBadge(s: StatusLine.ViewState): String =
    s.contextUsage match
      case Some((tokens, Some(w))) if tokens > 0 && w > 0 =>
        val pct = Format.percent(tokens, w)
        val text = s"$pct% ctx"
        if pct >= 90 then screen.styled(text, Ansi.Red, Ansi.Bold)
        else if pct >= 70 then screen.styled(text, Ansi.Yellow)
        else screen.styled(text, Ansi.Green)
      case Some((tokens, None)) if tokens > 0 =>
        screen.styled(s"~${Format.count(tokens)} ctx", Ansi.Dim)
      case _ => ""

  private def expandedBadge(s: StatusLine.ViewState): String =
    if s.expandedView then s"$sep${screen.styled("expanded", Ansi.Dim)}" else ""

  /** Keep context at the right edge, dropping speed first if the badges won't fit. */
  private def placeRight(left: String, ctx: String, speed: Option[Long] = None): String =
    val right = speed match
      case Some(rate) => screen.styled(s"$rate tok/s", Ansi.Dim) + (if ctx.isEmpty then "" else sep + ctx)
      case None => ctx
    if right.isEmpty then left
    else
      val room = width - 1
      val rightWidth = Screen.displayWidth(right)
      val minGap = 2
      val leftBudget = room - rightWidth - minGap
      if leftBudget < 4 then
        if speed.nonEmpty then placeRight(left, ctx) else left
      else
        val fittedLeft = screen.fit(left, rightWidth + minGap)
        val pad = (room - Screen.displayWidth(fittedLeft) - rightWidth).max(minGap)
        fittedLeft + (" " * pad) + right

  private[ui] def label: String = Ansi.Sgr.replaceAllIn(renderedLabel, "")

  private[ui] def renderedLabel: String = screen.withLock:
    val s = state.get
    if s.hint.nonEmpty then Ansi.sanitizeInline(s.hint)
    else
      def waitingText: String =
        val queued = queuedInputs()
        if queued <= 0 then ""
        else s"$sep${screen.styled(s"${Format.plural(queued, "message")} queued", Ansi.Yellow)}"
      if s.draft.nonEmpty then
        val snippet = TextFiles.takeRightChars(Ansi.sanitizeInline(s.draft), (width - 38).max(10))
        s"${screen.styled("Update:", Ansi.Cyan, Ansi.Bold)} $snippet$sep" +
          s"${screen.styled("Enter", Ansi.Cyan)} ${screen.styled("send", Ansi.Dim)}$sep" +
          s"${screen.styled("Esc", Ansi.Cyan)} ${screen.styled("clear", Ansi.Dim)}$waitingText"
      else
        val (processes, monitors) = s.background
        val live = List(
          Option.when(processes > 0)(Format.plural(processes, "process", "processes")),
          Option.when(monitors > 0)(Format.plural(monitors, "monitor")),
        ).flatten.map(count => s"$sep${screen.styled(count, Ansi.Magenta)}").mkString
        val ctx = contextBadge(s)
        val exp = expandedBadge(s)
        val ctxText = formatContext(s)
        if busy() then
          val now = System.nanoTime()
          val elapsed = s" ${screen.styled(Format.duration((now - s.turnStarted) / 1e9), Ansi.Dim)}"
          val step = Math.floorMod((now - s.turnStarted) / 100_000_000L, g.spinner.length.toLong).toInt
          val frame = screen.styled(g.spinner(step), Ansi.Cyan, Ansi.Bold)
          val left =
            s"$frame ${TextFiles.takeChars(Ansi.sanitizeInline(s.operation), (width / 2).max(20))}$elapsed$waitingText$sep$ctxText$live$exp"
          placeRight(left, ctx, streamRate.current)
        else placeRight(s"$ctxText$live$exp", ctx)

  /** Restore the terminal's title and the tmux window's name, clear the program status and
    * take the footer down; later updates draw nothing. */
  def close(): Unit =
    state.update(_.copy(closed = true))
    window.foreach(_.close())
    screen.withLock:
      if !plain then
        if titlePushed then
          screen.writeStyle(s"${Ansi.Esc}[23;0t")
          titlePushed = false
        screen.writeStyle(s"${Ansi.Esc}]7501;state=clear${Ansi.Bel}")
      screen.flush()
      footer.foreach: status =>
        status.hide()
        status.close()
        terminal.writer().flush()

private[ui] object StatusLine:
  /** What JLine's `Status` needs to draw (its constructor's `supported` check). */
  private val FooterCapabilities = List(
    InfoCmp.Capability.change_scroll_region,
    InfoCmp.Capability.save_cursor,
    InfoCmp.Capability.restore_cursor,
    InfoCmp.Capability.cursor_address,
  )

  /** A Program Status Protocol report's fields. */
  private type Program = (state: String, kind: String, message: String)

  /** Immutable snapshot of all status-line view state. */
  private final case class ViewState(
    context: String = "",
    contextFields: Option[(mode: String, model: String, directory: String)] = None,
    showTerminalTitle: Boolean = true,
    directoryTitle: String = "atc",
    givenTitle: Option[String] = None,
    titleBase: Option[String] = None,
    resting: Program = ("idle", "", ""),
    closed: Boolean = false,
    turnStarted: Long = 0L,
    operation: String = "ready",
    draft: String = "",
    hint: String = "",
    background: (processes: Int, monitors: Int) = (0, 0),
    contextUsage: Option[(tokens: Long, window: Option[Int])] = None,
    expandedView: Boolean = false,
    waitingFor: (kind: String, message: String) = ("question", ""),
  ):
    def withSyncedTitle: ViewState =
      copy(titleBase = Option.when(showTerminalTitle)(givenTitle.getOrElse(directoryTitle)))

  /** A Program Status Protocol report (OSC 7501): `key=value` pairs, the message on one
    * line and Base64-encoded. Terminals without the protocol ignore it. */
  private[ui] def programStatus(state: String, kind: String, message: String): String =
    val text = Base64.getEncoder.nn.encodeToString(Notifier.clean(message).getBytes(UTF_8)).nn
    List("state" -> state, "kind" -> kind, "app" -> "atc", "msg" -> text)
      .collect { case (key, value) if value.nonEmpty => s"$key=$value" }
      .mkString(s"${Ansi.Esc}]7501;", ":", Ansi.Bel)

  /** Draw the one-line footer and flush it. JLine's `Status.update` flushes the text itself
    * but leaves the closing synchronized-update sequence (`ESC[?2026l`) in the buffered
    * writer, and a terminal honoring DEC mode 2026 (xterm.js/VS Code, iTerm2, kitty, Ghostty,
    * WezTerm) keeps rendering frozen until something else flushes: each footer repainted
    * from the input-poll clock would stall the whole window for up to a poll interval. */
  private[ui] def draw(terminal: Terminal, status: Status, text: String): Unit =
    status.update(List(AttributedString.fromAnsi(text).nn).asJava)
    terminal.writer().flush()
