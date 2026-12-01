package atc.ui

import atc.TextFiles
import atc.agent.TurnOutcome

import org.jline.terminal.{Size, Terminal}
import org.jline.utils.{AttributedString, InfoCmp, Status}

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.jdk.CollectionConverters.*

/** The footer (JLine `Status`), the window title, and the program status. The footer shows
  * what the turn is doing, an unsent correction, or the keys a pop-up takes; between turns
  * it shows the mode, model, directory, live processes and monitors, and an expanded-view
  * indicator on the left, with context usage right-aligned at the right edge (and retained
  * during turns). The title is `atc · <directory>`, or the name `/title` gave the tab,
  * marked while a turn runs (`●`) or a pop-up waits during one (`?`), so a tab that needs
  * the user stands out. The terminal's own title is saved first (xterm's title stack) and
  * restored by `close`. Inside tmux the title also names the `window`, which is what tmux
  * shows. The program status (OSC 7501) says the same to terminals that track it:
  * `working`, `blocked` on a pop-up, then `done`, `error` or `idle` when the turn ends.
  *
  * Updates run with the screen's lock held and redraw only what changed. */
private[ui] final class StatusLine(
  screen: Screen,
  busy: () => Boolean,
  popupOpen: () => Boolean,
  queuedInputs: () => Int,
  window: Option[TmuxWindow] = None,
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
  private var footerSize = (0, 0)
  private var lastFooter = ""
  private var context = ""
  private var contextFields: Option[(mode: String, model: String, directory: String)] = None
  /** The tab's name; `None` leaves the title alone (config `terminalTitle`, and before it is read). */
  private var titleBase: Option[String] = None
  private var titlePushed = false
  private var lastTitle = ""
  /** The program status between turns: `idle` until a turn ends. */
  private var resting: StatusLine.Program = ("idle", "", "")
  private var lastStatus: StatusLine.Program = ("", "", "")
  @volatile private var closed = false
  @volatile private var turnStarted = 0L
  /** What the turn is doing ("reasoning", "running Scala"). */
  @volatile var operation = "ready"
  /** A correction typed during the turn and not sent yet. */
  @volatile var draft = ""
  /** The keys the open menu or answer field takes; shown instead of everything else. */
  @volatile private var hint = ""
  /** How many spawned processes and monitors are live. */
  @volatile var background: (processes: Int, monitors: Int) = (0, 0)
  /** Current conversation context usage, right-aligned in the footer once non-zero. */
  @volatile var contextUsage: Option[(tokens: Long, window: Option[Int])] = None
  /** Whether expanded view (`Ctrl-O`) is active. */
  @volatile var expandedView: Boolean = false
  /** What the open pop-up waits for, as the program status `kind` and message. */
  @volatile var waitingFor: (kind: String, message: String) = ("question", "")

  footer.foreach: status =>
    status.setBorder(false)
    // Reserve the footer before writing content; growing it later scrolls the first lines away.
    StatusLine.draw(terminal, status, "")

  /** Whether there is a footer to show progress in (otherwise a spinner line shows it). */
  def shown: Boolean = footer.isDefined

  /** What the footer shows between turns: a plain label. */
  def setContext(label: String): Unit =
    context = label
    contextFields = None
    refresh()

  /** What the footer shows between turns: the mode, model and directory, styled individually. */
  def setContext(mode: String, model: String, directory: String): Unit =
    context = s"$mode ${g.dot} $model ${g.dot} $directory"
    contextFields = Some((mode, model, directory))
    refresh()

  /** Name the tab `title`; `None` leaves the terminal's title and the tmux window's name alone. */
  def setTitle(title: Option[String]): Unit =
    titleBase = title
    refresh()

  /** A turn starts: the elapsed time counts from now. */
  def beginTurn(): Unit =
    turnStarted = System.nanoTime()
    operation = "starting turn"
    refresh()

  def setOperation(label: String): Unit =
    if operation != label then
      operation = label
      refresh()

  def withOperation[A](label: String)(body: => A): A = showing(operation, operation = _, label)(body)

  def withHint[A](keys: String)(body: => A): A = showing(hint, hint = _, keys)(body)

  /** Run `body` with the footer field that `set` changes showing `value`, then what it held before. */
  private def showing[A](current: String, set: String => Unit, value: String)(body: => A): A =
    def show(text: String): Unit = screen.synchronized:
      set(text)
      refresh()
    show(value)
    try body
    finally show(current)

  /** Redraw the window title and send the program status where they changed. */
  def refreshTitle(): Unit = if !plain && !closed then
    val waiting = busy() && popupOpen()
    val marker = if waiting then "? " else if busy() then s"${g.bullet} " else ""
    val title = titleBase
      .map(base => Ansi.sanitize(marker + base).replace('\n', ' ').replace('\t', ' '))
      .filter(_ != lastTitle)
    val status: StatusLine.Program =
      if waiting then ("blocked", waitingFor.kind, waitingFor.message)
      else if busy() then ("working", "", operation)
      else resting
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
  def turnEnded(result: Option[(TurnOutcome, String)]): Unit =
    resting = result match
      case Some((TurnOutcome.Finished, summary)) => ("done", "", summary)
      case Some((TurnOutcome.Interrupted, _)) | None => ("idle", "", "")
      case Some((_, summary)) => ("error", "", summary)

  /** Redraw the title and the footer where they changed; the footer also after a resize,
    * at the size the screen measured when the terminal said it changed. */
  def refresh(): Unit =
    refreshTitle()
    if !closed then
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
  def redraw(): Unit =
    footer.foreach(_.reset())
    footerSize = (0, 0)
    lastFooter = ""
    refresh()

  private def clean(text: String): String = Ansi.sanitize(text).replace('\n', ' ').replace('\t', ' ')

  private def sep(useStyle: Boolean): String =
    val raw = s" ${g.dot} "
    if useStyle then screen.styled(raw, Ansi.Dim) else raw

  private def formatContext(useStyle: Boolean): String =
    contextFields match
      case Some((mode, model, directory)) =>
        val cleanMode = clean(mode)
        val cleanModel = clean(model)
        val cleanDir = clean(directory)
        if !useStyle then s"$cleanMode ${g.dot} $cleanModel ${g.dot} $cleanDir"
        else
          val s = sep(useStyle = true)
          val styledMode = Tui.modeColor(cleanMode).fold(cleanMode)(screen.styled(cleanMode, _))
          val styledModel = screen.styled(cleanModel, Ansi.Cyan)
          val styledDir = screen.styled(cleanDir, Ansi.Dim)
          s"$styledMode$s$styledModel$s$styledDir"
      case None => clean(context)

  private def contextBadge(useStyle: Boolean): String =
    contextUsage match
      case Some((tokens, Some(w))) if tokens > 0 && w > 0 =>
        val pct = ((tokens * 100L + w / 2) / w).max(0L)
        val text = s"$pct% ctx"
        if !useStyle then text
        else if pct >= 90 then screen.styled(text, Ansi.Red, Ansi.Bold)
        else if pct >= 70 then screen.styled(text, Ansi.Yellow)
        else screen.styled(text, Ansi.Green)
      case Some((tokens, None)) if tokens > 0 =>
        val text = s"~${Format.count(tokens)} ctx"
        if useStyle then screen.styled(text, Ansi.Dim) else text
      case _ => ""

  private def expandedBadge(useStyle: Boolean): String =
    if !expandedView then ""
    else
      val text = if useStyle then screen.styled("expanded", Ansi.Dim) else "expanded"
      s"${sep(useStyle)}$text"

  /** Place `right` flush at the right edge of the footer (`width - 1` cells), truncating
    * `left` first when needed so the right badge stays visible whenever room permits. */
  private def placeRight(left: String, right: String): String =
    if right.isEmpty then left
    else
      val room = width - 1
      val rightWidth = Screen.displayWidth(right)
      val minGap = 2
      val leftBudget = room - rightWidth - minGap
      if leftBudget < 4 then left
      else
        val fittedLeft = screen.fit(left, rightWidth + minGap)
        val pad = (room - Screen.displayWidth(fittedLeft) - rightWidth).max(minGap)
        fittedLeft + (" " * pad) + right

  private[ui] def label: String = formatLabel(useStyle = false)

  private[ui] def renderedLabel: String = formatLabel(useStyle = true)

  private def formatLabel(useStyle: Boolean): String =
    val s = sep(useStyle)
    val elapsedText = if busy() then Format.duration((System.nanoTime() - turnStarted) / 1e9) else ""
    val elapsed =
      if elapsedText.isEmpty then ""
      else if useStyle then s" ${screen.styled(elapsedText, Ansi.Dim)}"
      else s" $elapsedText"
    val queued = queuedInputs()
    val waiting =
      if queued <= 0 then ""
      else
        val text = s"${Format.plural(queued, "message")} queued"
        s"$s${if useStyle then screen.styled(text, Ansi.Yellow) else text}"
    val (processes, monitors) = background
    val live = List(
      Option.when(processes > 0)(Format.plural(processes, "process", "processes")),
      Option.when(monitors > 0)(Format.plural(monitors, "monitor")),
    ).flatten.map(count => s"$s${if useStyle then screen.styled(count, Ansi.Magenta) else count}").mkString
    val ctx = contextBadge(useStyle)
    val exp = expandedBadge(useStyle)
    val ctxText = formatContext(useStyle)
    if hint.nonEmpty then clean(hint)
    else if draft.nonEmpty then
      val snippet = TextFiles.takeRightChars(clean(draft), (width - 38).max(10))
      if !useStyle then s"Update: $snippet ${g.dot} Enter send ${g.dot} Esc clear$waiting"
      else
        s"${screen.styled("Update:", Ansi.Cyan, Ansi.Bold)} $snippet$s" +
          s"${screen.styled("Enter", Ansi.Cyan)} ${screen.styled("send", Ansi.Dim)}$s" +
          s"${screen.styled("Esc", Ansi.Cyan)} ${screen.styled("clear", Ansi.Dim)}$waiting"
    else if busy() then
      val step = Math.floorMod((System.nanoTime() - turnStarted) / 100_000_000L, g.spinner.length.toLong).toInt
      val rawFrame = g.spinner(step)
      val frame = if useStyle then screen.styled(rawFrame, Ansi.Cyan, Ansi.Bold) else rawFrame
      val left =
        s"$frame ${TextFiles.takeChars(clean(operation), (width / 2).max(20))}$elapsed$waiting$s$ctxText$live$exp"
      placeRight(left, ctx)
    else placeRight(s"$ctxText$live$exp", ctx)

  /** Restore the terminal's title and the tmux window's name, clear the program status and
    * take the footer down; later updates draw nothing. */
  def close(): Unit =
    closed = true
    window.foreach(_.close())
    screen.synchronized:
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
