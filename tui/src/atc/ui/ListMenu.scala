package atc.ui

import atc.Letters.lowerCase
import Ansi.{Bold, Cyan, Dim}

/** Keyboard event decoded from raw terminal input for menu navigation. */
private[ui] enum MenuKey:
  case Up, Down, PageUp, PageDown, Home, End, Enter, Space, Backspace, Escape, Cancel, FocusIn, FocusOut, Ignore
  /** The start and end of a bracketed paste. */
  case PasteStart, PasteEnd
  case Text(text: String)

private[ui] object MenuKey:
  /** The key that starts with `first`; `next` reads a following byte with a short timeout,
    * which tells an escape sequence from a lone Esc. */
  def decode(first: Int, next: () => Int): MenuKey = first match
    case '\r' | '\n' => Enter
    case ' ' => Space
    case 127 | 8 => Backspace
    case 3 | 4 => Cancel // Ctrl-C, Ctrl-D
    case 16 => Up // Ctrl-P
    case 14 => Down // Ctrl-N
    case 27 =>
      KeyReader.readEscapeSequence(next) match
        case "" => Escape
        case "\u0003" => Cancel
        case "[A" | "OA" => Up
        case "[B" | "OB" => Down
        case "[5~" => PageUp
        case "[6~" => PageDown
        case "[H" | "OH" | "[1~" | "[7~" => Home
        case "[F" | "OF" | "[4~" | "[8~" => End
        case "[I" => FocusIn
        case "[O" => FocusOut
        case "[200~" => PasteStart
        case "[201~" => PasteEnd
        case _ => Ignore
    case c if c >= 32 && Character.isValidCodePoint(c) && !Character.isISOControl(c) =>
      Text(String(Character.toChars(c)))
    case _ => Ignore

/** What a menu shows and where its cursor is, apart from the terminal: a single choice or
  * ticks, a filter typed over a long list, and the window of rows in view. Ticks belong to
  * items, so they survive a change of filter, and the items ticked at first are listed
  * first, so a long list opens on what is chosen. */
private[ui] final class MenuState(
  val labels: IndexedSeq[String],
  val multi: Boolean,
  initial: Int,
  ticked: Set[Int],
  val toggleLast: Boolean = false,
):
  /** The checkbox is independent of the action selected with the arrow keys. */
  val actionCount: Int = if toggleLast then labels.size - 1 else labels.size
  /** A list longer than a window is filtered by typing. */
  val filterable: Boolean = actionCount > MenuState.MaxRows
  /** Short single-choice menus expose 1..N number hotkeys. */
  val numbered: Boolean = !multi && !filterable && labels.size >= 2 && labels.size <= 9
  private val lowerLabels: IndexedSeq[String] = labels.map(_.lowerCase)
  private val validTicked: Set[Int] = ticked.filter(labels.indices.contains)
  private val order: IndexedSeq[Int] =
    if multi then labels.indices.filter(validTicked) ++ labels.indices.filterNot(validTicked) else 0 until actionCount
  private var query = ""
  private var shown: IndexedSeq[Int] = order
  /** The cursor, as a position in `shown`. */
  private var at = initial.max(0).min((actionCount - 1).max(0))
  /** First index in the visible window; `-1` until the initial layout centers the cursor. */
  private var first = -1
  var checked: Set[Int] = validTicked

  def filter: String = query
  def matches: IndexedSeq[Int] = shown
  /** The item under the cursor, if any matches. */
  def current: Option[Int] = shown.lift(at)
  /** The checkbox keeps its numeric shortcut even though it isn't a selectable action. */
  def hotkey(text: String): Option[Int] =
    if numbered && text.length == 1 && text.head >= '1' && text.head <= '9' then labels.indices.lift(text.head - '1')
    else None

  /** Act on `key`, with `page` rows in view. */
  def apply(key: MenuKey, page: Int): MenuState.Outcome =
    import MenuKey.*
    import MenuState.Outcome.*
    def move(to: Int): MenuState.Outcome =
      if shown.nonEmpty then at = to.max(0).min(shown.size - 1)
      Continue
    def filterBy(text: String): MenuState.Outcome =
      if filterable then refilter(text)
      Continue
    def toggle(item: Int): MenuState.Outcome =
      checked = if checked(item) then checked - item else checked + item
      Continue
    def select(item: Int): MenuState.Outcome =
      if toggleLast then Chosen(item :: checked.toList)
      else Chosen(List(item))
    key match
      case Up => move(if at > 0 then at - 1 else shown.size - 1)
      case Down => move(if at < shown.size - 1 then at + 1 else 0)
      case PageUp => move(at - page.max(1))
      case PageDown => move(at + page.max(1))
      case Home => move(0)
      case End => move(shown.size - 1)
      case Enter => if multi then Chosen(checked.toList.sorted) else current.fold(Continue)(select)
      case Space if multi => current.fold(Continue)(toggle)
      case Space if toggleLast => toggle(actionCount)
      case Space => filterBy(query + " ")
      case Text(text) =>
        hotkey(text) match
          case Some(item) if item == actionCount => toggle(item)
          case Some(item) => select(item)
          case None => filterBy(query + text)
      case Backspace =>
        val drop = if query.length >= 2 && query.last.isLowSurrogate then 2 else 1
        if query.nonEmpty then refilter(query.dropRight(drop))
        Continue
      case Escape =>
        if query.isEmpty then Cancelled
        else
          refilter("")
          Continue
      case Cancel => Cancelled
      case FocusIn | FocusOut | Ignore | PasteStart | PasteEnd => Continue

  /** Show the items whose label holds every word of `text`, keeping the cursor on its item. */
  private def refilter(text: String): Unit =
    val item = current
    query = text
    val words = text.lowerCase.split("\\s+").toList.filter(_.nonEmpty)
    shown = order.filter(i => words.forall(lowerLabels(i).contains))
    at = item.map(shown.indexOf).filter(_ >= 0).getOrElse(0)
    first = 0

  /** The positions in view with `rows` rows: `[from, until)` of `matches`, around the cursor. */
  def window(rows: Int): (Int, Int) =
    val size = rows.max(1)
    if first < 0 then first = at - size / 2
    if at < first then first = at
    if at >= first + size then first = at - size + 1
    first = first.min((shown.size - size).max(0)).max(0)
    (first, (first + size).min(shown.size))

private[ui] object MenuState:
  /** Rows a list shows at most; a longer one scrolls and is filtered by typing. */
  val MaxRows = 12

  enum Outcome:
    case Continue, Cancelled
    /** A countdown ran out before the user gave input ([[ListMenu.open]]). */
    case TimedOut
    case Chosen(items: List[Int])

/** A menu in the terminal: a title, then a window of rows that scrolls with the cursor,
  * a filter line for a long list, and the keys in the footer (or under the rows when there
  * is no footer). A single choice ends on Enter; ticks are made with Space and kept with
  * Enter. Esc clears the filter, then leaves. The menu is drawn in a live region, kept
  * shorter than the screen, and replaced by one line saying what was chosen. */
private[ui] final class ListMenu(
  screen: Screen,
  status: StatusLine,
  alerts: Alerts,
  enterDelayNanos: Long = ListMenu.EnterDelayNanos,
  clock: () => Long = () => System.nanoTime(),
  /** Whether the question behind the menu was withdrawn, which ends it without a choice. */
  dismissed: () => Boolean = () => false,
):
  import screen.styled

  private final case class ActiveMenu(suspend: () => Unit, resume: () => Unit, redraw: () => Unit)
  private var activeMenu: Option[ActiveMenu] = None

  /** Clear the active menu before Ctrl-Z suspension so resuming does not cursor-up into shell output. */
  def beforeSuspend(): Unit = screen.withLock:
    activeMenu.foreach(_.suspend())

  /** Re-hide the cursor and redraw the active menu after resuming from Ctrl-Z. */
  def resume(): Unit = screen.withLock:
    activeMenu.foreach(_.resume())

  /** Redraw the active menu immediately on terminal resize (called inside [[Tui]]'s resize frame). */
  def resize(): Unit = screen.withLock:
    activeMenu.foreach(_.redraw())

  /** The chosen items, `None` when the menu was left without a choice. Every row starts
    * with `indent`; an empty `title` draws no title row, for a menu under its question. */
  def run(
    title: String,
    labels: List[String],
    multi: Boolean,
    initial: Int,
    checked: Set[Int],
    escape: String,
    indent: String = "",
    toggleLast: Boolean = false,
  ): Option[List[Int]] =
    open(title, labels, multi, initial, checked, escape, indent, toggleLast) match
      case MenuState.Outcome.Chosen(items) => Some(items)
      case _ => None

  /** As [[run]], with how the menu ended: chosen, cancelled, or, with a running `countdown`,
    * [[MenuState.Outcome.TimedOut]] when its time ran out before the user did anything.
    * While it runs, the keys end with `auto-reject in <time left>`; any input except the
    * terminal losing focus stops it (see [[read]]), and the menu then waits for the user. */
  def open(
    title: String,
    labels: List[String],
    multi: Boolean,
    initial: Int,
    checked: Set[Int],
    escape: String,
    indent: String = "",
    toggleLast: Boolean = false,
    countdown: Option[Countdown] = None,
  ): MenuState.Outcome =
    if labels.isEmpty then MenuState.Outcome.Cancelled
    else
      val state = MenuState(labels.toIndexedSeq, multi, initial, checked, toggleLast)
      def keys: String = ListMenu.hint(state, escape, screen.g.dot, countdown)
      val region = screen.withLock:
        screen.stopSpinner()
        screen.ensureNewline()
        screen.LiveRegion()
      var page = MenuState.MaxRows
      var drawnSize = (screen.width, screen.height)
      def draw(force: Boolean = false): Unit = screen.frame:
        val (lines, rows) = ListMenu.render(state, title, keys, !status.shown, screen, indent)
        page = rows
        drawnSize = (screen.width, screen.height)
        region.redraw(lines, force)
      def showKeys(): Unit =
        status.changeHint(keys)
        draw()
      val outcome = status.withHint(keys):
        screen.withLock:
          activeMenu = Some(
            ActiveMenu(
              suspend = () => region.clear(),
              resume = () => {
                screen.writeStyle(Ansi.HideCursor)
                draw(force = true)
              },
              redraw = () => draw(force = true),
            )
          )
        try
          screen.frame(screen.writeStyle(Ansi.HideCursor))
          draw()
          read(state, () => page, () => drawnSize, draw, countdown, () => showKeys())
        finally
          screen.withLock:
            activeMenu = None
          screen.frame(screen.writeStyle(Ansi.ShowCursor))
      screen.frame:
        outcome match
          case MenuState.Outcome.Chosen(items) =>
            val answer =
              if multi then Format.plural(items.size, "item") + " ticked" else items.headOption.fold("")(labels(_))
            val chosen = s"${screen.g.chosen} ${Ansi.sanitize(answer)}"
            val line =
              if title.isEmpty then indent + styled(chosen, Cyan)
              else indent + styled("? ", Cyan, Bold) + Ansi.sanitize(title) + styled(s" $chosen", Cyan)
            region.redraw(List(line), force = true)
            region.freeze()
          case _ => region.clear()
      outcome

  /** Read keys until the menu ends. A resize while it waits is redrawn at the new size.
    * Nothing pasted is a key, and Enter counts only [[ListMenu.EnterDelayNanos]] after
    * the menu opened: a newline typed or pasted just before must not choose the first
    * row, which in a permission request allows it. Every input shows that someone is
    * there, so any of them stops `countdown` — a key the menu ignores, a paste, and the
    * terminal gaining focus included; only the terminal losing focus leaves it running.
    * `showKeys` refreshes the displayed time left as it changes. */
  private def read(
    state: MenuState,
    page: () => Int,
    drawnSize: () => (Int, Int),
    draw: Boolean => Unit,
    countdown: Option[Countdown],
    showKeys: () => Unit,
  ): MenuState.Outcome =
    val terminal = screen.terminal
    // Enter and hotkeys count once the menu has been open, and free of typed text it ignores, for
    // `enterDelayNanos`: a line the user was typing as the menu opened must not end on a choice.
    var quietSince = clock()
    var pasting = false
    var skipLf = false
    var shown = countdown.filter(_.running).map(_.secondsLeft)
    var outcome: MenuState.Outcome = MenuState.Outcome.Continue
    def confirmReady(): Boolean =
      val now = clock()
      if now - quietSince < enterDelayNanos then
        quietSince = now
        false
      else true
    def dispatch(key: MenuKey): Unit =
      outcome = state(key, page())
      if outcome == MenuState.Outcome.Continue then draw(false)
    while outcome == MenuState.Outcome.Continue do
      if (screen.width, screen.height) != drawnSize() then draw(true)
      if dismissed() then outcome = MenuState.Outcome.Cancelled
      else
        terminal.read(100L) match
          case Terminal.Expired => ()
          case c if c < 0 => outcome = MenuState.Outcome.Cancelled
          case c if dismissed() =>
            terminal.unread(List(c))
            outcome = MenuState.Outcome.Cancelled
          case '\n' if skipLf => skipLf = false
          case c =>
            skipLf = c == '\r'
            val key = MenuKey.decode(c, () => terminal.read(30L))
            if key != MenuKey.FocusOut then countdown.foreach(_.stop())
            key match
              case MenuKey.PasteStart => pasting = true
              case MenuKey.PasteEnd => pasting = false
              case _ if pasting => ()
              // Too early, and the wait starts over: a held key or an impatient second press
              // must not land on the row the menu opened on.
              case MenuKey.Enter =>
                if confirmReady() then
                  alerts.touch()
                  dispatch(MenuKey.Enter)
              case key @ MenuKey.Text(t) if state.hotkey(t).isDefined =>
                alerts.touch()
                if confirmReady() then dispatch(key)
              case MenuKey.Text(_) | MenuKey.Backspace if !state.filterable =>
                alerts.touch()
                quietSince = clock()
              case MenuKey.Space if state.toggleLast =>
                alerts.touch()
                if confirmReady() then dispatch(MenuKey.Space)
              case MenuKey.Space if !state.filterable && !state.multi =>
                alerts.touch()
                quietSince = clock()
              case MenuKey.FocusIn => alerts.focusChanged(true)
              case MenuKey.FocusOut => alerts.focusChanged(false)
              case key =>
                alerts.touch()
                dispatch(key)
      // Checked whatever arrived, so a stream of input the menu ignores cannot hold it off.
      if outcome == MenuState.Outcome.Continue then
        val running = countdown.filter(_.running)
        if running.exists(_.expired) then outcome = MenuState.Outcome.TimedOut
        else
          val left = running.map(_.secondsLeft)
          if left != shown then
            shown = left
            showKeys()
    outcome

private[ui] object ListMenu:
  /** How long after a menu opens, or after text typed into a menu that takes none, Enter is ignored. */
  val EnterDelayNanos: Long = 300_000_000L

  /** The keys a menu takes, for the footer, separated by `dot`, and the time left while
    * `countdown` runs: `Esc deny · auto-reject in 42 s`. */
  def hint(state: MenuState, escape: String, dot: String, countdown: Option[Countdown] = None): String =
    val choose =
      if state.multi then s"Space tick $dot Enter save"
      else if state.toggleLast && state.numbered then s"Space or ${state.labels.size} toggle $dot Enter choose"
      else if state.toggleLast then s"Space toggle $dot Enter choose"
      else if state.numbered then s"1..${state.labels.size} / Enter choose"
      else "Enter choose"
    val filter = if state.filterable then s" $dot type to filter" else ""
    val left = countdown.filter(_.running).fold("")(c => s" $dot auto-reject in ${Format.seconds(c.secondsLeft)}")
    s"Arrows move $dot $choose$filter $dot Esc $escape$left"

  /** The menu's lines for the screen's height, and how many item rows are in view. The
    * region cuts each line to one row. The window leaves room for the title, the filter
    * line, the rows out of view and the footer, so the whole menu stays shorter than the screen. */
  def render(
    state: MenuState,
    title: String,
    keys: String,
    keysInMenu: Boolean,
    screen: Screen,
    indent: String = "",
  ): (List[String], Int) =
    import screen.{g, styled}
    val total = state.actionCount
    val shown = state.matches
    val ticked = Option.when(state.multi)(s"${g.dot} ${state.checked.size} of $total ticked")
    val head =
      if title.isEmpty then ticked.map(styled(_, Dim))
      else
        Some(styled("? ", Cyan, Bold) + styled(Ansi.sanitize(title), Bold) + ticked.fold("")(t => styled(s"  $t", Dim)))
    val filterLine = Option.when(state.filterable):
      if state.filter.isEmpty then styled(s"  Type to filter ${g.dot} $total items", Dim)
      else "  Filter: " + styled(Ansi.sanitize(state.filter), Cyan) + styled(s"  ${g.dot} ${shown.size} of $total", Dim)
    val toggle = Option.when(state.toggleLast):
      val box = if state.checked(total) then styled("[x]", Cyan, Bold) else styled("[ ]", Dim)
      s"  $box " + Ansi.sanitizeInline(state.labels.last)
    val fixed = head.size + filterLine.size + toggle.size + (if keysInMenu then 1 else 0) + 2
    val gap = Option.when(toggle.isDefined && screen.height >= fixed + total + 4)("")
    // The footer, the line under the menu and a margin stay free.
    val rows = (screen.height - fixed - gap.size - 3).min(MenuState.MaxRows).max(1)
    val (from, until) = state.window(rows)
    val scrolls = shown.size > rows
    val above = Option.when(scrolls)(
      if from > 0 then styled(s"  ${g.above} ${from} more", Dim) else ""
    )
    val below = Option.when(scrolls)(
      if until < shown.size then styled(s"  ${g.below} ${shown.size - until} more", Dim) else ""
    )
    val items =
      if shown.isEmpty then List(styled("  No matches", Dim))
      else
        (from until until).toList.map: position =>
          val item = shown(position)
          val here = state.current.contains(item)
          val pointer = if here then styled(g.pointer, Cyan, Bold) else " " * Screen.displayWidth(g.pointer)
          val number =
            if state.numbered then
              val padding = if state.toggleLast then "  " else " "
              styled(s"${position + 1}.$padding", if here then Cyan else Dim)
            else ""
          val box =
            if !state.multi then ""
            else (if state.checked(item) then styled(g.ticked, Cyan) else g.unticked) + " "
          val label = Ansi.sanitize(state.labels(item))
          s"$pointer $number$box" + (if here then styled(label, Cyan, Bold) else label)
    val lines =
      head.toList ++ filterLine.toList ++ above.toList ++ items ++ below.toList ++ gap.toList ++ toggle.toList ++
        Option.when(keysInMenu)(styled(s"  $keys", Dim)).toList
    (lines.map(line => if line.isEmpty then line else indent + line), rows)
