package atc.ui

/** Terminal layout characters, with Unicode and ASCII variants. */
final case class Glyphs(
  /** Opens a block: prose, tool call, thinking. */
  bullet: String,
  /** The gutter of a block's body. */
  bar: String,
  /** Opens a section inside a block ("output", "result"). */
  tee: String,
  /** Closes a tool block (the verdict line). */
  end: String,
  arrow: String,
  warn: String,
  cross: String,
  todo: String,
  done: String,
  inProgress: String,
  pending: String,
  /** Markdown list bullet (prose, not blocks). */
  bullet2: String,
  /** Markdown block quote bar. */
  quote: String,
  /** Horizontal rule, also table rules. */
  rule: String,
  ellipsis: String,
  /** Separator in summary lines ("finished in 3 s · 2 tool calls"). */
  dot: String,
  /** Table header/rule crossing. */
  junction: String,
  /** A menu's cursor, its ticked and unticked boxes, and its rows out of view above and below. */
  pointer: String,
  ticked: String,
  unticked: String,
  above: String,
  below: String,
  /** Marks the choice a menu leaves behind (`› Yes`). */
  chosen: String,
  spinner: IndexedSeq[String]
)
object Glyphs:
  val unicode: Glyphs = Glyphs(
    bullet = "●",
    bar = "│",
    tee = "├",
    end = "└",
    arrow = "→",
    warn = "⚠",
    cross = "✗",
    todo = "▸",
    done = "✓",
    inProgress = "▶",
    pending = "○",
    bullet2 = "•",
    quote = "▎",
    rule = "─",
    ellipsis = "…",
    dot = "·",
    junction = "┼",
    pointer = "❯",
    ticked = "◉",
    unticked = "◯",
    above = "▲",
    below = "▼",
    chosen = "›",
    spinner = IndexedSeq("⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"),
  )
  val ascii: Glyphs = Glyphs(
    bullet = "*",
    bar = "|",
    tee = "+",
    end = "`",
    arrow = "->",
    warn = "!",
    cross = "x",
    todo = ">",
    done = "[x]",
    inProgress = "[>]",
    pending = "[ ]",
    bullet2 = "-",
    quote = ">",
    rule = "-",
    ellipsis = "...",
    dot = "-",
    junction = "+",
    pointer = ">",
    ticked = "[x]",
    unticked = "[ ]",
    above = "^",
    below = "v",
    chosen = ">",
    spinner = IndexedSeq("|", "/", "-", "\\"),
  )

  /** Characters the terminal is sure to show. */
  def of(terminal: Terminal, forceAscii: Boolean): Glyphs =
    if terminal.unicode && !forceAscii then unicode else ascii
