package atc.ui

/** The terminal's last row, kept out of the scrolling text by a scroll region over the rows
  * above it. Called with the screen's lock held. */
private[ui] final class Footer(screen: Screen):
  import Ansi.Esc

  private var rows = 0

  /** Draw `text`, which fits the row, as one update of the screen. */
  def draw(text: String): Unit =
    val height = screen.height
    val update = StringBuilder()
    if rows != height then
      // Nothing but an old footer is below the cursor. The index and the step back up make
      // room when the cursor is on the last row, scrolling the text instead of covering it.
      if rows != 0 then update.append(s"${Esc}7$Esc[r${Esc}8$Esc[J")
      update.append(s"${Esc}D$Esc[A${Esc}7$Esc[1;${height - 1}r${Esc}8")
      rows = height
    update.append(s"${Esc}7$Esc[$height;1H$Esc[2K$text${Esc}8")
    screen.writeStyle(s"$Esc[?2026h$update$Esc[?2026l")
    screen.flush()

  /** The width changed, which wraps the old footer: set the rows up again. */
  def resized(): Unit = if rows > 0 then rows = -1

  /** Forget what is on the screen, which was cleared. */
  def reset(): Unit = rows = 0

  def close(): Unit = if rows > 0 then
    screen.writeStyle(s"${Esc}7$Esc[r$Esc[$rows;1H$Esc[2K${Esc}8")
    rows = 0
    screen.flush()
