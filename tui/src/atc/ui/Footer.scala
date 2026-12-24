package atc.ui

/** Pins the terminal's bottom row below a scroll region spanning rows `1..height-1`.
  * All methods must be called while holding [[Screen]]'s lock. */
private[ui] final class Footer(screen: Screen):
  import Ansi.Esc

  private var rows = 0

  /** Draw `text` (already fitted to the row) in a single synchronized screen update. */
  def draw(text: String): Unit =
    val height = screen.height
    if height <= 1 then close()
    else
      val update = StringBuilder()
      if rows != height then
        // Only an old footer sits below the cursor. Indexing down and stepping back up makes
        // room when the cursor is on the last row, scrolling content instead of overwriting it.
        if rows != 0 then update.append(s"${Esc}7$Esc[r${Esc}8$Esc[J")
        update.append(s"${Esc}D$Esc[A${Esc}7$Esc[1;${height - 1}r${Esc}8")
        rows = height
      update.append(s"${Esc}7$Esc[$height;1H$Esc[2K$text${Esc}8")
      screen.writeStyle(s"$Esc[?2026h$update$Esc[?2026l")
      screen.flush()

  /** Force scroll-region re-establishment on the next draw after a width change. */
  def resized(): Unit = if rows > 0 then rows = -1

  /** Reset footer state after the screen has been cleared. */
  def reset(): Unit = rows = 0

  def close(): Unit = if rows != 0 then
    val row = (if rows > 0 then rows else screen.height).max(1)
    screen.writeStyle(s"${Esc}7$Esc[r$Esc[$row;1H$Esc[2K${Esc}8")
    rows = 0
    screen.flush()
