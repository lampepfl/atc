package atc.ui

import atc.lib.{Todo, TodoStatus}

import Ansi.{Blue, Bold, Dim, Yellow}

/** Tracks and renders the agent's TODO list panel: queues updates during a tool call so
  * the panel draws once at tool/turn/pop-up boundaries, and renders compact status diffs
  * when only item statuses changed. Guarded by `screen`'s monitor. */
private[ui] final class TodoView(screen: Screen):
  import screen.{Indent, ensureNewline, frame, g, styled, width, write}

  /** TODO list changed during the current tool call; drawn once when it ends. */
  private var pending: Option[List[Todo]] = None
  /** The list the panel last showed, to tell a status change from a new list. */
  private var shown: List[Todo] = Nil

  /** Record a change; the panel is drawn once when the current tool call ends or before the next pop-up. */
  def record(todos: List[Todo]): Unit = screen.synchronized:
    pending = Some(todos)

  /** Synchronize displayed TODO state after `/new` or `/resume` without printing a panel. */
  def reset(todos: List[Todo] = Nil): Unit = screen.synchronized:
    pending = None
    shown = todos

  /** A new list is shown whole; when only statuses changed, the changed items are shown
    * with the progress, since the agent marks one item per call and the whole list again
    * each time buries the work between. Must be called under `screen`'s lock. */
  def flush(): Unit =
    pending.foreach: todos =>
      if todos.isEmpty || todos.map(_.text) != shown.map(_.text) then showNow(todos)
      else
        val changed = todos.zip(shown).collect { case (now, before) if now.status != before.status => now }
        if changed.nonEmpty then draw(todos, changed)
    pending = None

  def showNow(todos: List[Todo]): Unit = draw(todos, todos)

  /** The panel: its header, then `rows`, the whole list or the items that changed. */
  private def draw(todos: List[Todo], rows: List[Todo]): Unit = frame:
    shown = todos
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
