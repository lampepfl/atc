package atc.commands

import atc.FirstRun

/** The menus, questions and notices of commands and setup, wherever they are drawn. */
private[atc] trait MenuUi extends FirstRun.Ui:
  /** Whether menus can be drawn. Without them the choosing methods return `None` at once. */
  def menusAvailable: Boolean

  /** A single-choice menu opening on the option at `initial`: the index chosen, `None` when left. */
  def chooseIndex(title: String, options: List[String], initial: Int = 0): Option[Int]
  /** A multi-choice menu with the `checked` options ticked at first: those ticked when confirmed. */
  def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]]
  /** A yes/no question; leaving it means no. */
  def confirm(question: String): Boolean

  def println(text: String): Unit
  def success(text: String): Unit
  def warn(text: String): Unit

  def choose(title: String, options: List[String]): Option[String] =
    chooseIndex(title, options).flatMap(options.lift)

  /** A sub-menu: `options` and a last Back row. The chosen index; `None` for Back or a menu
    * left, which return to the menu that opened it. */
  final def chooseOrBack(title: String, options: List[String], initial: Int = 0): Option[Int] =
    chooseIndex(title, options :+ MenuUi.BackLabel, initial).filter(_ < options.size)

  /** A menu the user comes back to after each choice: `entries`, labels with what
    * choosing them does, are built again every time, and the last row, Done, or leaving
    * the menu ends it. It comes back with the cursor on the row last chosen (clamped when
    * entries shrink). When `exitWhenEmpty` is true, an empty entry list closes the menu. */
  final def menuLoop(title: String, exitWhenEmpty: Boolean = false)(entries: () => List[(String, () => Unit)]): Unit =
    var open = true
    var last = 0
    while open do
      val current = entries()
      if exitWhenEmpty && current.isEmpty then open = false
      else
        val initial = if current.isEmpty then 0 else math.min(last, current.size - 1)
        chooseIndex(title, current.map(_._1) :+ MenuUi.DoneLabel, initial)
          .flatMap(i => current.lift(i).map(i -> _)) match
          case Some((i, (_, act))) =>
            last = i
            act()
          case None => open = false

private[atc] object MenuUi:
  /** Closing entry of a menu that repeats. */
  val DoneLabel = "Done"
  /** Closing entry of a sub-menu. */
  val BackLabel = "Back"
