package atc.commands

import atc.FirstRun

/** Menus, prompts, and notices required by slash commands and first-run setup. */
private[atc] trait MenuUi extends FirstRun.Ui:
  /** Whether interactive menus can be drawn; when false, chooser methods return `None` immediately. */
  def menusAvailable: Boolean

  /** Single-choice menu opening on `initial`; returns the chosen index, or `None` when dismissed. */
  def chooseIndex(title: String, options: List[String], initial: Int = 0): Option[Int]
  /** Multi-choice menu with `checked` indices pre-selected; returns selected indices on confirm, or `None` when dismissed. */
  def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]]
  /** Yes/no confirmation prompt; dismissing it returns `false`. */
  def confirm(question: String): Boolean

  def println(text: String): Unit
  def success(text: String): Unit
  def warn(text: String): Unit

  def choose(title: String, options: List[String]): Option[String] =
    chooseIndex(title, options).flatMap(options.lift)

  /** Submenu appending a trailing `Back` row. Returns the chosen index, or `None` when
    * `Back` is chosen or the menu is dismissed. */
  final def chooseOrBack(title: String, options: List[String], initial: Int = 0): Option[Int] =
    chooseIndex(title, options :+ MenuUi.BackLabel, initial).filter(_ < options.size)

  /** Repeating menu that rebuilds `entries` after each action until `Done` is chosen or the
    * menu is dismissed. Restores the cursor to the last chosen row (clamped if entries shrink),
    * and closes automatically when `exitWhenEmpty` is true and `entries` becomes empty. */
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
  /** Closing entry of a repeating menu. */
  val DoneLabel = "Done"
  /** Closing entry of a submenu. */
  val BackLabel = "Back"
