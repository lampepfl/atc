package atc.ui

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Using

/** Menus: keys, the cursor and window, filtering, ticks, and what is drawn. */
class ListMenuSuite extends munit.FunSuite:
  import MenuKey.*
  import MenuState.Outcome.*

  private val DelayNanos = ListMenu.EnterDelayNanos

  /** A virtual clock that returns each timestamp in `ns` in turn, then repeats the last. */
  private def times(ns: Long*): () => Long =
    var idx = 0
    () =>
      val value = ns(idx.min(ns.size - 1))
      idx += 1
      value

  /** A virtual clock starting at 0 and advancing by `stepNanos` on each read. */
  private def stepped(stepNanos: Long): () => Long =
    var now = -stepNanos
    () =>
      now += stepNanos
      now

  private def keys(bytes: String): List[MenuKey] =
    val it = bytes.iterator
    def next(): Int = if it.hasNext then it.next().toInt else -2 // -2: nothing more within the timeout
    val decoded = List.newBuilder[MenuKey]
    while it.hasNext do decoded += MenuKey.decode(it.next().toInt, () => next())
    decoded.result()

  private val models =
    Vector("gemini-2.5-flash", "gemini-2.5-pro", "gemini-2.5-pro-preview-tts", "gemma-4", "gemini-3.8-flash") ++
      (1 to 20).map(i => s"other-$i")

  test("keys: arrows, pages and ends in their usual encodings; a lone Esc; text"):
    assertEquals(
      keys("\u001b[A\u001bOB\u001b[5~\u001b[6~\u001b[H\u001b[F"),
      List(Up, Down, PageUp, PageDown, Home, End)
    )
    assertEquals(keys("\u001b"), List(Escape))
    assertEquals(keys("\u001b[I\u001b[O"), List(FocusIn, FocusOut))
    assertEquals(keys("\u001b[200~\r\u001b[201~"), List(PasteStart, Enter, PasteEnd))
    assertEquals(keys("a \r\u007f\u0003"), List(Text("a"), Space, Enter, Backspace, Cancel))

  test("a tick belongs to its item, whatever the filter shows"):
    val menu = MenuState(models, multi = true, 0, Set(4))
    "pro".foreach(c => menu(Text(c.toString), 10))
    assertEquals(menu.matches.map(models), Vector("gemini-2.5-pro", "gemini-2.5-pro-preview-tts"))
    menu(Down, 10)
    menu(Space, 10)
    assertEquals(menu(Escape, 10), Continue, "Esc clears the filter first")
    assertEquals(menu.filter, "")
    assertEquals(menu.current, Some(2), "the cursor stays on its item")
    assertEquals(menu(Enter, 10), Chosen(List(2, 4)))

  test("the optional checkbox toggles independently of the action and cancellation saves nothing"):
    def menu = MenuState(Vector("Resume", "Fresh", "Don't ask again"), false, 0, Set.empty, toggleLast = true)
    assertEquals(menu(Enter, 3), Chosen(List(0)))
    val resume = menu
    assertEquals(resume(Space, 3), Continue)
    assertEquals(resume(Enter, 3), Chosen(List(0, 2)))
    val fresh = menu
    assertEquals(fresh(Text("3"), 3), Continue)
    Using.resource(TestTerminal()): terminal =>
      val screen = Screen(terminal, Glyphs.unicode)
      val hint = ListMenu.hint(fresh, "cancel", "·")
      val (rows, _) = ListMenu.render(fresh, "", hint, keysInMenu = true, screen)
      val shown = rows.map(Ansi.Sgr.replaceAllIn(_, ""))
      assertEquals(shown.take(4), List("❯ 1.  Resume", "  2.  Fresh", "", "  [x] Don't ask again"))
      assert(shown.last.contains("Space or 3 toggle"), shown)
    assertEquals(fresh(Text("2"), 3), Chosen(List(1, 2)))
    val navigate = menu
    navigate(End, 3)
    assertEquals(navigate.current, Some(1))
    navigate(Space, 3)
    assertEquals(navigate(Enter, 3), Chosen(List(1, 2)))
    navigate(Down, 3)
    assertEquals(navigate.current, Some(0))
    assertEquals(navigate(Escape, 3), Cancelled)

  test("a filter matches every word; Backspace widens it; Esc leaves once it is empty"):
    val menu = MenuState(models, multi = false, 0, Set.empty)
    "2.5 pro".foreach(c => menu(if c == ' ' then Space else Text(c.toString), 10))
    assertEquals(menu.matches.map(models), Vector("gemini-2.5-pro", "gemini-2.5-pro-preview-tts"))
    menu(Backspace, 10)
    assertEquals(menu.filter, "2.5 pr")
    menu(Escape, 10)
    assertEquals(menu(Escape, 10), Cancelled)

  test("a short list takes no filter; arrows wrap; pages and ends move within the list"):
    val short = MenuState(Vector("a", "b", "c"), multi = false, 0, Set.empty)
    short(Text("x"), 10)
    assertEquals(short.matches.size, 3)
    short(Up, 10)
    assertEquals(short.current, Some(2))
    val long = MenuState(models, multi = false, 0, Set.empty)
    long(PageDown, 10)
    assertEquals(long.current, Some(10))
    long(End, 10)
    assertEquals(long.current, Some(models.size - 1))
    assertEquals(long(Enter, 10), Chosen(List(models.size - 1)))

  test("the window opens around the initial row and follows the cursor"):
    val menu = MenuState(models, multi = false, 20, Set.empty)
    assertEquals(menu.window(10), (15, 25))
    menu(Home, 10)
    assertEquals(menu.window(10), (0, 10))

  test("the keys end with the time left while a countdown runs, and not once it stopped"):
    val clock = java.util.concurrent.atomic.AtomicLong(0L)
    val countdown = Countdown(scala.concurrent.duration.Duration(90, "s"), () => clock.get)
    val menu = MenuState(Vector("Allow", "Deny"), multi = false, 0, Set.empty)
    val keys = ListMenu.hint(menu, "deny", "·")
    assertEquals(ListMenu.hint(menu, "deny", "·", Some(countdown)), s"$keys · auto-reject in 1 min 30 s")
    clock.set(80_500_000_000L)
    assertEquals(ListMenu.hint(menu, "deny", "·", Some(countdown)), s"$keys · auto-reject in 10 s")
    countdown.stop()
    assertEquals(ListMenu.hint(menu, "deny", "·", Some(countdown)), keys)

  test("ticked items are listed first, so a long list opens on what is chosen"):
    val menu = MenuState(models, multi = true, 0, Set(4, 1))
    assertEquals(menu.matches.take(3).map(models), Vector("gemini-2.5-pro", "gemini-3.8-flash", "gemini-2.5-flash"))

  test("the menu fits the screen: title and counts stay, rows scroll, long labels are cut"):
    Using.resource(TestTerminal(50, 16)): terminal =>
      val screen = Screen(terminal, Glyphs.unicode)
      val menu = MenuState(models :+ ("x" * 80), multi = true, 0, Set(4))
      // As the menu's live region draws them: cut to one row.
      def plain(lines: List[String]) =
        lines.map(line => Ansi.Sgr.replaceAllIn(screen.fit(line, 0), ""))
      val (lines, rows) = ListMenu.render(menu, "Models gemini offers", "keys", keysInMenu = false, screen)
      val shown = plain(lines)
      assert(lines.size < 16 - 1, shown)
      assert(shown.forall(Screen.displayWidth(_) < 50), shown)
      assertEquals(shown.head, "? Models gemini offers  · 1 of 26 ticked")
      assertEquals(shown(1), "  Type to filter · 26 items")
      assertEquals(shown(3), "❯ ◉ gemini-3.8-flash")
      assertEquals(shown.last, s"  ▼ ${26 - rows} more")
      menu(End, rows)
      val end = plain(ListMenu.render(menu, "Models gemini offers", "keys", keysInMenu = true, screen)._1)
      assert(end.exists(_.startsWith("❯ ◯ xxxx")) && end.exists(_.endsWith("…")), end)
      assertEquals(end.last, "  keys")
      // under a question: no title row, only the count, and every row indented
      val under = plain(ListMenu.render(menu, "", "keys", keysInMenu = false, screen, indent = "    ")._1)
      assertEquals(under.head, "    · 1 of 26 ticked")
      assert(under.drop(1).filter(_.nonEmpty).forall(_.startsWith("    ")), under)

  /** Run a two-row menu on a terminal that sends `input`, using a deterministic `clock`,
    * closing `StatusLine`, `Alerts`, and `Terminal` afterwards. */
  private def choose(
    input: String,
    glyphs: Glyphs = Glyphs.unicode,
    out: ByteArrayOutputStream = ByteArrayOutputStream(),
    enterDelayNanos: Long = 0L,
    clock: () => Long = () => 0L,
  ): Option[List[Int]] =
    val terminal = TestTerminal(input = input, output = out)
    val screen = Screen(terminal, glyphs)
    val alerts = Alerts(plain = false, _ => ())
    val status = StatusLine(screen, () => true, () => true, () => 0)
    try
      ListMenu(screen, status, alerts, enterDelayNanos, clock)
        .run("Allow?", List("Allow once", "Deny"), multi = false, 0, Set.empty, "deny")
    finally
      status.close()
      alerts.close()
      terminal.close()

  test("a newline that arrives as the menu opens, or inside a paste, chooses nothing"):
    assertEquals(choose("\r", enterDelayNanos = DelayNanos), None)
    assertEquals(choose("\n\r\n", enterDelayNanos = DelayNanos), None)
    assertEquals(choose("\u001b[200~yes\r\u001b[201~"), None)
    assertEquals(choose("\u001b[200~x\u001b[201~\u001b[B\r"), Some(List(1)), "keys after a paste count")
    assertEquals(choose("\r", enterDelayNanos = DelayNanos, clock = times(0L, DelayNanos + 1L)), Some(List(0)))

  test("an Enter that comes too early starts the wait over, so a held key chooses nothing"):
    // Key repeat, or an impatient second press: every one of them is early.
    assertEquals(choose("\r" * 10, enterDelayNanos = DelayNanos, clock = stepped(100_000_000L)), None)
    // One press after a pause well past the delay chooses.
    assertEquals(
      choose("\r\r", enterDelayNanos = DelayNanos, clock = times(0L, 100_000_000L, 500_000_000L)),
      Some(List(0)),
    )

  test("Enter right after text the menu ignores chooses nothing"):
    // A correction typed during a turn runs on into a permission menu that opens meanwhile.
    assertEquals(choose("fix the test\r", enterDelayNanos = DelayNanos, clock = stepped(50_000_000L)), None)
    assertEquals(choose("ok \u007f\r", enterDelayNanos = DelayNanos, clock = stepped(100_000_000L)), None)

  test("with ASCII glyphs a menu writes only ASCII"):
    val out = ByteArrayOutputStream()
    assertEquals(choose("\r", glyphs = Glyphs.ascii, out = out), Some(List(0)))
    val text = out.toString(UTF_8)
    assert(text.forall(_ < 128), text.filter(_ >= 128))
    assert(Ansi.Sgr.replaceAllIn(text, "").contains("Allow? > Allow once"), text.replace("\u001b", "ESC"))

  test("short single-choice menus accept 1..N hotkeys after the open delay, never early or inside a paste"):
    assertEquals(choose("2", enterDelayNanos = DelayNanos), None, "digit arriving immediately on open is ignored")
    assertEquals(choose("\u001b[200~2\u001b[201~"), None, "digit inside paste is ignored")
    assertEquals(
      choose("fix 2\r", enterDelayNanos = DelayNanos, clock = stepped(100_000_000L)),
      None,
      "digit right after ignored typing is ignored",
    )
    assertEquals(choose("2"), Some(List(1)))
    assertEquals(choose("1"), Some(List(0)))
    assertEquals(choose("9"), None, "out-of-range digit chooses nothing")

  test("a menu whose question is withdrawn ends as if it had been left"):
    val terminal = TestTerminal.open()
    val screen = Screen(terminal, Glyphs.unicode)
    val alerts = Alerts(plain = false, _ => ())
    val status = StatusLine(screen, () => true, () => true, () => 0)
    try
      val menu = ListMenu(screen, status, alerts, enterDelayNanos = 0L, dismissed = () => true)
      assertEquals(menu.run("Allow?", List("Allow once", "Deny"), multi = false, 0, Set.empty, "deny"), None)
    finally
      status.close()
      alerts.close()

  test("ListMenu.resize redraws an open permission menu immediately using reflowed row counts"):
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal.open(80, 24, out)
    val screen = Screen(terminal, Glyphs.ascii)
    val alerts = Alerts(plain = false, _ => ())
    val status = StatusLine(screen, () => true, () => true, () => 0)
    val menu = ListMenu(screen, status, alerts, enterDelayNanos = 0L)
    terminal.onResize = () =>
      screen.frame:
        screen.resized()
        menu.resize()
    val choices = List(
      "Allow once",
      "Allow for this session",
      "Always allow in .atc/config.json",
      "Deny",
      "Revise with instructions",
    )
    try
      @volatile var result = Option.empty[List[Int]]
      val worker = Background.start("test-menu-resize"):
        result = menu.run("", choices, multi = false, 0, Set.empty, "deny", indent = "    ")
      atc.TuiHelpers.eventually("initial menu")(out.toString(UTF_8).contains("Always allow in .atc/config.json"))
      out.reset()
      terminal.size = (35, 24)
      atc.TuiHelpers.eventually("narrow redraw")(out.toString(UTF_8).contains(s"\r${Ansi.Esc}[6A"))
      terminal.send("1")
      worker.join(5000)
      assertEquals(result, Some(List(0)))
    finally
      terminal.end()
      status.close()
      alerts.close()
      terminal.close()
