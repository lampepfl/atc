package atc.ui

import Ansi.{Bold, Cyan, Dim, Green, Italic, Red, Yellow}
import Tui.{BannerRow, BannerTone}

/** The start-up banner: an 8-line heavy architectural ATC tower beside the title,
  * semantically colored metadata rows, and key hints. */
private[ui] object Banner:
  private val Indent = "  "
  private val Gap = "   "
  private val TowerWidth = 11
  private val SideOrigin = Indent.length + TowerWidth + Gap.length
  private val SideMinWidth = 54
  private val TowerMinWidth = Indent.length + TowerWidth + 1

  private def cleanLine(text: String): String = Ansi.sanitize(text).replace('\n', ' ').replace('\t', ' ')

  /** Render the complete banner as lines (without trailing newlines) for `screen`. */
  def render(
    screen: Screen,
    title: String,
    version: String,
    subtitle: String,
    rows: List[BannerRow],
    hints: List[(String, String)],
  ): List[String] =
    import screen.{g, styled, width}
    val cleanTitle = cleanLine(title)
    val cleanVersion = cleanLine(version)
    val cleanSubtitle = cleanLine(subtitle)
    val header =
      if cleanVersion.isEmpty then styled(cleanTitle, Cyan, Bold)
      else s"${styled(cleanTitle, Cyan, Bold)} ${styled(cleanVersion, Dim)}"
    val cleanRows = rows.map(row => styled(cleanLine(row.label), Dim) -> styleValue(screen, row))
    val art = tower(screen)

    val body =
      if width >= SideMinWidth then
        val rightRoom = width - SideOrigin - 1
        val titleLines = TextLayout.wrap(header, rightRoom, origin = SideOrigin)
        val subtitleLines =
          if cleanSubtitle.isEmpty then Nil
          else TextLayout.wrap(cleanSubtitle, rightRoom, origin = SideOrigin).map(styled(_, Italic, Dim))
        val fieldLines = sideFields(cleanRows, width - SideOrigin, SideOrigin)
        // Offset by one row so the tower beacon rises above the title.
        val right = "" :: titleLines ++ subtitleLines ++ (if fieldLines.nonEmpty then "" :: fieldLines else Nil)
        val height = math.max(art.length, right.length)
        (0 until height).toList.map: i =>
          val left = if i < art.length then art(i) else ""
          val text = if i < right.length then right(i) else ""
          if text.isEmpty then if left.isEmpty then "" else Indent + left
          else
            val pad = " " * (TowerWidth - Screen.displayWidth(left)).max(0)
            Indent + left + pad + Gap + text
      else
        val towerLines = if width >= TowerMinWidth then art.map(Indent + _) :+ "" else Nil
        val titleLines = TextLayout.wrap(header, width - Indent.length - 1, origin = Indent.length).map(Indent + _)
        val subtitleLines =
          if cleanSubtitle.isEmpty then Nil
          else
            TextLayout.wrap(cleanSubtitle, width - Indent.length - 1, origin = Indent.length)
              .map(line => Indent + styled(line, Italic, Dim))
        val fieldLines = TextLayout.fields(cleanRows, width)
        towerLines ++ titleLines ++ subtitleLines ++ (if fieldLines.nonEmpty then "" :: fieldLines else Nil)

    val sep = styled(s" ${g.dot} ", Dim)
    val controls = hints.map: (key, action) =>
      val cleanKey = cleanLine(key)
      val k = if g == Glyphs.ascii then cleanKey.replace("→", "Right") else cleanKey
      val a = cleanLine(action)
      if a.isEmpty then styled(k, Cyan) else s"${styled(k, Cyan)} ${styled(a, Dim)}"
    // Rows of whole controls: a row break inside one would split a key from what it does.
    val hintRows = controls.foldLeft(List.empty[String]):
      case (row :: done, control) if Screen.displayWidth(row) + 3 + Screen.displayWidth(control) <= width - 3 =>
        s"$row$sep$control" :: done
      case (done, control) => control :: done
    val hintLines = hintRows.reverse.flatMap: row =>
      TextLayout.wrap(row, width - 3, origin = Indent.length).map(Indent + _)

    if hintLines.isEmpty then body else body ++ ("" :: hintLines)

  private def styleValue(screen: Screen, row: BannerRow): String =
    val cleanVal = cleanLine(row.value)
    val cleanRest = cleanLine(row.rest)
    val accented = row.tone match
      case BannerTone.Default => cleanVal
      case BannerTone.Accent =>
        if cleanRest.nonEmpty then screen.styled(cleanVal, Cyan, Bold) else screen.styled(cleanVal, Cyan)
      case BannerTone.Safe => screen.styled(cleanVal, Green, Bold)
      case BannerTone.Caution =>
        if cleanRest.nonEmpty then screen.styled(cleanVal, Yellow, Bold) else screen.styled(cleanVal, Yellow)
      case BannerTone.Warning => screen.styled(cleanVal, Yellow, Bold)
    accented + cleanRest

  /** Eight-line heavy architectural ATC tower emblem (11 cells wide), in Unicode or ASCII. */
  private[ui] def tower(screen: Screen): List[String] =
    import screen.{g, styled}
    if g == Glyphs.ascii then
      List(
        s"   ${styled(".", Red, Dim)} ${styled("*", Red, Bold)} ${styled(".", Red, Dim)}",
        styled("+====+====+", Cyan, Bold),
        s"${styled("\\", Cyan, Bold)} ${styled(":", Yellow)}${styled("|", Cyan, Bold)}${styled(":", Yellow)}${styled("#", Yellow, Bold)}${styled(":", Yellow)}${styled("|", Cyan, Bold)}${styled(":", Yellow)} ${styled("/", Cyan, Bold)}",
        s" ${styled("'==+=+=='", Cyan)}",
        s"    ${styled("| |", Cyan)}",
        s"    ${styled("|", Cyan)}${styled(":", Yellow, Dim)}${styled("|", Cyan)}",
        s"    ${styled("| |", Cyan, Dim)}",
        s"${styled("====", Dim)}${styled("+=+", Cyan, Dim)}${styled("====", Dim)}",
      )
    else
      List(
        s"   ${styled("·", Red, Dim)} ${styled("•", Red, Bold)} ${styled("·", Red, Dim)}",
        styled("┏━━━━┻━━━━┓", Cyan, Bold),
        s"${styled("╲", Cyan, Bold)} ${styled("░", Yellow)}${styled("┃", Cyan, Bold)}${styled("░", Yellow)}${styled("▒", Yellow, Bold)}${styled("░", Yellow)}${styled("┃", Cyan, Bold)}${styled("░", Yellow)} ${styled("╱", Cyan, Bold)}",
        s" ${styled("┗━━┳━┳━━┛", Cyan)}",
        s"    ${styled("┃ ┃", Cyan)}",
        s"    ${styled("┃", Cyan)}${styled("░", Yellow, Dim)}${styled("┃", Cyan)}",
        s"    ${styled("┃ ┃", Cyan, Dim)}",
        s"${styled("━━━━", Dim)}${styled("┻━┻", Cyan, Dim)}${styled("━━━━", Dim)}",
      )

  /** Format label/value rows within a right-hand column starting at `origin`. */
  private def sideFields(rows: List[(String, String)], columns: Int, origin: Int): List[String] =
    val labelWidth = rows.map(row => Screen.displayWidth(row._1)).maxOption.getOrElse(0)
    val valueWidth = columns - labelWidth - 3
    rows.flatMap: (label, value) =>
      if valueWidth < 24 then
        TextLayout.wrap(label, columns - 1, origin = origin) ++
          TextLayout.wrap(value, columns - 3, origin = origin + 2).map("  " + _)
      else
        val prefix = label + " " * (labelWidth - Screen.displayWidth(label) + 2)
        val continuation = " " * (labelWidth + 2)
        TextLayout.wrap(value, valueWidth, origin = origin + labelWidth + 2).zipWithIndex
          .map((line, index) => (if index == 0 then prefix else continuation) + line)
