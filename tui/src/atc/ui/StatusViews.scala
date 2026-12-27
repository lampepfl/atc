package atc.ui

import atc.protocol.{ContextInfo, GrantInfo, PolicyInfo, Usage}

import Ansi.{Bold, Cyan, Dim, Green, Magenta, Red, Yellow}

/** Structured terminal views for `/cost` and `/perms`, styled in ATC's guttered
  * block language (`●` / `│` / `└`) with Unicode/ASCII fallback, width-aware
  * wrapping, and sanitization of all untrusted strings. */
private[ui] object StatusViews:
  private val LabelWidth = 10

  private[ui] def wrapGuttered(
    screen: Screen,
    content: String,
    indent: String = "",
    continuationIndent: String = "",
  ): List[String] =
    val gutter = screen.gutter(Dim)
    val gutterWidth = screen.GutterWidth
    val indentWidth = Screen.displayWidth(indent)
    val contWidth = Screen.displayWidth(continuationIndent)
    val firstRoom = (screen.width - gutterWidth - indentWidth - 1).max(8)
    val contRoom = (screen.width - gutterWidth - contWidth - 1).max(8)
    val lines = TextLayout.wrap(
      content,
      firstRoom,
      origin = gutterWidth + indentWidth,
      continuationColumns = contRoom,
      continuationOrigin = gutterWidth + contWidth,
    )
    lines.zipWithIndex.map: (line, idx) =>
      gutter + (if idx == 0 then indent else continuationIndent) + line

  private def wrapLabeled(
    screen: Screen,
    label: String,
    value: String,
    indent: String,
    contIndent: String,
  ): List[String] =
    val gutter = screen.gutter(Dim)
    val gutterWidth = screen.GutterWidth
    val indentWidth = Screen.displayWidth(indent)
    val labelWidth = Screen.displayWidth(label)
    val contWidth = Screen.displayWidth(contIndent)
    val valueOrigin = gutterWidth + indentWidth + labelWidth
    val room = (screen.width - valueOrigin.max(gutterWidth + contWidth) - 1).max(12)
    val wrapped = TextLayout.wrap(value, room, origin = valueOrigin)
    if wrapped.isEmpty then List(gutter + indent + label)
    else
      wrapped.zipWithIndex.map: (line, idx) =>
        if idx == 0 then gutter + indent + label + line
        else gutter + contIndent + line

  private def blankGutter(screen: Screen): String =
    screen.Indent + screen.styled(screen.g.bar, Dim)

  private def headerLine(screen: Screen, title: String, subtitle: String, color: Int): List[String] =
    val prefix = screen.Indent + screen.styled(screen.g.bullet, color, Bold) + " "
    val head =
      if subtitle.isEmpty then screen.styled(title, Bold)
      else s"${screen.styled(title, Bold)}  $subtitle"
    val room = (screen.width - screen.GutterWidth - 1).max(10)
    val wrapped = TextLayout.wrap(head, room, origin = screen.GutterWidth)
    val contPrefix = screen.gutter(Dim)
    wrapped.zipWithIndex.map((line, i) => (if i == 0 then prefix else contPrefix) + line)

  private def footerLine(screen: Screen, hint: String): List[String] =
    if hint.isEmpty then List(screen.Indent + screen.styled(screen.g.end, Dim))
    else
      val prefix = screen.Indent + screen.styled(screen.g.end, Dim) + " "
      val cont = " " * (screen.Indent.length + 2)
      val room = (screen.width - screen.Indent.length - 3).max(10)
      TextLayout.wrap(screen.styled(hint, Dim), room, origin = screen.Indent.length + 2).zipWithIndex.map: (line, i) =>
        (if i == 0 then prefix else cont) + line

  // ── /cost: Usage & Context ────────────────────────────────────────

  private def fixedTokens(context: ContextInfo): Long = context.fixedTokens.getOrElse(0L)
  private def historyTokens(context: ContextInfo): Long = context.historyTokens.getOrElse(0L)

  /** Render the `/cost` view: segmented context gauge, session token summary,
    * and (when multiple purposes accrued tokens) a right-aligned purpose table. */
  def renderCost(
    screen: Screen,
    modelRef: String,
    byPurpose: List[(String, Usage)],
    toolCalls: Int,
    breakdown: ContextInfo,
    autoCompactThreshold: Double,
  ): List[String] =
    import screen.{g, styled}
    val sep = styled(s" ${g.dot} ", Dim)
    val bodyRoom = (screen.width - screen.GutterWidth - 1).max(16)
    val useSideLabel = bodyRoom >= 48
    val valueIndent = if useSideLabel then " " * LabelWidth else "  "

    def section(label: String, firstLine: String, restLines: List[String] = Nil): List[String] =
      if useSideLabel then
        val padded = styled(label, Dim) + " " * (LabelWidth - label.length).max(1)
        wrapLabeled(screen, padded, firstLine, "", valueIndent) ++
          restLines.flatMap(l => wrapGuttered(screen, l, valueIndent, valueIndent))
      else
        wrapGuttered(screen, styled(label, Bold)) ++
          (firstLine :: restLines).flatMap(l => wrapGuttered(screen, l, "  ", "  "))

    val out = List.newBuilder[String]
    val cleanModel = Ansi.sanitizeInline(modelRef)
    val modelSub = if cleanModel.isEmpty then "" else styled(cleanModel, Cyan)
    out ++= headerLine(screen, "Usage & Context", modelSub, Cyan)
    out += blankGutter(screen)

    // 1. Context section
    val hasAutoCompact = autoCompactThreshold > 0.0 && autoCompactThreshold < 1.0
    val autoPct = math.round(autoCompactThreshold * 100)
    breakdown.window match
      case Some(w) if w > 0 =>
        val pct = Format.percent(breakdown.tokens, w)
        val levelColor = if pct >= 90 then Red else if pct >= 70 then Yellow else Green
        val statusLabel = if pct >= 90 then "near limit" else if pct >= 70 then "filling" else "healthy"
        val headline =
          s"${styled(s"$pct%", levelColor, Bold)}  ${Format.count(breakdown.tokens)} / ${Format.count(w)} est.  " +
            styled(s"[$statusLabel]", levelColor)
        val barWidth = (bodyRoom - valueIndent.length - 2).min(40).max(12)
        val bar = renderContextBar(screen, breakdown, w, barWidth, levelColor, autoCompactThreshold)
        val (fixedGlyph, histGlyph, reserveGlyph) = barGlyphs(screen)
        val legendParts = List(
          s"${styled(fixedGlyph, Dim)} ${styled("system + tools", Dim)} ~${Format.count(fixedTokens(breakdown))}",
          s"${styled(histGlyph, levelColor)} ${styled("history", Dim)} ~${Format.count(historyTokens(breakdown))}",
        ) ++ breakdown.outputReserve.filter(_ > 0).map(r =>
          s"${styled(reserveGlyph, Dim)} ${styled("reserve", Dim)} ${Format.count(r)}"
        )
        out ++= section("Context", headline, List(bar, legendParts.mkString(sep)))
      case _ =>
        val headline =
          s"${styled(s"~${Format.count(breakdown.tokens)}", Bold)} est. next request  " +
            styled("(no contextWindow configured)", Dim)
        val split =
          s"${styled("system + tools", Dim)} ~${Format.count(fixedTokens(breakdown))}$sep" +
            s"${styled("history", Dim)} ~${Format.count(historyTokens(breakdown))}"
        out ++= section("Context", headline, List(split))

    out += blankGutter(screen)

    // 2. Session token summary
    val total = byPurpose.foldLeft(Usage())((acc, entry) => acc + entry._2)
    val totalSum = total.input + total.output
    val totalText =
      if totalSum >= 1000 then s"${styled(Format.count(totalSum), Bold)} total"
      else s"${styled(Format.grouped(totalSum), Bold)} total"
    val callsText = styled(Format.plural(toolCalls, "tool call"), Dim)
    val cachePart =
      if total.cacheRead <= 0 then ""
      else
        val pct = Format.cacheHitPercent(total.cacheRead, total.input).fold("")(p => " " + styled(s"($p%)", Green))
        s"$sep${styled("cached", Dim)} ${Format.grouped(total.cacheRead)}$pct"
    val detailLine =
      s"${styled("input", Dim)} ${Format.grouped(total.input)}$sep" +
        s"${styled("output", Dim)} ${Format.grouped(total.output)}$cachePart"
    out ++= section("Session", s"$totalText$sep$callsText", List(detailLine))

    // 3. Per-purpose table when more than one purpose accrued usage
    if byPurpose.size > 1 then
      out += blankGutter(screen)
      val tableRoom = (bodyRoom - valueIndent.length).max(24)
      renderPurposeTable(screen, byPurpose, tableRoom).foreach: row =>
        out ++= wrapGuttered(screen, row, valueIndent, valueIndent)

    val footerHint = breakdown.window match
      case Some(w) if w > 0 =>
        val compactNote = if hasAutoCompact then s"auto-compact at $autoPct%" else "auto-compact off"
        s"$compactNote ${g.dot} /compact to compact now"
      case _ =>
        s"set contextWindow on a model to track % ${g.dot} /compact to compact now"
    out ++= footerLine(screen, footerHint)
    out.result()

  private def barGlyphs(screen: Screen): (String, String, String) =
    if screen.g == Glyphs.ascii then ("=", "#", ":")
    else ("▓", "█", "▒")

  private def renderContextBar(
    screen: Screen,
    breakdown: ContextInfo,
    window: Int,
    barWidth: Int,
    levelColor: Int,
    autoCompactThreshold: Double,
  ): String =
    val isAscii = screen.g == Glyphs.ascii
    val (fixedCh, histCh, reserveCh) = barGlyphs(screen)
    val emptyCh = if isAscii then "." else "░"
    val threshCh = if isAscii then "|" else "│"

    val w = window.toDouble
    val totalRatio = (breakdown.tokens.max(0L).toDouble / w).min(1.0)
    val fixedRatio = (fixedTokens(breakdown).max(0L).toDouble / w).min(totalRatio)
    val totalCells =
      if breakdown.tokens <= 0 then 0
      else (totalRatio * barWidth).round.toInt.max(1).min(barWidth)
    val fixedCells =
      if fixedTokens(breakdown) <= 0 then 0
      else (fixedRatio * barWidth).round.toInt.max(1).min(totalCells)
    val reserveCells = breakdown.outputReserve.fold(0): r =>
      if r <= 0 then 0
      else ((r.toDouble / w) * barWidth).round.toInt.max(1).min(barWidth / 2)
    val thresholdCell =
      if autoCompactThreshold > 0.0 && autoCompactThreshold < 1.0 then
        Some((autoCompactThreshold * barWidth).round.toInt.max(1).min(barWidth - 1))
      else None

    val sb = StringBuilder()
    if isAscii then sb.append('[')
    var runCode = -1
    val runText = StringBuilder()
    def flushRun(): Unit =
      if runText.nonEmpty then
        sb.append(screen.styled(runText.toString, runCode))
        runText.clear()
    var i = 0
    while i < barWidth do
      val (ch, code) =
        if thresholdCell.contains(i) then (threshCh, Bold)
        else if i < fixedCells then (fixedCh, Dim)
        else if i < totalCells then (histCh, levelColor)
        else if i >= barWidth - reserveCells then (reserveCh, Dim)
        else (emptyCh, Dim)
      if code != runCode then
        flushRun()
        runCode = code
      runText.append(ch)
      i += 1
    flushRun()
    if isAscii then sb.append(']')
    sb.toString

  private[ui] def renderPurposeTable(
    screen: Screen,
    byPurpose: List[(String, Usage)],
    room: Int,
  ): List[String] =
    import screen.{g, styled}
    def formatRows(compact: Boolean): (List[(String, String, String, String, String)], Int, Int, Int, Int) =
      def fmt(n: Long): String = if compact then Format.count(n) else Format.grouped(n)
      val rows = byPurpose.map: (purpose, u) =>
        val name = Ansi.sanitizeInline(purpose)
        val inStr = fmt(u.input)
        val outStr = fmt(u.output)
        val (cacheStr, pctStr) =
          if u.cacheRead <= 0 then ("-", "")
          else (fmt(u.cacheRead), Format.cacheHitPercent(u.cacheRead, u.input).fold("")(p => s" ($p%)"))
        (name, inStr, outStr, cacheStr, pctStr)
      val nameW = rows.map(r => Screen.displayWidth(r._1)).maxOption.getOrElse(0).max("Purpose".length)
      val inW = rows.map(r => Screen.displayWidth(r._2)).maxOption.getOrElse(0).max("Input".length)
      val outW = rows.map(r => Screen.displayWidth(r._3)).maxOption.getOrElse(0).max("Output".length)
      val cacheW = rows.map(r => Screen.displayWidth(r._4) + Screen.displayWidth(r._5)).maxOption.getOrElse(0)
        .max("Cached".length)
      (rows, nameW, inW, outW, cacheW)

    val full = formatRows(compact = false)
    val fullTotalW = full._2 + full._3 + full._4 + full._5 + 6
    val (rows, nameW, inW, outW, cacheW) =
      if fullTotalW <= room then full else formatRows(compact = true)
    val totalW = (nameW + inW + outW + cacheW + 6).min(room)

    def padRight(s: String, w: Int): String = s + " " * (w - Screen.displayWidth(s)).max(0)
    def padLeft(s: String, w: Int): String = " " * (w - Screen.displayWidth(s)).max(0) + s

    val header = styled(
      s"${padRight("Purpose", nameW)}  ${padLeft("Input", inW)}  ${padLeft("Output", outW)}  ${padLeft("Cached", cacheW)}",
      Dim,
    )
    val rule = styled(g.rule * totalW, Dim)
    val dataLines = rows.map: (name, inStr, outStr, cacheStr, pctStr) =>
      val cachePlainW = Screen.displayWidth(cacheStr) + Screen.displayWidth(pctStr)
      val cacheStyled =
        if cacheStr == "-" then styled("-", Dim)
        else if pctStr.isEmpty then cacheStr
        else s"$cacheStr${styled(pctStr, Green)}"
      val cacheCell = " " * (cacheW - cachePlainW).max(0) + cacheStyled
      s"${styled(padRight(name, nameW), Cyan)}  ${padLeft(inStr, inW)}  ${padLeft(outStr, outW)}  $cacheCell"
    header :: rule :: dataLines

  // ── /perms: Permissions & Session Grants ──────────────────────────

  /** Render the `/perms` view: mode, session grants, file rules with semantic
    * badges, classified patterns, and allowed/refused commands, hosts, and env. */
  def renderPermissions(
    screen: Screen,
    mode: String,
    modeDescription: String,
    snapshot: PolicyInfo,
    grants: List[GrantInfo],
    approveAll: Boolean = false,
    autoRejectSeconds: Option[Int] = None,
  ): List[String] =
    import screen.{g, styled}
    val sep = styled(s" ${g.dot} ", Dim)
    val bodyRoom = (screen.width - screen.GutterWidth - 1).max(16)
    val out = List.newBuilder[String]

    val cleanMode = Ansi.sanitizeInline(mode)
    val cleanModeDesc = Ansi.sanitizeInline(modeDescription)
    val modeStyled = styled(cleanMode, Tui.modeColor(cleanMode).getOrElse(Cyan), Bold)
    val oneLineSub = s"$modeStyled$sep${styled(cleanModeDesc, Dim)}"
    val oneLineHeader = s"${styled("Permissions", Bold)}  $oneLineSub"
    if Screen.displayWidth(oneLineHeader) <= bodyRoom then
      out ++= headerLine(screen, "Permissions", oneLineSub, Yellow)
    else
      out ++= headerLine(screen, "Permissions", modeStyled, Yellow)
      out ++= wrapGuttered(screen, styled(cleanModeDesc, Dim))
    out += blankGutter(screen)

    autoRejectSeconds.foreach: seconds =>
      val note =
        if seconds == 0 then "Auto-reject (/auto-reject) is active: permission requests are rejected without asking."
        else
          s"Auto-reject (/auto-reject) is active: unanswered permission requests are rejected after ${Format.seconds(seconds)}."
      out ++= wrapGuttered(screen, styled(s"${g.warn} $note", Yellow, Bold))
      out += blankGutter(screen)

    if approveAll then
      out ++= wrapGuttered(
        screen,
        styled(s"${g.warn} Auto-approve (--approve-all) is active for this session.", Yellow, Bold),
      )
      out += blankGutter(screen)

    // 1. Session Grants
    if grants.isEmpty then
      out ++= wrapGuttered(screen, s"${styled("Session grants", Bold)}  ${styled("none", Dim)}")
    else
      val grantHead =
        s"${styled(s"Session grants (${grants.size})", Bold)}  ${styled("/perms revoke <n|all>", Dim)}"
      out ++= wrapGuttered(screen, grantHead)
      val numWidth = grants.size.toString.length
      grants.zipWithIndex.foreach: (grant, idx) =>
        val num = styled(s"${" " * (numWidth - (idx + 1).toString.length)}${idx + 1}.", Dim)
        val (tag, target) = formatGrant(screen, grant)
        val label = s"$num $tag "
        val contIndent = " " * (2 + Screen.displayWidth(label))
        out ++= wrapLabeled(screen, label, target, "  ", contIndent)

    out += blankGutter(screen)

    // 2. Files
    val fileRows = snapshot.fileRules.map: r =>
      Ansi.sanitizeInline(r.pattern) ->
        formatRuleBadges(screen, r.access, r.classified, r.locked, r.projectScoped.isDefined)
    out ++= renderRuleSection(
      screen,
      title = "Files",
      subtitle = s"strictest match wins ${g.dot} unmatched paths require approval",
      emptyLabel = "(no explicit file rules)",
      rules = fileRows,
      classifiedPatterns = snapshot.classifiedPatterns,
      bodyRoom = bodyRoom,
    )

    // 2b. Memory (when configured)
    if snapshot.memoryRules.nonEmpty || snapshot.classifiedMemoryPatterns.nonEmpty then
      out += blankGutter(screen)
      val memRows = snapshot.memoryRules.map: r =>
        Ansi.sanitizeInline(r.pattern) ->
          formatRuleBadges(screen, r.access, r.classified, r.locked, r.projectScoped.contains(true))
      out ++= renderRuleSection(
        screen,
        title = "Memory",
        subtitle = s"strictest match wins ${g.dot} unmatched namespaces require approval",
        emptyLabel = "(no explicit memory rules)",
        rules = memRows,
        classifiedPatterns = snapshot.classifiedMemoryPatterns,
        bodyRoom = bodyRoom,
      )

    out += blankGutter(screen)

    // 3. Commands
    val cmdNote =
      if mode == Tui.ReadOnlyMode then "  " + styled("blocked by read-only mode", Yellow)
      else ""
    out ++= wrapGuttered(screen, styled("Commands", Bold) + cmdNote)
    out ++= renderRuleList(screen, "allowed", snapshot.commands, "(prompt every time)", Cyan)
    if snapshot.denyCommands.nonEmpty then
      out ++= renderRuleList(screen, "refused", snapshot.denyCommands, "", Red)

    out += blankGutter(screen)

    // 4. Network
    val netNote =
      if cleanMode != Tui.FullMode then "  " + styled(s"blocked by $cleanMode mode", Yellow)
      else ""
    out ++= wrapGuttered(screen, styled("Network", Bold) + netNote)
    out ++= renderRuleList(screen, "allowed", snapshot.hosts, "(prompt every time)", Cyan)
    if snapshot.denyHosts.nonEmpty then
      out ++= renderRuleList(screen, "refused", snapshot.denyHosts, "", Red)

    // 5. Environment (only when configured)
    if snapshot.environment.isDefined || snapshot.denyEnvironment.nonEmpty then
      out += blankGutter(screen)
      out ++= wrapGuttered(screen, styled("Environment", Bold))
      snapshot.environment.foreach: envDesc =>
        val label = styled("allowed", Dim) + "   "
        out ++= wrapLabeled(screen, label, Ansi.sanitizeInline(envDesc), "  ", "            ")
      if snapshot.denyEnvironment.nonEmpty then
        out ++= renderRuleList(screen, "refused", snapshot.denyEnvironment, "", Red)

    val hint =
      if grants.nonEmpty then s"revoking applies to future calls ${g.dot} /kill stops running processes"
      else s"Shift-Tab to cycle mode ${g.dot} /perms revoke to manage grants"
    out ++= footerLine(screen, hint)
    out.result()

  private def renderRuleSection(
    screen: Screen,
    title: String,
    subtitle: String,
    emptyLabel: String,
    rules: List[(String, String)],
    classifiedPatterns: List[String],
    bodyRoom: Int,
  ): List[String] =
    import screen.styled
    val out = List.newBuilder[String]
    out ++= wrapGuttered(screen, s"${styled(title, Bold)}  ${styled(subtitle, Dim)}")
    if rules.isEmpty then
      out ++= wrapGuttered(screen, styled(emptyLabel, Dim), "  ", "  ")
    else
      val maxCol = (bodyRoom * 45 / 100).max(10).min(34)
      val colWidth = rules.map((p, _) => Screen.displayWidth(p)).filter(_ <= maxCol).maxOption.getOrElse(0)
      rules.foreach: (pattern, badges) =>
        val patW = Screen.displayWidth(pattern)
        val badgeW = Screen.displayWidth(badges)
        if colWidth > 0 && patW <= colWidth && 2 + colWidth + 2 + badgeW <= bodyRoom then
          val pad = " " * (colWidth - patW + 2)
          out ++= wrapGuttered(screen, s"$pattern$pad$badges", "  ", "    ")
        else if 2 + patW + 2 + badgeW <= bodyRoom then
          out ++= wrapGuttered(screen, s"$pattern  $badges", "  ", "    ")
        else
          out ++= wrapGuttered(screen, pattern, "  ", "    ")
          out ++= wrapGuttered(screen, badges, "    ", "    ")
    if classifiedPatterns.nonEmpty then
      val patterns = classifiedPatterns.map(Ansi.sanitizeInline).mkString(", ")
      val label = styled(s"classified (${classifiedPatterns.size}):", Magenta) + " "
      if 2 + Screen.displayWidth(label) + 18 <= bodyRoom then
        out ++= wrapLabeled(screen, label, styled(patterns, Dim), "  ", "    ")
      else
        out ++= wrapGuttered(screen, label.stripTrailing, "  ", "  ")
        out ++= wrapGuttered(screen, styled(patterns, Dim), "    ", "    ")
    out.result()

  private val NoAccess = "none"
  private def accessColor(access: String): Int = access match
    case "write" => Cyan
    case "read" => Green
    case _ => Red

  private def formatGrant(screen: Screen, grant: GrantInfo): (String, String) =
    import screen.styled
    val access = grant.access.getOrElse(NoAccess)
    val tag = grant.kind match
      case "file" => styled(s"[$access]", accessColor(access)) + " " * (5 - access.length).max(0)
      case "memory" => styled(s"[mem:$access]", accessColor(access))
      case "command" => styled("[cmd]", Cyan) + "  "
      case _ => styled("[net]", Yellow) + "  "
    (tag, Ansi.sanitizeInline(grant.target))

  private def formatRuleBadges(
    screen: Screen,
    access: Option[String],
    classified: Boolean,
    locked: Boolean,
    projectOnly: Boolean,
  ): String =
    import screen.styled
    val badges = List.newBuilder[String]
    access.foreach(a => badges += styled(s"[$a]", accessColor(a)))
    if classified then badges += styled("[classified]", Magenta)
    if locked then badges += styled("[locked]", Yellow)
    if projectOnly && access.exists(_ != NoAccess) then badges += styled("project", Dim)
    val built = badges.result()
    if built.isEmpty then styled("(no constraint)", Dim) else built.mkString(" ")

  private def renderRuleList(
    screen: Screen,
    label: String,
    patterns: List[String],
    emptyText: String,
    color: Int,
  ): List[String] =
    import screen.{g, styled}
    val prefix = styled(label.padTo(8, ' '), Dim) + "  "
    val cont = " " * 12
    val sep = styled(s" ${g.dot} ", Dim)
    val body =
      if patterns.isEmpty then styled(emptyText, Dim)
      else patterns.map(p => styled(Ansi.sanitizeInline(p), color)).mkString(sep)
    wrapLabeled(screen, prefix, body, "  ", cont)
