package atc.ui

import org.jline.utils.AttributedString

/** Width-aware wrapping for complete terminal lines. SGR styles, the only sequences in
  * text that reaches the screen, do not consume columns. */
private[ui] object TextLayout:
  /** `text` in rows of at most `columns` cells (or `continuationColumns` for rows after the
    * first). The first row is written from screen column `origin` and subsequent rows from
    * `continuationOrigin`, so the terminal's tab stops count accurately from column 0. */
  def wrap(
    text: String,
    columns: Int,
    origin: Int = 0,
    continuationColumns: Int = -1,
    continuationOrigin: Int = -1,
  ): List[String] =
    val firstRoom = columns.max(2)
    val contRoom = (if continuationColumns < 0 then columns else continuationColumns).max(2)
    val contOrigin = if continuationOrigin < 0 then origin else continuationOrigin
    val lines = List.newBuilder[String]
    var firstRow = true
    def wrapPlain(plain: String, slice: (Int, Int) => String): Unit =
      var start = 0
      while start < plain.length do
        val room = if firstRow then firstRoom else contRoom
        val rowOrigin = if firstRow then origin else contOrigin
        var end = start
        var used = 0
        var space = -1
        var full = false
        while end < plain.length && !full do
          val cp = plain.codePointAt(end)
          val size = Screen.cellWidth(cp, rowOrigin + used)
          if used + size > room then
            if end == start then
              // Always advance by at least one code point (e.g. a tab wider than a tiny terminal).
              used += size
              end += Character.charCount(cp)
            full = true
          else
            if Character.isWhitespace(cp) then space = end
            used += size
            end += Character.charCount(cp)
        val cut = if full && space > start && space - start >= (end - start) / 2 then space else end
        lines += slice(start, cut)
        firstRow = false
        start = cut
        while start < plain.length && plain.charAt(start).isWhitespace do start += 1

    Screen.splitLinesCarrying(text).foreach: line =>
      val room = if firstRow then firstRoom else contRoom
      val rowOrigin = if firstRow then origin else contOrigin
      if Screen.displayWidth(line, rowOrigin) <= room then
        lines += line
        firstRow = false
      else if !line.contains('\u001b') then wrapPlain(line, (s, e) => line.substring(s, e))
      else
        val styled = AttributedString.fromAnsi(line).nn
        wrapPlain(styled.toString, (s, e) => styled.subSequence(s, e).nn.toAnsi().nn)
    lines.result()

  /** Keep labels beside their values when there is room, otherwise place values below them. */
  def fields(
    rows: List[(String, String)],
    columns: Int,
    indent: String = "  ",
    origin: Int = 0,
    minValueWidth: Int = 28,
  ): List[String] =
    val indentWidth = indent.length
    val labelWidth = rows.map(row => Screen.displayWidth(row._1)).maxOption.getOrElse(0)
    val valueWidth = columns - indentWidth - labelWidth - 3
    val subIndent = indent + "  "
    rows.flatMap: (label, value) =>
      if valueWidth < minValueWidth then
        val labelRows = wrap(label, columns - indentWidth - 1, origin = origin + indentWidth)
        val prefixedLabels = if indent.isEmpty then labelRows else labelRows.map(indent + _)
        val valueRows = wrap(value, columns - indentWidth - 3, origin = origin + indentWidth + 2).map(subIndent + _)
        prefixedLabels ++ valueRows
      else
        val prefix = indent + label + " " * (labelWidth - Screen.displayWidth(label) + 2)
        val continuation = " " * (indentWidth + labelWidth + 2)
        wrap(value, valueWidth, origin = origin + indentWidth + labelWidth + 2).zipWithIndex
          .map((line, index) => (if index == 0 then prefix else continuation) + line)
