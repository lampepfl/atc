package atc.ui

/** Text with its SGR styles taken apart, so that it can be cut anywhere: a slice opens with
  * the styles in force where it starts and closes them where it ends. */
private[ui] final class AnsiText private (val plain: String, styles: Array[String]):
  def slice(from: Int, until: Int): String =
    val out = java.lang.StringBuilder()
    var active = ""
    var i = from
    while i < until do
      if styles(i) != active then
        if active.nonEmpty then out.append(Ansi.Reset)
        active = styles(i)
        out.append(active)
      out.append(plain.charAt(i))
      i += 1
    if active.nonEmpty then out.append(Ansi.Reset)
    out.toString

private[ui] object AnsiText:
  def parse(text: String): AnsiText =
    val plain = java.lang.StringBuilder(text.length)
    val styles = Array.newBuilder[String]
    // Every sequence since the last reset: `ESC[1m` then `ESC[36m` is bold and cyan.
    var active = ""
    var i = 0
    while i < text.length do
      val end = Screen.sgrEnd(text, i)
      if end > 0 then
        val next = Screen.nextSgr(text, i, end)
        active = if next.isEmpty then "" else active + next
        i = end
      else
        plain.append(text.charAt(i))
        styles += active
        i += 1
    AnsiText(plain.toString, styles.result())
