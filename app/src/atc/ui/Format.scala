package atc.ui

import java.util.Locale

/** Short human-readable numbers, durations and plurals for status and summary lines. */
object Format:
  /** `context 45.2k/200k (23%)`, or `context ~45.2k` when the model's window is unknown. */
  def contextUsage(tokens: Long, window: Option[Int]): String = window match
    case Some(w) if w > 0 => s"context ${count(tokens)}/${count(w)} (${(tokens * 100 + w / 2) / w}%)"
    case _ => s"context ~${count(tokens)}"

  /** `1 line`, `2 lines`. */
  def plural(n: Long, noun: String): String = plural(n, noun, s"${noun}s")

  /** `1 entry`, `2 entries`. */
  def plural(n: Long, singular: String, pluralForm: String): String = s"$n ${if n == 1 then singular else pluralForm}"

  /** `4.2 s` under ten seconds, `42 s` under a minute, then `2 min 5 s`. */
  def duration(secs: Double): String =
    val clamped = secs.max(0.0)
    if clamped < 9.95 then String.format(Locale.ROOT, "%.1f s", clamped)
    else if clamped < 59.5 then s"${clamped.round} s"
    else
      val total = clamped.round // round first: 119.6 s is "2 min 0 s", not "1 min 60 s"
      s"${total / 60} min ${total % 60} s"

  /** `1234` -> `1.2k`, `200000` -> `200k`, `1234567` -> `1.2M`. */
  def count(n: Long): String =
    def short(x: Double, unit: String): String =
      val tenths = (x * 10.0).round
      if tenths % 10 == 0 then s"${tenths / 10}$unit" else s"${tenths / 10}.${tenths % 10}$unit"
    if n < 1000 then n.toString
    else if n < 999_950 then short(n / 1e3, "k")
    else short(n / 1e6, "M")

  /** `123456` -> `123,456` (locale-independent grouping for exact counts). */
  def grouped(n: Long): String = String.format(Locale.ROOT, "%,d", n)
