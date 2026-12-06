package atc.config

import upickle.default.*

import java.util.Locale

/** Positive token count parsed from a JSON number or suffixed string such as
  * `200000`, `"200000"`, `"256k"`, `"1m"`, or `"1.5m"` (`k` = 1000, `m` = 1000000,
  * case-insensitive). Decimal multipliers ensure a `"128k"` context window never
  * overestimates actual provider capacity regardless of vendor convention. */
opaque type Tokens = Int
object Tokens:
  /** Config field names whose schema type is [[Tokens]] (opaque over `Int`, so runtime
    * validation checks the field name to accept suffixed strings like `"256k"`). Keep in
    * sync with every `Tokens` / `Option[Tokens]` field in `Config.scala`. */
  private[config] val TokenFieldNames: Set[String] = Set("contextWindow")

  /** Construct a positive token count; throws `IllegalArgumentException` if non-positive. */
  def apply(n: Int): Tokens =
    if n < 1 then throw IllegalArgumentException(s"Token count out of range: $n")
    n

  /** Convert a provider-reported count when positive and within `Int` range; `None` otherwise. */
  def from(n: Long): Option[Tokens] = Option.when(n >= 1 && n <= Int.MaxValue)(n.toInt)

  extension (t: Tokens) inline def toInt: Int = t

  /** Human-readable compact form (`1m`, `200k`, or the raw decimal count). */
  def format(t: Tokens): String =
    if t % 1000000 == 0 then s"${t / 1000000}m" else if t % 1000 == 0 then s"${t / 1000}k" else t.toString

  /** Compact JSON representation (`"200k"` or `"1m"` for exact multiples; numeric otherwise). */
  def toJson(t: Tokens): ujson.Value =
    if t % 1000 == 0 then ujson.Str(format(t)) else ujson.Num(t.toInt)

  private val Form = raw"(?i)\s*(\d+(?:\.\d+)?)\s*([km]?)\s*".r

  /** Parse a token count literal; throws `IllegalArgumentException` on invalid input. */
  def parse(text: String): Tokens =
    text match
      case Form(number, unit) =>
        val scale = unit.nn.toLowerCase(Locale.ROOT) match
          case "k" => BigDecimal(1000)
          case "m" => BigDecimal(1000000)
          case _ => BigDecimal(1)
        val n = BigDecimal(number.nn) * scale
        if !n.isWhole || n < 1 || n > Int.MaxValue then
          throw IllegalArgumentException(s"Token count out of range: '$text'")
        Tokens(n.toIntExact)
      case _ =>
        throw IllegalArgumentException(
          s"Not a token count: '$text' (write a number, or one with k/m: \"256k\", \"1m\")"
        )

  given ReadWriter[Tokens] = readwriter[ujson.Value].bimap[Tokens](
    n => ujson.Num(n.toInt),
    {
      case ujson.Num(n) =>
        Option.when(n.isWhole)(n.toLong).flatMap(from)
          .getOrElse(throw IllegalArgumentException(s"Token count out of range: $n"))
      case ujson.Str(s) => parse(s)
      case other => throw IllegalArgumentException(s"Not a token count: $other")
    }
  )
