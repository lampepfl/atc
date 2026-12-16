package atc.llm

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** JSON conversion between ujson and plain Java values for provider SDKs
  * (`JsonValue.from(...)` builders for tool schemas and inputs, and back for
  * tool-call arguments), plus safe field accessors for raw JSON responses. */
object SdkJson:
  /** Exact double boundary values for signed 64-bit integer range `[-2^63, 2^63)`. */
  private val MinLongDouble = -9223372036854775808.0
  private val MaxLongDoubleExclusive = 9223372036854775808.0

  def toJava(v: ujson.Value): AnyRef | Null = v match
    case ujson.Str(s) => s
    case ujson.Num(n) =>
      if n.isWhole && n >= MinLongDouble && n < MaxLongDoubleExclusive then java.lang.Long.valueOf(n.toLong)
      else java.lang.Double.valueOf(n)
    case ujson.Bool(b) => java.lang.Boolean.valueOf(b)
    case ujson.Null => null
    case ujson.Arr(a) => a.map(toJava).asJava
    case ujson.Obj(o) => o.map((k, x) => k -> toJava(x)).asJava

  def fromJava(v: AnyRef | Null): ujson.Value = v match
    case null => ujson.Null
    case s: String => ujson.Str(s)
    // ujson.Num is a Double, and ujson renders a whole one without a decimal point,
    // so `{"n": 5}` round-trips as `{"n":5}`; LlmJsonSuite pins that. Integers beyond
    // 2^53 lose precision. Tool inputs do not carry any (run_scala's `code` is a
    // string), and avoiding it would need a raw-number node.
    case n: java.lang.Number => ujson.Num(n.doubleValue)
    case b: java.lang.Boolean => ujson.Bool(b)
    case l: java.util.List[?] => ujson.Arr(l.asScala.map(x => fromJava(x.asInstanceOf[AnyRef | Null])).toSeq*)
    case m: java.util.Map[?, ?] =>
      val o = ujson.Obj()
      m.asScala.foreach((k, x) => o(String.valueOf(k)) = fromJava(x.asInstanceOf[AnyRef | Null]))
      o
    case other => ujson.Str(other.toString)

  /** Parse tool-call arguments leniently: empty or malformed input becomes `{}`. */
  def parseObject(arguments: String): ujson.Obj =
    try
      ujson.read(if arguments.trim.isEmpty then "{}" else arguments) match
        case o: ujson.Obj => o
        case _ => ujson.Obj()
    catch case NonFatal(_) => ujson.Obj()

  /** Provider responses may omit fields or give them an unexpected type. */
  extension (json: ujson.Value)
    private[llm] def field(key: String): Option[ujson.Value] = json.objOpt.flatMap(_.get(key))

    private[llm] def strField(key: String): Option[String] = json.field(key).flatMap(_.strOpt)

    private[llm] def trimmedField(key: String): Option[String] = json.strField(key).map(_.trim).filter(_.nonEmpty)

    private[llm] def arrField(key: String): Option[List[ujson.Value]] = json.field(key).flatMap(_.arrOpt).map(_.toList)

    private[llm] def numField(key: String): Option[Double] = json.field(key).flatMap(_.numOpt)

    private[llm] def boolField(key: String): Option[Boolean] = json.field(key).flatMap(_.boolOpt)
