package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 100
// @section JSON

// @api Json
// @short Minimal JSON (`Json.parse`, `j("k")`/`j(i)` returning `Json.Null` when missing, `.str`/`.num`/`.int`/`.bool`/`.arr`/`.obj`, `updated`/`removed`, `render`/`pretty`).
// @full Minimal JSON. `Json.parse(text)` reads it; navigate with `j("key")` and `j(i)`
//   (a missing key or index gives `Json.Null`, so `j("a")(0)("b")` is safe to chain);
//   read a leaf with `.str`/`.num`/`.int`/`.bool`/`.arr`/`.obj` (they throw with a clear
//   message on the wrong kind; test with `.isNull`); build with `Json.obj("k" -> Json.Str("v"))`,
//   `Json.arr(...)`, `Json.Num(1)`, `Json.Bool(true)`; change with `updated`/`removed`; and
//   `render` (compact) or `pretty` gives the text back. Numbers are `Double`s (whole
//   ones render without a decimal point); `toString` is `render`.
//
//   {{{
//   val pkg = Json.parse(read("package.json"))
//   println(pkg("scripts")("test").str)                                   // a leaf
//   pkg("dependencies").obj.foreach((name, v) => println(s"$name ${v.str}"))
//   write("package.json", pkg.updated("version", Json.Str("1.2.0")).pretty + "\n")
//   }}}
// @code enum Json:
// @code   case Null
// @code   case Bool(value: Boolean)
// @code   case Num(value: Double)
// @code   case Str(value: String)
// @code   case Arr(items: List[Json])
// @code   case Obj(fields: List[(String, Json)])
@assumeSafe
enum Json:
  case Null
  case Bool(value: Boolean)
  case Num(value: Double)
  case Str(value: String)
  case Arr(items: List[Json])
  case Obj(fields: List[(String, Json)])

  // @api Json.apply
  // @full Field `key` of an object or element `i` of an array (`Null` when absent or out of range).
  // @code def apply(key: String): Json
  // @code def apply(i: Int): Json
  def apply(key: String): Json = this match
    case Obj(fields) => fields.findLast(_._1 == key).fold(Null)(_._2)
    case _ => Null
  def apply(i: Int): Json = this match
    case Arr(items) if i >= 0 => items.drop(i).headOption.getOrElse(Null)
    case _ => Null

  // @api Json.isNull
  // @code def isNull: Boolean
  def isNull: Boolean = this == Null

  // @api Json.str
  // @code def str: String
  def str: String = this match
    case Str(v) => v
    case _ => expected("a string")

  // @api Json.num
  // @code def num: Double
  def num: Double = this match
    case Num(v) => v
    case _ => expected("a number")

  // @api Json.int
  // @full A whole number (`3.0` is fine, `3.5` throws).
  // @code def int: Int
  def int: Int = this match
    case Num(v) if v.isWhole && v >= Int.MinValue && v <= Int.MaxValue => v.toInt
    case _ => expected("a whole number")

  // @api Json.bool
  // @code def bool: Boolean
  def bool: Boolean = this match
    case Bool(v) => v
    case _ => expected("a boolean")

  // @api Json.arr
  // @code def arr: List[Json]
  def arr: List[Json] = this match
    case Arr(items) => items
    case _ => expected("an array")

  // @api Json.obj
  // @code def obj: List[(String, Json)]
  def obj: List[(String, Json)] = this match
    case Obj(fields) => fields
    case _ => expected("an object")

  // @api Json.keys
  // @full Field names of an object (empty otherwise).
  // @code def keys: List[String]
  def keys: List[String] = this match
    case Obj(fields) => fields.map(_._1)
    case _ => Nil

  // @api Json.updated
  // @full This object with `key` set to `value` (at its existing position, or appended).
  // @code def updated(key: String, value: Json): Json
  def updated(key: String, value: Json): Json = this match
    case Obj(fields) =>
      val last = fields.lastIndexWhere(_._1 == key)
      if last < 0 then Obj(fields :+ (key, value))
      else
        val out = List.newBuilder[(String, Json)]
        var idx = 0
        var rest = fields
        while rest.nonEmpty do
          val f = rest.head
          if idx == last then out += ((key, value))
          else if f._1 != key then out += f
          idx += 1
          rest = rest.tail
        Obj(out.result())
    case _ => expected("an object")

  // @api Json.removed
  // @full This object without `key`.
  // @code def removed(key: String): Json
  def removed(key: String): Json = this match
    case Obj(fields) => Obj(fields.filterNot(_._1 == key))
    case _ => expected("an object")

  // @api Json.render
  // @full Compact JSON text (`toString` uses `render`).
  // @code def render: String
  def render: String = JsonCodec.render(this, pretty = false)

  // @api Json.pretty
  // @full Indented JSON text (2 spaces).
  // @code def pretty: String
  def pretty: String = JsonCodec.render(this, pretty = true)

  override def toString: String = render
  private def expected(what: String): Nothing =
    throw IllegalArgumentException(s"expected $what, got ${JsonCodec.kind(this)}: ${JsonCodec.renderPrefix(this, 120)}")

// @api Json
// @code object Json
@assumeSafe
object Json:
  // @api Json.parse
  // @short Parse JSON text (tolerates trailing commas; throws `IllegalArgumentException` with offset on invalid input).
  // @code def parse(text: String): Json
  def parse(text: String): Json = JsonCodec.parse(text)

  // @api Json.obj
  // @code def obj(fields: (String, Json)*): Json
  def obj(fields: (String, Json)*): Json = Obj(fields.toList)

  // @api Json.arr
  // @code def arr(items: Json*): Json
  def arr(items: Json*): Json = Arr(items.toList)
