package atc.lib

import language.experimental.captureChecking

/** Parser and renderer behind [[Json]]; internal to the library (`Json.parse`/`render`/`pretty`
  * expose it to agent code), so it carries no `// @api` directives. */
private[atc] object JsonCodec:

  def kind(j: Json): String = j match
    case Json.Null => "null"
    case _: Json.Bool => "a boolean"
    case _: Json.Num => "a number"
    case _: Json.Str => "a string"
    case _: Json.Arr => "an array"
    case _: Json.Obj => "an object"

  def render(j: Json, pretty: Boolean): String =
    renderLimited(j, pretty, Int.MaxValue)

  /** Render at most the first `maxChars` characters of compact JSON, stopping early
    * so error diagnostics never serialize multi-megabyte values only to slice a prefix. */
  def renderPrefix(j: Json, maxChars: Int): String =
    if maxChars <= 0 then ""
    else
      val s = renderLimited(j, pretty = false, limit = maxChars)
      if s.length > maxChars then s.substring(0, maxChars) else s

  private def renderLimited(j: Json, pretty: Boolean, limit: Int): String =
    val sb = StringBuilder(if limit < 256 then limit + 16 else 64)
    def newline(depth: Int): Unit =
      if pretty then
        sb.append('\n')
        var d = 0
        while d < depth do
          sb.append("  ")
          d += 1
    def go(j: Json, depth: Int): Unit =
      if sb.length >= limit then ()
      else if depth > MaxDepth then throw IllegalArgumentException(s"JSON nested deeper than $MaxDepth levels")
      else
        j match
          case Json.Null => sb.append("null")
          case Json.Bool(b) => sb.append(b)
          case Json.Num(d) => sb.append(number(d))
          case Json.Str(s) => quote(sb, s, limit)
          case Json.Arr(items) =>
            if items.isEmpty then sb.append("[]")
            else
              sb.append('[')
              var first = true
              var rest = items
              while rest.nonEmpty && sb.length < limit do
                if !first then sb.append(',')
                first = false
                newline(depth + 1)
                go(rest.head, depth + 1)
                rest = rest.tail
              if sb.length < limit then
                newline(depth)
                sb.append(']')
          case Json.Obj(fields) =>
            if fields.isEmpty then sb.append("{}")
            else
              sb.append('{')
              var first = true
              var rest = fields
              while rest.nonEmpty && sb.length < limit do
                val (k, v) = rest.head
                if !first then sb.append(',')
                first = false
                newline(depth + 1)
                quote(sb, k, limit)
                if sb.length < limit then
                  sb.append(if pretty then ": " else ":")
                  go(v, depth + 1)
                rest = rest.tail
              if sb.length < limit then
                newline(depth)
                sb.append('}')
    go(j, 0)
    sb.toString

  /** JSON has no NaN/Infinity (rendered as null); whole numbers print as integers. */
  private def number(d: Double): String =
    if d.isNaN || d.isInfinite then "null"
    else if d.isWhole && d.abs < 1e15 then d.toLong.toString
    else d.toString

  private def quote(sb: StringBuilder, s: String, limit: Int): Unit =
    sb.append('"')
    var i = 0
    val n = s.length
    while i < n && sb.length < limit do
      val c = s.charAt(i)
      c match
        case '"' => sb.append("\\\"")
        case '\\' => sb.append("\\\\")
        case '\n' => sb.append("\\n")
        case '\r' => sb.append("\\r")
        case '\t' => sb.append("\\t")
        case '\b' => sb.append("\\b")
        case '\f' => sb.append("\\f")
        case c if c < ' ' => sb.append(f"\\u${c.toInt}%04x")
        case c => sb.append(c)
      i += 1
    if sb.length < limit then sb.append('"')

  def parse(text: String): Json =
    val p = Parser(text)
    p.skipWs()
    val v = p.value()
    p.skipWs()
    if p.i < text.length then p.fail("unexpected text after the value")
    v

  /** Deeper input would overflow the stack, which agent code cannot catch (a fatal error). */
  private val MaxDepth = 512

  private def isHexDigit(c: Char): Boolean =
    (c >= '0' && c <= '9') ||
      (c >= 'a' && c <= 'f') ||
      (c >= 'A' && c <= 'F')

  private final class Parser(s: String):
    var i: Int = 0
    private var depth = 0

    def fail(msg: String): Nothing =
      val near = s.slice(i, math.min(s.length, i + 20))
      throw IllegalArgumentException(s"invalid JSON at offset $i: $msg (near '$near')")

    def skipWs(): Unit =
      while i < s.length && (s.charAt(i) == ' ' || s.charAt(i) == '\n' || s.charAt(i) == '\r' || s.charAt(i) == '\t')
      do i += 1

    def value(): Json =
      if i >= s.length then fail("unexpected end of input")
      s.charAt(i) match
        case '{' => nested(obj())
        case '[' => nested(arr())
        case '"' => Json.Str(str())
        case 't' => lit("true", Json.Bool(true))
        case 'f' => lit("false", Json.Bool(false))
        case 'n' => lit("null", Json.Null)
        case c if c == '-' || (c >= '0' && c <= '9') => number()
        case c => fail(s"unexpected character '$c'")

    private inline def nested(inline parse: Json): Json =
      depth += 1
      if depth > MaxDepth then fail(s"nested deeper than $MaxDepth levels")
      try parse
      finally depth -= 1

    private def lit(word: String, v: Json): Json =
      if s.startsWith(word, i) then
        i += word.length
        v
      else fail(s"expected $word")

    private def number(): Json =
      val start = i
      if s.charAt(i) == '-' then i += 1
      if i >= s.length then fail("expected a digit after '-'")
      if s.charAt(i) == '0' then
        i += 1
        if i < s.length && s.charAt(i) >= '0' && s.charAt(i) <= '9' then fail("leading zero in number")
      else if s.charAt(i) >= '1' && s.charAt(i) <= '9' then
        while i < s.length && s.charAt(i) >= '0' && s.charAt(i) <= '9' do i += 1
      else fail("expected a digit")
      if i < s.length && s.charAt(i) == '.' then
        i += 1
        val fraction = i
        while i < s.length && s.charAt(i) >= '0' && s.charAt(i) <= '9' do i += 1
        if i == fraction then fail("expected a digit after the decimal point")
      if i < s.length && (s.charAt(i) == 'e' || s.charAt(i) == 'E') then
        i += 1
        if i < s.length && (s.charAt(i) == '+' || s.charAt(i) == '-') then i += 1
        val exponent = i
        while i < s.length && s.charAt(i) >= '0' && s.charAt(i) <= '9' do i += 1
        if i == exponent then fail("expected a digit in the exponent")
      val t = s.slice(start, i)
      t.toDoubleOption match
        case Some(d) if d.isFinite => Json.Num(d)
        case Some(_) => fail(s"number out of range '$t'")
        case None => fail(s"bad number '$t'")

    private def str(): String =
      i += 1 // opening quote
      val start = i
      val n = s.length
      while i < n do
        val c = s.charAt(i)
        if c == '"' then
          val result = s.substring(start, i)
          i += 1
          return result
        else if c == '\\' then
          val sb = StringBuilder(math.max(16, i - start + 16))
          sb.underlying.append(s, start, i)
          return strEscaped(sb)
        else if c < ' ' then fail("unescaped control character in string")
        else i += 1
      fail("unterminated string")

    private def strEscaped(sb: StringBuilder): String =
      val n = s.length
      while i < n do
        val c = s.charAt(i)
        if c == '"' then
          i += 1
          return sb.toString
        else if c == '\\' then
          if i + 1 >= n then fail("unterminated escape")
          val e = s.charAt(i + 1)
          i += 2
          e match
            case '"' => sb.append('"')
            case '\\' => sb.append('\\')
            case '/' => sb.append('/')
            case 'b' => sb.append('\b')
            case 'f' => sb.append('\f')
            case 'n' => sb.append('\n')
            case 'r' => sb.append('\r')
            case 't' => sb.append('\t')
            case 'u' =>
              if i + 4 > n then fail("bad \\u escape")
              val hex = s.substring(i, i + 4)
              if !hex.forall(isHexDigit) then fail(s"bad \\u escape '$hex'")
              sb.append(Integer.parseInt(hex, 16).toChar)
              i += 4
            case other => fail(s"bad escape '\\$other'")
        else if c < ' ' then fail("unescaped control character in string")
        else
          sb.append(c)
          i += 1
      fail("unterminated string")

    private inline def parseList[A](close: Char, kind: String)(inline elem: => A): List[A] =
      i += 1 // opening '[' or '{'
      skipWs()
      if i < s.length && s.charAt(i) == close then
        i += 1
        Nil
      else
        val out = List.newBuilder[A]
        var more = true
        while more do
          skipWs()
          out += elem
          skipWs()
          if i >= s.length then fail(s"unterminated $kind")
          s.charAt(i) match
            case ',' =>
              i += 1
              skipWs()
              if i < s.length && s.charAt(i) == close then // tolerated trailing comma
                i += 1
                more = false
            case c if c == close =>
              i += 1
              more = false
            case c => fail(s"expected ',' or '$close' but found '$c'")
        out.result()

    private def arr(): Json = Json.Arr(parseList(']', "array")(value()))

    private def obj(): Json =
      val fields = parseList('}', "object"):
        if i >= s.length || s.charAt(i) != '"' then fail("expected a quoted field name")
        val k = str()
        skipWs()
        if i >= s.length || s.charAt(i) != ':' then fail("expected ':' after the field name")
        i += 1
        skipWs()
        k -> value()
      Json.Obj(fields)
