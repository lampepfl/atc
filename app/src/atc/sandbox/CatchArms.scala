package atc.sandbox

import CodeValidator.{isIdentChar, isIdentStart, keywordAt}

import scala.collection.mutable

/** The analysis behind [[CodeValidator]]'s catch rules: the arms of every `catch`, and the
  * names that stand for an unknown type at run time. It reads code whose string literals
  * and comments are already blanked. */
private[sandbox] object CatchArms:
  private inline def isSpace(c: Char): Boolean = c == ' ' || c == '\t' || c == '\n' || c == '\r'
  private val OperatorChars = "!#%&*+-/:<=>?@\\^|~"
  private[sandbox] inline def isOpChar(c: Char): Boolean = OperatorChars.indexOf(c) >= 0
  private val TypeSyntaxOps = Set("|", "&", "=>", "=>>", "<:", ">:", "=", "?")

  /** End offset of an identifier or operator type name starting at `from`, or `from` if none. */
  private[sandbox] def readTypeIdentEnd(code: String, from: Int): Int =
    if from >= code.length then from
    else if isIdentStart(code.charAt(from)) then
      var k = from + 1
      while k < code.length && isIdentChar(code.charAt(k)) do k += 1
      k
    else if isOpChar(code.charAt(from)) then
      var k = from + 1
      while k < code.length && isOpChar(code.charAt(k)) do k += 1
      k
    else from

  /** What [[scan]] found: the character offsets of the offending `case` keywords
    * (`catchAlls` and `extractors`), every typed arm as its offset and the text of each
    * ascription (`typedArms`), and the offsets of `catch` handlers that are not `case`
    * arms at all (`handlers`: a `PartialFunction` value hides its arms from every rule). */
  final case class Scan(
    catchAlls: List[Int],
    extractors: List[Int],
    typedArms: List[(Int, String)],
    handlers: List[Int]
  )

  /** The arms of every `catch` in `code`, in one linear pass. Only `case`s belonging to a
    * `catch` are considered, so `match` arms and `.recover { case _ => }` are untouched.
    * An arm is a bare catch-all when any alternative is `_` or a lowercase binder without a
    * type ascription, which also catches the `ThreadDeath` stop signal and fatal errors.
    * `case _: T` is typed instead (and every alternative of a `|` pattern must be typed).
    * Any other arm is an extractor or identifier pattern (`case NonFatal(e)`, `case a op b`,
    * `case Stop`), whose `unapply` or `equals` is code that can match any throwable.
    * Braceless regions end at `finally`, a depth-0 `}`, or a depth-0 line indented no deeper
    * than the `catch` that does not start with `case`. A braceless nested `match` with a
    * `case _` inside such an arm is an accepted false positive; braced nested matches are
    * never flagged. */
  def scan(code: String): Scan =
    if !code.contains("catch") then return Scan(Nil, Nil, Nil, Nil) // no catch, no scan
    val len = code.length
    val hits = List.newBuilder[Int]
    val extractors = List.newBuilder[Int]
    val typedArms = List.newBuilder[(Int, String)]
    val handlers = List.newBuilder[Int]

    def skipWs(from: Int): Int =
      var k = from
      while k < len && isSpace(code.charAt(k)) do k += 1
      k

    def identEnd(from: Int): Int =
      var k = from
      while k < len && isIdentChar(code.charAt(k)) do k += 1
      k

    def opEnd(from: Int): Int =
      var k = from
      while k < len && OperatorChars.contains(code.charAt(k)) do k += 1
      k

    /** Whether the arm's pattern ends at `k`, at its `=>` or an `if` guard. */
    def armEnds(k: Int): Boolean =
      (code.charAt(k) == '=' && k + 1 < len && code.charAt(k + 1) == '>') || keywordAt(code, k, "if")

    /** Classify a `catch` arm at `caseOffset`, its pattern starting at `i0`.
      * Parses `|`-separated pattern alternatives (including parenthesized groups and `@`
      * binders) up to the arm's `=>` or `if` guard, collecting every type ascription and
      * flagging any untyped catch-all alternative or extractor/identifier pattern. */
    def checkArm(caseOffset: Int, i0: Int): Unit =
      val ascriptions = List.newBuilder[String]
      var hasCatchAll = false
      var hasExtractor = false
      var k = i0

      def readTypeAscription(): String =
        val start = k
        var depth = 0
        var done = false
        while k < len && !done do
          val c = code.charAt(k)
          if depth == 0 && (armEnds(k) || c == ')' || c == ']' || c == ',') then done = true
          else if depth == 0 && c == '|' && opEnd(k) == k + 1 then done = true
          else
            if c == '(' || c == '[' then depth += 1
            else if c == ')' || c == ']' then depth -= 1
            k += 1
        code.substring(start, k).nn

      def parseAlternative(inParen: Boolean): Unit =
        k = skipWs(k)
        // Consume any chain of `binder @` prefixes.
        var parsingPrefix = true
        while parsingPrefix && k < len do
          val c = code.charAt(k)
          if c == '_' || (isIdentStart(c) && c.isLower) then
            val end = identEnd(k)
            val next = skipWs(end)
            if next < len && code.charAt(next) == '@' && opEnd(next) == next + 1 then
              k = skipWs(next + 1)
            else parsingPrefix = false
          else parsingPrefix = false

        if k >= len then hasExtractor = true
        else
          val c = code.charAt(k)
          if c == '(' then
            k += 1
            parseGroup(inParen = true)
            k = skipWs(k)
            if k < len && code.charAt(k) == ')' then k += 1
            else hasExtractor = true
          else if c == '_' || (isIdentStart(c) && c.isLower) then
            val end = identEnd(k)
            val next = skipWs(end)
            if next >= len || armEnds(next) || (inParen && code.charAt(next) == ')') ||
              (code.charAt(next) == '|' && opEnd(next) == next + 1)
            then
              hasCatchAll = true
              k = next
            else if code.charAt(next) == ':' && opEnd(next) == next + 1 then
              k = next + 1
              val typed = readTypeAscription()
              if typed.trim.isEmpty then hasExtractor = true
              else ascriptions += typed
            else
              // Followed by `(`, `.`, or an infix operator: extractor or path pattern.
              hasExtractor = true
              k = end
          else
            hasExtractor = true

      def parseGroup(inParen: Boolean): Unit =
        var more = true
        while more && k < len && !hasExtractor do
          parseAlternative(inParen)
          k = skipWs(k)
          if k < len && code.charAt(k) == '|' && opEnd(k) == k + 1 then k += 1
          else more = false

      parseGroup(inParen = false)
      k = skipWs(k)
      if !hasExtractor && (k >= len || !armEnds(k)) then hasExtractor = true

      if hasExtractor then extractors += caseOffset
      else if hasCatchAll then hits += caseOffset
      else
        val found = ascriptions.result()
        if found.isEmpty then extractors += caseOffset
        else found.foreach(typed => typedArms += ((caseOffset, typed)))

    /** Braced form: arms are the depth-1 `case`s inside `catch { ... }`. */
    def scanBraced(open: Int): Unit =
      var k = open + 1
      var depth = 1
      while k < len && depth > 0 do
        val c = code.charAt(k)
        if c == '{' then
          depth += 1
          k += 1
        else if c == '}' then
          depth -= 1
          k += 1
        else if depth == 1 && isIdentStart(c) then
          val end = identEnd(k)
          if keywordAt(code, k, "case") then checkArm(k, end)
          k = end
        else k += 1

    /** Braceless form: arms at depth 0 until the region ends (see above). */
    def scanBraceless(from: Int, catchIndent: Int): Unit =
      var k = from
      var depth = 0
      var stop = false
      while k < len && !stop do
        val c = code.charAt(k)
        if c == '{' || c == '(' then
          depth += 1
          k += 1
        else if c == '}' then
          if depth == 0 then stop = true else depth -= 1
          k += 1
        else if c == ')' then
          if depth > 0 then depth -= 1
          k += 1
        else if c == '\n' && depth == 0 then
          // The next line: a `case` is a further arm; blank lines and CR are skipped.
          var tok = k + 1
          var ind = 0
          var scanning = true
          while tok < len && scanning do
            code.charAt(tok) match
              case ' ' => ind += 1; tok += 1
              case '\t' => ind += 8; tok += 1
              case '\r' => tok += 1
              case '\n' => ind = 0; tok += 1
              case _ => scanning = false
          if tok >= len then stop = true
          else if keywordAt(code, tok, "case") then () // a further arm; keep scanning
          else if keywordAt(code, tok, "finally") then stop = true
          else if ind <= catchIndent then stop = true
          k += 1
        else if depth == 0 && isIdentStart(c) then
          val end = identEnd(k)
          if keywordAt(code, k, "case") then checkArm(k, end)
          k = end
        else k += 1

    var i = 0
    while i < len do
      if isIdentStart(code.charAt(i)) then
        val end = identEnd(i)
        if keywordAt(code, i, "catch") then
          val j = skipWs(end)
          if j < len && code.charAt(j) == '{' then
            // `catch { h }` is a handler value as much as `catch h`: the arms must be right there.
            if keywordAt(code, skipWs(j + 1), "case") then scanBraced(j) else handlers += i
          else if !keywordAt(code, j, "case") then handlers += i
          else
            // the indent of the catch keyword's own line
            var s = i
            while s > 0 && code.charAt(s - 1) != '\n' do s -= 1
            var ind = 0
            while s < len && (code.charAt(s) == ' ' || code.charAt(s) == '\t') do
              ind += (if code.charAt(s) == '\t' then 8 else 1)
              s += 1
            scanBraceless(j, ind)
        i = end
      else i += 1
    Scan(hits.result(), extractors.result(), typedArms.result(), handlers.result())

  // Catching a name that stands for an unknown type at run time erases to a catch of
  // its bound (Object for the default/`Any`/`AnyRef` bound), so `case _: T` inside
  // `def f[T]`, and `case _: X` under an abstract `type X`, swallow fatal throwables
  // exactly like `case _: Throwable`. Both are demonstrated to catch a real
  // StackOverflowError in the sandbox. A regex cannot tell such a name from a concrete
  // class, so correlate: collect the names declared as type parameters or as abstract
  // type members, then reject a catch arm whose ascription names one of them.
  private val TypeParamKeywords = Set("def", "class", "trait", "enum", "given", "extension", "type")

  /** Split a type-parameter list on its top-level commas (a comma inside a nested
    * `[...]`/`(...)`, as in `[T <: Map[K, V]]`, does not separate parameters). */
  private def splitTopLevel(inner: String): List[String] =
    val segs = List.newBuilder[String]
    var depth = 0
    var start = 0
    var i = 0
    while i < inner.length do
      inner.charAt(i) match
        case '[' | '(' => depth += 1
        case ']' | ')' => depth -= 1
        case ',' if depth == 0 => segs += inner.substring(start, i); start = i + 1
        case _ => ()
      i += 1
    segs += inner.substring(start)
    segs.result()

  /** Find the matching `]` for the `[` at `open`, tracking nested brackets across lines;
    * returns `-1` if unbalanced. */
  private[sandbox] def matchingBracket(code: String, open: Int): Int =
    var depth = 1
    var i = open + 1
    while i < code.length && depth > 0 do
      code.charAt(i) match
        case '[' => depth += 1
        case ']' => depth -= 1
        case _ => ()
      i += 1
    if depth == 0 then i - 1 else -1

  private def skipWsIn(code: String, from: Int): Int =
    var i = from
    while i < code.length && isSpace(code.charAt(i)) do i += 1
    i

  private def extractParamNames(inner: String): List[String] =
    splitTopLevel(inner).flatMap: seg =>
      val trimmed = seg.trim
      val body =
        if (trimmed.startsWith("+") || trimmed.startsWith("-")) &&
          trimmed.length > 1 && !isOpChar(trimmed.charAt(1))
        then trimmed.substring(1).trim
        else trimmed
      val end = readTypeIdentEnd(body, 0)
      Option.when(end > 0)(body.substring(0, end))

  private def matchingParen(code: String, open: Int): Int =
    var depth = 1
    var i = open + 1
    while i < code.length && depth > 0 do
      code.charAt(i) match
        case '(' => depth += 1
        case ')' => depth -= 1
        case _ => ()
      i += 1
    if depth == 0 then i - 1 else -1

  /** The names declared anywhere in `code` as a type parameter (including multiline,
    * nested-bound, operator-named, clause-interleaved, and Scala 3 polymorphic lambda `[T] =>`
    * parameters, with variance and bounds stripped) or as an abstract type member (`type X`,
    * `type X <: Foo`). A concrete alias (`type X = Foo`) is not one of them: `case _: X` then
    * tests `Foo`, and `catch-fatal-alias` covers an alias of a fatal type. */
  def abstractTypeNames(code: String): Set[String] =
    val names = mutable.Set[String]()
    val len = code.length
    var i = 0
    while i < len do
      val c = code.charAt(i)
      if c == '[' then
        val close = matchingBracket(code, i)
        if close > i then
          val after = skipWsIn(code, close + 1)
          // Polymorphic function `[T] => ...` or type lambda `[T] =>> ...`.
          if after + 1 < len && code.charAt(after) == '=' && code.charAt(after + 1) == '>' then
            names ++= extractParamNames(code.substring(i + 1, close))
        i += 1
      else if isIdentStart(c) then
        val start = i
        while i < len && isIdentChar(code.charAt(i)) do i += 1
        val word = code.substring(start, i)
        if TypeParamKeywords.contains(word) then
          var k = skipWsIn(code, i)
          if word == "type" && k < len then
            val nameEnd = readTypeIdentEnd(code, k)
            if nameEnd > k then
              val typeName = code.substring(k, nameEnd)
              k = skipWsIn(code, nameEnd)
              if k < len && code.charAt(k) == '[' then
                val close = matchingBracket(code, k)
                if close > k then
                  names ++= extractParamNames(code.substring(k + 1, close))
                  k = skipWsIn(code, close + 1)
              // Concrete alias if followed by `=` (and not `=>`).
              val isAlias = k < len && code.charAt(k) == '=' && (k + 1 >= len || code.charAt(k + 1) != '>')
              if !isAlias then names += typeName
          else
            // Skip an operator declaration name right after `def` (e.g. `def +:[T]`, `def ==[T]`).
            var scan =
              if word == "def" && k < len && isOpChar(code.charAt(k)) then readTypeIdentEnd(code, k)
              else k
            // Scan ahead on the declaration header up to `=`, `{`, `:`, `extends`, or `;`,
            // skipping balanced `(...)` clauses so interleaved `[T]` clauses are captured too.
            var scanning = true
            while scan < len && scanning do
              val ch = code.charAt(scan)
              if ch == '[' then
                val close = matchingBracket(code, scan)
                if close > scan then
                  names ++= extractParamNames(code.substring(scan + 1, close))
                  scan = close + 1
                else scanning = false
              else if ch == '(' then
                val close = matchingParen(code, scan)
                if close > scan then scan = close + 1 else scanning = false
              else if ch == '{' || ch == '=' || ch == ':' || ch == ';' then scanning = false
              else if ch == '\n' then
                // A type/value parameter clause may continue on the next line if indented with `[` or `(`.
                val next = skipWsIn(code, scan + 1)
                if next < len && (code.charAt(next) == '[' || code.charAt(next) == '(') then scan = next
                else scanning = false
              else if isIdentStart(ch) && keywordAt(code, scan, "extends") then scanning = false
              else scan += 1
      else i += 1
    names.toSet

  /** The top-level type names of a type ascription (excluding type arguments inside `[...]`
    * and qualifier prefixes before `.`), which is what a `case _: T` arm tests at run time.
    * Final segments of dotted paths (`a.X`, `java.lang.Throwable`) and operator type names
    * (`!!`) are kept so qualified fatal types, operator aliases, and path-dependent abstract
    * types are detected. */
  def topLevelTypeNames(ascription: String): Set[String] =
    val names = mutable.Set[String]()
    var depth = 0
    var i = 0
    while i < ascription.length do
      val c = ascription.charAt(i)
      if c == '[' then
        depth += 1
        i += 1
      else if c == ']' then
        depth -= 1
        i += 1
      else if isIdentStart(c) then
        val start = i
        while i < ascription.length && isIdentChar(ascription.charAt(i)) do i += 1
        val after = skipWsIn(ascription, i)
        val isQualifier = after < ascription.length && ascription.charAt(after) == '.'
        if depth == 0 && !isQualifier then names += ascription.substring(start, i).nn
      else if isOpChar(c) then
        val start = i
        while i < ascription.length && isOpChar(ascription.charAt(i)) do i += 1
        val op = ascription.substring(start, i).nn
        val after = skipWsIn(ascription, i)
        val isQualifier = after < ascription.length && ascription.charAt(after) == '.'
        if depth == 0 && !isQualifier && !TypeSyntaxOps.contains(op) then names += op
      else i += 1
    names.toSet
