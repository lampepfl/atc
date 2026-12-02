package atc.sandbox

import dotty.tools.dotc.core.Contexts.{Context, ContextBase}
import dotty.tools.dotc.parsing.Scanners.Scanner
import dotty.tools.dotc.parsing.Tokens
import dotty.tools.dotc.reporting.StoreReporter
import dotty.tools.dotc.util.SourceFile

import scala.collection.mutable
import scala.util.control.NonFatal
import scala.util.matching.Regex

/** A violation found by the code validator. */
final case class Violation(ruleId: String, description: String, lineNumber: Int, snippet: String)

/** Lexical checks on agent code before it reaches the compiler. The API rules give early
  * diagnostics; they are not a safety boundary, which safe mode and capture checking
  * provide. The catch rules, with [[CatchArms]], are what keeps agent code from catching
  * fatal errors and the `ThreadDeath` stop signal. Each check is a linear scan without
  * parsing, with false positives and false negatives, over the text the compiler's scanner
  * reads as code. Adapted from TACIT (Apache-2.0). */
object CodeValidator:

  /** A per-line rule. One that `keepComments` is matched against the physical lines of
    * the code with only string literals blanked, since `//> using` is a comment. */
  private final case class Forbidden(
    id: String,
    regex: Regex,
    description: String,
    keepComments: Boolean = false,
    /** A rule for what safe mode admits but should not; without safe mode the API is allowed. */
    safeModeOnly: Boolean = false,
  )

  /** Throwable and the fatal error types. */
  private val FatalClasses =
    List("Throwable", "ControlThrowable", "Error", "VirtualMachineError", "StackOverflowError", "OutOfMemoryError")

  /** Supertypes of Throwable: a catch of one catches every throwable. */
  private val TopTypes = List("Any", "AnyRef", "Object", "Serializable", "Matchable")

  /** The interruption signals: the thread interrupt and the sandbox's stop signal. */
  private val StopSignals = List("InterruptedException", "ThreadDeath")

  /** Every type name whose catch could swallow a fatal error or a stop signal. Renaming one on
    * import or export (`import java.lang.Throwable as Fatal`) would defeat the catch rules,
    * in every mode. */
  private val FatalTypeNames = FatalClasses ++ TopTypes ++ StopSignals
  private val FatalTypeNameSet = FatalTypeNames.toSet
  private val FatalCatchTypeSet = (FatalClasses ++ TopTypes).toSet

  /** A regex alternative of `names`, each optionally qualified by a package or object path. */
  private def typeNameAlternatives(names: List[String]): String = raw"(?:[\w.]+\.)?(?:${names.mkString("|")})\b"

  private val CatchFatalDescription: String =
    "Catching Throwable/Error/a fatal error is forbidden; catch a specific non-fatal type instead, e.g. case _: Exception (or a RuntimeException subtype)"
  private val CatchFatalAliasDescription: String =
    "Aliasing Throwable/Error/a fatal error type is forbidden; it would defeat the ban on catching fatal throwables"

  private val forbidden: List[Forbidden] = List(
    // File IO bypass
    Forbidden("file-io-java", raw"java\.io\b".r, "Direct java.io access is forbidden; use the file API"),
    Forbidden("file-io-nio", raw"java\.nio\b".r, "Direct java.nio access is forbidden; use the file API"),
    Forbidden("file-io-scala", raw"scala\.io\b".r, "Direct scala.io access is forbidden; use the file API"),
    // Process bypass
    Forbidden("proc-builder", raw"ProcessBuilder".r, "ProcessBuilder is forbidden; use exec"),
    Forbidden("proc-runtime", raw"Runtime\.getRuntime".r, "Runtime.getRuntime is forbidden; use exec"),
    Forbidden("proc-scala", raw"\bsys\.process\b".r, "scala.sys.process is forbidden; use exec"),
    // Network bypass
    Forbidden("net-java", raw"java\.net\b".r, "Direct java.net access is forbidden; use the http API"),
    Forbidden("net-javax", raw"javax\.net\b".r, "Direct javax.net access is forbidden; use the http API"),
    Forbidden("net-http-client", raw"HttpClient".r, "HttpClient is forbidden; use the http API"),
    Forbidden("net-http-conn", raw"HttpURLConnection".r, "HttpURLConnection is forbidden; use the http API"),
    // Cast escape
    Forbidden("cast-escape", raw"\.asInstanceOf\s*\[".r, ".asInstanceOf is forbidden"),
    // Capture-checking escape hatches
    Forbidden("cc-unsafe-caps", raw"caps\.unsafe".r, "caps.unsafe explicitly escapes capture checking"),
    Forbidden("cc-unsafe-pure", raw"unsafeAssumePure".r, "unsafeAssumePure explicitly escapes capture checking"),
    Forbidden("cc-unsafe-assume", raw"unsafeAssume\w*".r, "caps.unsafe.* explicitly escapes capture checking"),
    Forbidden("cc-assume-safe", raw"assumeSafe".r, "@assumeSafe may only be used by the library"),
    // Sandbox internals
    Forbidden(
      "atc-host",
      raw"atc\.(host|agent|sandbox|perms|config|llm|ui|commands|platform)\b".r,
      "application internals are not accessible"
    ),
    Forbidden(
      "atc-runtime",
      raw"\b(?:atc\.lib\.)?Runtime\b".r,
      "Runtime.current/rootIO/rootUser/install/fileSystem/readOnlyFileSystem/processes/network are internal to the sandbox"
    ),
    // Reflection
    Forbidden("reflect-method", raw"getDeclaredMethod".r, "Reflective access is forbidden"),
    Forbidden("reflect-field", raw"getDeclaredField".r, "Reflective access is forbidden"),
    Forbidden("reflect-ctor", raw"getDeclaredConstructor".r, "Reflective access is forbidden"),
    Forbidden("reflect-accessible", raw"setAccessible".r, "Reflective access is forbidden"),
    Forbidden("reflect-java", raw"java\.lang\.reflect\b".r, "java.lang.reflect is forbidden"),
    Forbidden("reflect-scala", raw"scala\.reflect\.runtime".r, "scala.reflect.runtime is forbidden"),
    Forbidden("reflect-forname", raw"Class\.forName".r, "Class.forName is forbidden"),
    // No leading dot: backquoted `` x.`getClass` `` must be caught too (safe mode
    // allows getClass, which leaks host implementation class names). Strings and
    // comments are stripped before matching, so text false positives are impossible.
    Forbidden("reflect-getclass", raw"\bgetClass\b".r, "getClass is forbidden"),
    // JVM internals
    Forbidden("jvm-jdk-internal", raw"jdk\.internal\b".r, "jdk.internal access is forbidden"),
    Forbidden("jvm-sun", raw"\bsun\.\w+".r, "sun.* access is forbidden"),
    Forbidden("jvm-com-sun", raw"com\.sun\.\w+".r, "com.sun.* access is forbidden"),
    Forbidden("jvm-invoke", raw"java\.lang\.invoke\b".r, "java.lang.invoke is forbidden"),
    // Output bypass
    Forbidden("io-system-out", raw"System\.out\b".r, "System.out is forbidden; use println"),
    Forbidden("io-system-err", raw"System\.err\b".r, "System.err is forbidden; use println"),
    Forbidden("io-system-in", raw"System\.in\b".r, "System.in is forbidden"),
    Forbidden("io-console", raw"\bConsole\b".r, "scala.Console is forbidden; use println"),
    Forbidden("io-predef-print", raw"Predef\.print".r, "Predef.println/print is forbidden; use println"),
    // System control
    Forbidden("sys-exit", raw"System\.exit".r, "System.exit is forbidden"),
    Forbidden("sys-setprop", raw"System\.setProperty".r, "System.setProperty is forbidden"),
    Forbidden("sys-getenv", raw"System\.getenv".r, "System.getenv is forbidden"),
    Forbidden("sys-getprop", raw"System\.getProperty".r, "System.getProperty is forbidden"),
    Forbidden("sys-load", raw"System\.load\w*".r, "System.load is forbidden"),
    Forbidden(
      "sys-system-import",
      raw"\bimport\s+(?:java\.lang\.)?System\b".r,
      "Importing System or its members is forbidden; call only the permitted time/line-separator methods directly"
    ),
    Forbidden(
      "sys-scala",
      raw"\bsys\.(exit|env|props|runtime|allThreads|addShutdownHook)\b".r,
      "scala.sys.* (exit/env/props/runtime/...) is forbidden"
    ),
    // Safe mode admits both of these. `scala.util.Properties` reads any environment variable
    // or system property, the provider keys among them. `scala.runtime` is the compiler's
    // support code: `LazyVals` reaches `sun.misc.Unsafe`, and `coverage.Invoker` writes a
    // file into a directory of the caller's choice. Package `scala` is imported, so a bare
    // `runtime.` names it too.
    Forbidden(
      "sys-properties",
      raw"\bProperties(?:Trait)?\b".r,
      "scala.util.Properties is forbidden: it reads environment variables and system properties"
    ),
    Forbidden(
      "scala-runtime",
      (raw"scala\.(?:\{[^}]*\b)?runtime\b|\bLazyVals\b|\bInvoker\b|\bNonLocalReturnControl\b|" +
        raw"\b(?:import|export)\s+(?:scala\.)?runtime\b|" +
        raw"(?<![\w.])runtime\.(?:[A-Z*_{]|coverage\b|function\b|java8\b|stdLibPatches\b)").r,
      "scala.runtime is the compiler's support code and may not be used in agent code"
    ),
    Forbidden("sys-thread", raw"\bnew\s+Thread\b".r, "Creating threads is forbidden"),
    Forbidden("sys-thread2", raw"\bThread\s*\(".r, "Creating threads is forbidden"),
    // An erased type parameter bounded by a fatal type would defeat `catch-fatal`:
    // `def g[T <: Throwable] = try ... catch case _: T` erases to a catch of the
    // bound. `Any`/`AnyRef` are left out: `[T <: AnyRef]` is a common, legitimate
    // bound, and this rule targets an explicit fatal upper bound.
    Forbidden(
      "catch-fatal-bound",
      (raw"<:\s*" + typeNameAlternatives(FatalClasses ++ StopSignals)).r,
      "A type parameter bounded by Throwable/Error/a fatal type is forbidden; `case _: T` would then catch fatal throwables"
    ),
    Forbidden(
      "throwable-interrupted",
      raw"\bInterruptedException\b".r,
      "InterruptedException may not be used in agent code (throwing or catching it can defeat the interrupt/timeout)"
    ),
    Forbidden(
      "throwable-threaddeath",
      raw"\bThreadDeath\b".r,
      "ThreadDeath is the sandbox stop signal and may not be used in agent code"
    ),
    // Library catch helpers catch inside trusted code, where no catch rule can see them:
    // `Exception.allCatch` catches every throwable, the stop signal included. Safe mode
    // rejects them; without it this rule covers a qualified use, a selector and a wildcard import.
    Forbidden(
      "catch-helper",
      raw"\bcontrol\.(?:(?:\{[^}]*\b)?(?:Breaks|Exception|NonLocalReturns)\b|\*|_\b|\{\s*[*_]\s*\})".r,
      "scala.util.control.Exception, Breaks and NonLocalReturns are forbidden: they catch fatal errors, the stop signal or control throwables inside the library; use try/catch with a typed arm"
    ),
    // The REPL turns some warnings into errors (a non-local `return`); `@nowarn` would silence them.
    Forbidden(
      "nowarn",
      raw"\bnowarn\b".r,
      "@nowarn is forbidden: it would silence warnings the sandbox treats as errors, such as a non-local return"
    ),
    // Safe mode rejects the class and its companion, but admits `new StringBuilder` through
    // the alias in package `scala`, untracked: a pure function, such as the one given to
    // `Classified.map`, could write its argument into one made outside it.
    Forbidden(
      "mutable-builder",
      raw"\bStringBuilder\b".r,
      "StringBuilder is mutable state that safe mode does not track; build the string with mkString or concatenation, or a local var over an immutable collection",
      safeModeOnly = true
    ),
    // Directives
    Forbidden("directive-using", raw"//>\s*using".r, "//> using directives are forbidden", keepComments = true),
    Forbidden("directive-import", """import\s+\$""".r, "import $ directives are forbidden", keepComments = true),
    // Class loading / compiler
    Forbidden("classloader", raw"ClassLoader".r, "ClassLoader access is forbidden"),
    Forbidden("dotty-tools", raw"dotty\.tools\b".r, "dotty.tools access is forbidden"),
    Forbidden("scala-tools", raw"scala\.tools\b".r, "scala.tools access is forbidden"),
    Forbidden("scala-quoted", raw"scala\.quoted\b".r, "scala.quoted access is forbidden"),
    Forbidden(
      "language-import",
      raw"\bimport\s+(scala\.)?language\.experimental\b".r,
      "language imports are managed by the sandbox",
    ),
  )

  private[sandbox] inline def isIdentChar(c: Char): Boolean = Character.isLetterOrDigit(c) || c == '_' || c == '$'
  private[sandbox] inline def isIdentStart(c: Char): Boolean = Character.isLetter(c) || c == '_' || c == '$'

  /** Blank string literals, character literals, and comments (keeping the code of `${...}`
    * and `$name` interpolations), preserving newlines and character offsets. */
  def stripLiteralsAndComments(code: String): String = stripBoth(code)._1

  /** Blank string and character literals only; comments are kept (directives live there). */
  def stripStringLiteralsOnly(code: String): String = stripBoth(code)._2

  private lazy val scanContext: Context = (new ContextBase).initialCtx

  /** Scan `code` once with the compiler's own scanner so the checks read as code exactly
    * what the compiler reads as code. Returns `(withoutLiteralsAndComments, withoutLiteralsOnly)`.
    * Text the scanner rejects stays as it is; it does not compile. */
  private def stripBoth(code: String): (String, String) =
    val noLiterals = code.toCharArray
    def blank(buf: Array[Char], from: Int, until: Int): Unit =
      for i <- from.max(0) until until.min(buf.length) do if buf(i) != '\n' then buf(i) = ' '
    var commentSpans = List.empty[(Int, Int)]
    try
      synchronized:
        val source = SourceFile.virtual("<snippet>", code)
        given Context = scanContext.fresh.setSource(source).setReporter(StoreReporter())
        val scanner = Scanner(source)
        var tokens = 0
        val maxTokens = code.length * 2 + 1
        while scanner.token != Tokens.EOF && tokens <= maxTokens do
          val start = scanner.offset
          val token = scanner.token
          scanner.nextToken()
          tokens += 1
          if token == Tokens.STRINGLIT || token == Tokens.STRINGPART || token == Tokens.CHARLIT then
            blank(noLiterals, start, scanner.lastOffset)
        commentSpans = scanner.comments.map(comment => (comment.span.start, comment.span.end)).toList
    catch case NonFatal(_) => ()
    val noComments = noLiterals.clone()
    commentSpans.foreach((start, end) => blank(noComments, start, end))
    (String(noComments), String(noLiterals))

  private val CatchAllDescription: String =
    "A bare catch-all also catches fatal errors and the sandbox stop signal; catch a specific non-fatal type instead, e.g. case _: Exception"

  private val FatalImportAliasDescription: String =
    "Renaming Throwable/Error/a fatal type on import or export is forbidden; it would defeat the ban on catching fatal throwables"
  private val CatchExtractorDescription: String =
    "A catch arm must be a typed pattern such as case e: IllegalStateException; an extractor or identifier pattern (case NonFatal(e), case Handler()) runs code that can match fatal errors and the sandbox stop signal"
  private val CatchHandlerDescription: String =
    "The handler of `catch` must be written as `case` arms; a handler value (a PartialFunction) cannot be checked for catching fatal errors"
  private val TypeParamCatchDescription: String =
    "Catching a type parameter or abstract type member (`case _: T`) is forbidden: it erases to a catch of its bound and so catches fatal errors; catch a specific non-fatal type instead"

  /** `kw` at `i` as a whole word. */
  private[sandbox] def keywordAt(code: String, i: Int, kw: String): Boolean =
    code.regionMatches(i, kw, 0, kw.length) &&
      (i == 0 || !isIdentChar(code.charAt(i - 1))) &&
      (i + kw.length >= code.length || !isIdentChar(code.charAt(i + kw.length)))

  private val ImportAliasDescription: String =
    "Import aliases are forbidden when safe mode is off because they can hide restricted packages, classes, and methods from validation"

  /** Offsets of `as` / `=>` aliases inside `import` and `export` statements, and separately
    * those that rename a fatal type. Selectors may span multiple lines, so a per-line regex
    * is not sufficient. */
  private final case class ImportAliases(all: List[Int], fatal: List[Int])
  private def importAliasOffsets(code: String): ImportAliases =
    val hits = List.newBuilder[Int]
    val fatal = List.newBuilder[Int]
    val len = code.length
    var i = 0
    while i < len do
      val clauseLen =
        if keywordAt(code, i, "import") then "import".length
        else if keywordAt(code, i, "export") then "export".length
        else 0
      if clauseLen > 0 then
        var k = i + clauseLen
        var braces = 0
        var brackets = 0
        var parens = 0
        var stop = false
        var previousName = "" // the selector an `as`/`=>` renames
        def alias(at: Int): Unit =
          hits += at
          if FatalTypeNameSet.contains(previousName) then fatal += at
        while k < len && !stop do
          code.charAt(k) match
            case '{' => braces += 1; k += 1
            case '}' => braces = math.max(0, braces - 1); k += 1
            case '[' => brackets += 1; k += 1
            case ']' => brackets = math.max(0, brackets - 1); k += 1
            case '(' => parens += 1; k += 1
            case ')' => parens = math.max(0, parens - 1); k += 1
            case '=' if k + 1 < len && code.charAt(k + 1) == '>' => alias(k); k += 2
            case c if isIdentStart(c) =>
              val start = k
              while k < len && isIdentChar(code.charAt(k)) do k += 1
              if keywordAt(code, start, "as") then alias(start) else previousName = code.substring(start, k).nn
            case ';' if braces == 0 && brackets == 0 && parens == 0 => stop = true; k += 1
            case '\n' if braces == 0 && brackets == 0 && parens == 0 =>
              var before = k - 1
              while before >= 0 &&
                (code.charAt(before) == ' ' || code.charAt(before) == '\t' || code.charAt(before) == '\r')
              do before -= 1
              var after = k + 1
              while after < len && (code.charAt(after) == ' ' || code.charAt(after) == '\t') do after += 1
              val continues = (before >= 0 && (code.charAt(before) == '.' || code.charAt(before) == ',')) ||
                (after < len && code.charAt(after) == '.')
              if !continues then stop = true
              k += 1
            case _ => k += 1
        i = k
      else i += 1
    ImportAliases(hits.result(), fatal.result())

  /** Offsets of `type Alias[...] = RHS` declarations whose top-level RHS (outside `[...]`
    * type arguments, across parens, type lambdas, match types, and lines) names a fatal type. */
  private def fatalTypeAliasOffsets(code: String): List[Int] =
    val hits = List.newBuilder[Int]
    val len = code.length
    def skipWs(from: Int): Int =
      var k = from
      while k < len &&
        (code.charAt(k) == ' ' || code.charAt(k) == '\t' || code.charAt(k) == '\n' || code.charAt(k) == '\r')
      do k += 1
      k
    def lineIndent(pos: Int): Int =
      var s = pos
      while s > 0 && code.charAt(s - 1) != '\n' do s -= 1
      var ind = 0
      while s < len && (code.charAt(s) == ' ' || code.charAt(s) == '\t') do
        ind += (if code.charAt(s) == '\t' then 8 else 1)
        s += 1
      ind
    var i = 0
    while i < len do
      if isIdentStart(code.charAt(i)) then
        val start = i
        while i < len && isIdentChar(code.charAt(i)) do i += 1
        if keywordAt(code, start, "type") then
          val declIndent = lineIndent(start)
          var k = skipWs(i)
          val nameEnd = CatchArms.readTypeIdentEnd(code, k)
          if nameEnd > k then
            k = skipWs(nameEnd)
            if k < len && code.charAt(k) == '[' then
              val close = CatchArms.matchingBracket(code, k)
              if close > k then k = skipWs(close + 1)
            if k < len && code.charAt(k) == '=' && (k + 1 >= len || code.charAt(k + 1) != '>') then
              k = skipWs(k + 1)
              val rhsStart = k
              var brackets = 0
              var parens = 0
              var braces = 0
              var inMatch = false
              var stop = false
              while k < len && !stop do
                val ch = code.charAt(k)
                if ch == '[' then { brackets += 1; k += 1 }
                else if ch == ']' then { brackets = math.max(0, brackets - 1); k += 1 }
                else if ch == '(' then { parens += 1; k += 1 }
                else if ch == ')' then { parens = math.max(0, parens - 1); k += 1 }
                else if ch == '{' then
                  if inMatch || braces > 0 then { braces += 1; k += 1 }
                  else stop = true
                else if ch == '}' then
                  if braces > 0 then { braces -= 1; k += 1 }
                  else stop = true
                else if ch == ';' && brackets == 0 && parens == 0 && braces == 0 then stop = true
                else if isIdentStart(ch) && brackets == 0 && parens == 0 && keywordAt(code, k, "match") then
                  inMatch = true
                  k += "match".length
                else if ch == '\n' && brackets == 0 && parens == 0 && braces == 0 then
                  var before = k - 1
                  while before >= rhsStart &&
                    (code.charAt(before) == ' ' || code.charAt(before) == '\t' || code.charAt(before) == '\r')
                  do before -= 1
                  var after = k + 1
                  while after < len && (code.charAt(after) == ' ' || code.charAt(after) == '\t') do after += 1
                  val endsWithLambda =
                    before >= rhsStart + 2 && code.charAt(before) == '>' && code.charAt(before - 1) == '>' &&
                      code.charAt(before - 2) == '='
                  val endsWithMatch =
                    before >= rhsStart + 4 && keywordAt(code, before - 4, "match")
                  val matchContinues =
                    if !inMatch then false
                    else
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
                      tok < len && (ind > declIndent || keywordAt(code, tok, "case"))
                  val continues =
                    endsWithLambda || endsWithMatch || matchContinues ||
                      (before >= rhsStart &&
                        (code.charAt(before) == '|' || code.charAt(before) == '&' || code.charAt(before) == '.')) ||
                      (after < len &&
                        (code.charAt(after) == '|' || code.charAt(after) == '&' || code.charAt(after) == '.'))
                  if !continues then stop = true
                  k += 1
                else k += 1
              val rhs = code.substring(rhsStart, k)
              if CatchArms.topLevelTypeNames(rhs).exists(FatalTypeNameSet.contains) then hits += start
      else i += 1
    hits.result()

  private val dotWhitespace = raw"\s*\.\s*".r
  private val importOrExport = raw"\b(?:import|export)\b".r
  private def squeezeDots(line: String): String = dotWhitespace.replaceAllIn(line, ".")

  /** Join physical lines connected by member-access dots or multiline `{ ... }` import/export
    * clauses so `java.\n io` and `import scala.{\n runtime\n}` are seen on one logical line.
    * Returns `(line, startIndex)`. */
  private def logicalLines(strippedLines: Array[String]): List[(String, Int)] =
    def braceDelta(s: String): Int = s.count(_ == '{') - s.count(_ == '}')
    val result = List.newBuilder[(String, Int)]
    var i = 0
    while i < strippedLines.length do
      val start = i
      val sb = StringBuilder(strippedLines(i))
      var importBraces =
        if importOrExport.findFirstIn(strippedLines(i)).isDefined then braceDelta(strippedLines(i)).max(0) else 0
      while i + 1 < strippedLines.length &&
        (importBraces > 0 || sb.toString.trim.endsWith(".") || strippedLines(i + 1).trim.startsWith("."))
      do
        val next = strippedLines(i + 1)
        sb.append(' ').append(next)
        if importBraces > 0 || importOrExport.findFirstIn(next).isDefined then
          importBraces = (importBraces + braceDelta(next)).max(0)
        i += 1
      result += ((squeezeDots(sb.toString), start))
      i += 1
    result.result()

  /** The violations in `code`. Safe mode resolves an import alias before admitting an API, so
    * aliases are allowed there; without it this check is the remaining barrier, and an alias
    * must not hide a forbidden API. `extraAbstractTypes` carries abstract type member names
    * declared in earlier REPL rounds of the same session. */
  def validate(
    code: String,
    safeMode: Boolean = false,
    extraAbstractTypes: Set[String] = Set.empty,
  ): List[Violation] =
    // Backticks may quote ordinary identifiers (`Runtime.`rootIO``,
    // `java.`io``) without changing what they resolve to. Blank them so the
    // dotted-token normalization and forbidden patterns see the real name while
    // character offsets/newlines remain stable for diagnostics.
    val (rawStripped, rawStringStripped) = stripBoth(code)
    val stripped = rawStripped.replace('`', ' ')
    val originalLines = code.linesIterator.toArray
    val stringStripped = rawStringStripped.replace('`', ' ').linesIterator.zipWithIndex.toList
    val logical = logicalLines(stripped.linesIterator.toArray)
    /** The violation of `pattern` on line `idx`, quoting the original source. */
    def violation(pattern: Forbidden, idx: Int, fallback: String): Violation =
      Violation(pattern.id, pattern.description, idx + 1, originalLines.lift(idx).getOrElse(fallback).trim)
    val perLine =
      for
        pattern <- forbidden
        if safeMode || !pattern.safeModeOnly
        lines = if pattern.keepComments then stringStripped else logical
        (line, idx) <- lines
        if pattern.regex.findFirstIn(line).isDefined
      yield violation(pattern, idx, line)
    def at(id: String, description: String, pos: Int): Violation =
      val idx = stripped.substring(0, pos).count(_ == '\n')
      Violation(id, description, idx + 1, originalLines.lift(idx).getOrElse("").trim)
    val catches = CatchArms.scan(stripped)
    // Every typed catch arm's ascriptions are checked uniformly (single-line, multi-line,
    // parenthesized, union, and `|` alternatives) via `CatchArms`. Structural/refinement
    // types (`case _: {}`) erase to Object and catch fatal throwables just like `Any`.
    val fatalArms = catches.typedArms.collect:
      case (offset, typed)
          if typed.contains('{') || {
            val names = CatchArms.topLevelTypeNames(typed)
            names.isEmpty || names.exists(FatalCatchTypeSet.contains)
          } =>
        at("catch-fatal", CatchFatalDescription, offset)
    val catchIssues = catches.catchAlls.map(at("catch-all", CatchAllDescription, _)) ++
      catches.extractors.map(at("catch-extractor", CatchExtractorDescription, _)) ++ fatalArms ++
      catches.handlers.map(at("catch-handler", CatchHandlerDescription, _))
    val fatalAliases = fatalTypeAliasOffsets(stripped).map(at("catch-fatal-alias", CatchFatalAliasDescription, _))
    val aliases = importAliasOffsets(stripped)
    val importAliases =
      aliases.fatal.map(at("import-fatal-alias", FatalImportAliasDescription, _)) ++
        (if safeMode then Nil else aliases.all.map(at("import-alias", ImportAliasDescription, _)))
    val abstractTypes = extraAbstractTypes ++ CatchArms.abstractTypeNames(stripped)
    val abstractTypeCatches =
      if abstractTypes.isEmpty then Nil
      else
        catches.typedArms.collect:
          case (offset, typed) if CatchArms.topLevelTypeNames(typed).exists(abstractTypes.contains) =>
            at("catch-type-param", TypeParamCatchDescription, offset)
    perLine ++ catchIssues ++ fatalAliases ++ importAliases ++ abstractTypeCatches

  def formatErrors(violations: List[Violation]): String =
    val header = s"Code validation failed (${violations.size} violation${if violations.size == 1 then "" else "s"}):"
    val details = violations.map(v => s"  [${v.ruleId}] Line ${v.lineNumber}: ${v.description}\n    > ${v.snippet}")
    (header :: details).mkString("\n")
