package atc.perms

import atc.platform.Platform

import java.net.{InetAddress, UnknownHostException}
import java.util.Locale
import scala.annotation.tailrec
import scala.util.Try

/** Glob matching for command lines and host names: `*` matches any sequence of characters,
  * everything else is literal. Adapted from TACIT. */
object GlobMatcher:
  private val WindowsExecutableSuffixes = List(".exe", ".com", ".cmd", ".bat")

  // ── wildcard globbing ─────────────────────────────────────────────

  /** Full-string glob matching without regex compilation. A `*` matches any characters, line
    * terminators included: a rendered argument may hold U+2028, and a deny pattern must still
    * match past it. */
  def matches(value: String, pattern: String): Boolean = matches(value, pattern, 0, 0)

  /** [[matches]], comparing the characters of `value` in `[foldFrom, foldUntil)` without case. */
  private def matches(value: String, pattern: String, foldFrom: Int, foldUntil: Int): Boolean =
    // Upper case first: a file system that ignores case takes `ſ` for `s`, and NTFS `ı` for
    // `i`, which are lower case already.
    def fold(c: Char) = Character.toLowerCase(Character.toUpperCase(c))
    def same(p: Char, index: Int) =
      val v = value.charAt(index)
      p == v || (index >= foldFrom && index < foldUntil && fold(p) == fold(v))
    var valueIndex = 0
    var patternIndex = 0
    var starIndex = -1
    var retryValueIndex = -1

    while valueIndex < value.length do
      if patternIndex < pattern.length && pattern.charAt(patternIndex) == '*' then
        starIndex = patternIndex
        patternIndex += 1
        retryValueIndex = valueIndex
      else if patternIndex < pattern.length && same(pattern.charAt(patternIndex), valueIndex) then
        patternIndex += 1
        valueIndex += 1
      else if starIndex >= 0 then
        retryValueIndex += 1
        valueIndex = retryValueIndex
        patternIndex = starIndex + 1
      else return false

    while patternIndex < pattern.length && pattern.charAt(patternIndex) == '*' do patternIndex += 1
    patternIndex == pattern.length

  // ── command & assignment matching ─────────────────────────────────

  private[perms] final case class CompiledCommandPattern(
    raw: String,
    normalized: String,
    startsWithAssignment: Boolean,
  )

  private[perms] final case class NormalizedCommand(
    primary: String,
    withSuffix: Option[String],
    startsWithAssignment: Boolean,
    isPattern: Boolean = false,
  )

  private[perms] def compileCommandPattern(pattern: String): CompiledCommandPattern =
    val trimmed = pattern.trim
    CompiledCommandPattern(
      raw = pattern,
      normalized = normalizeCommand(trimmed, isPattern = true),
      startsWithAssignment = assignmentEnd(trimmed, allowWildcardName = true).isDefined,
    )

  private[perms] def normalizeCommandLine(commandLine: String, isPattern: Boolean = false): NormalizedCommand =
    val trimmed = commandLine.trim
    val primary = normalizeCommand(trimmed, isPattern = isPattern)
    val withSuffix =
      if Platform.isWindows then
        val alt = normalizeCommand(trimmed, isPattern = isPattern, stripSuffix = false)
        Option.when(alt != primary)(alt)
      else None
    NormalizedCommand(primary, withSuffix, assignmentEnd(trimmed, allowWildcardName = true).isDefined, isPattern)

  private[perms] def matchesCompiledCommand(cmd: NormalizedCommand, pattern: CompiledCommandPattern): Boolean =
    matchesWhole(cmd.primary, pattern.normalized) ||
      cmd.withSuffix.exists(matchesWhole(_, pattern.normalized))

  private[perms] def permitsCompiledCommand(cmd: NormalizedCommand, pattern: CompiledCommandPattern): Boolean =
    cmd.startsWithAssignment == pattern.startsWithAssignment &&
      (permitsNormalized(cmd.primary, pattern.normalized, cmd.isPattern) ||
        cmd.withSuffix.exists(permitsNormalized(_, pattern.normalized, cmd.isPattern)))

  /** Command-line matching. A pattern containing `*` matches as a glob. One without `*` matches
    * the command line it equals and any command line it is a word prefix of: `"ls"` permits
    * `ls -la` and `"git status"` permits `git status --short`, while `"git diff*"` also permits
    * `git difftool`. */
  def matchesCommand(commandLine: String, pattern: String): Boolean =
    matchesCompiledCommand(normalizeCommandLine(commandLine), compileCommandPattern(pattern))

  /** [[matchesCommand]] for an allow pattern. A line and a pattern that both begin with
    * `NAME=value` match in two parts: the assignment against the pattern's assignment, then the
    * command against the rest of the pattern, which matches any command when empty. The agent
    * chooses the value, so a `*` in it must not reach the command: `PATH=* npm *` does not permit
    * `PATH="x npm y" make`. Deny patterns keep matching the whole line, so one whose `*` spans the
    * value and the command (`FOO=*curl*`) still refuses `FOO=1 curl x`. */
  def permitsCommand(commandLine: String, pattern: String): Boolean =
    val normPattern = normalizeCommand(pattern.trim, isPattern = true)
    val cmd = normalizeCommandLine(commandLine)
    permitsNormalized(cmd.primary, normPattern) ||
    cmd.withSuffix.exists(permitsNormalized(_, normPattern))

  private def permitsNormalized(command: String, p: String, allowWildcardInCommand: Boolean = false): Boolean =
    def matchesPart(value: String, pat: String): Boolean =
      if pat.contains('*') then matches(value, pat) else value == pat
    def splitAssign(s: String, end: Int): (String, String) =
      val eq = s.indexOf('=')
      (s.substring(0, eq), s.substring(eq + 1, end))
    (
      assignmentEnd(command, allowWildcardName = allowWildcardInCommand),
      assignmentEnd(p, allowWildcardName = true)
    ) match
      case (Some(commandEnd), Some(patternEnd)) =>
        val (cmdName, cmdVal) = splitAssign(command, commandEnd)
        val (patName, patVal) = splitAssign(p, patternEnd)
        val rest = p.substring(patternEnd).trim
        matchesPart(cmdName, patName) && matchesPart(cmdVal, patVal) &&
        (rest.isEmpty || permitsNormalized(command.substring(commandEnd).trim, rest, allowWildcardInCommand))
      case (None, None) => matchesWhole(command, p)
      case _ => false

  private def matchesWhole(command: String, p: String): Boolean =
    val (from, until) = programWord(command)
    if p.isEmpty then false
    else if p.contains('*') then matches(command, p, from, until)
    else matches(command, p, from, until) || matches(command, p + " *", from, until)

  /** Where the program word of a command line lies, after a leading `NAME=value`. Where program
    * lookup ignores case, on Windows and on macOS as APFS is formatted, a pattern is compared
    * with it without case: `BASH` runs `bash` there, so a deny on `bash` must refuse it.
    * Arguments keep their case. Empty where names that differ in case are different programs. */
  private def programWord(command: String): (Int, Int) =
    if !Platform.caseInsensitivePaths then (0, 0)
    else
      val start = assignmentEnd(command, allowWildcardName = true).fold(0)(skipSpaces(command, _))
      (start, wordEnd(command, start))

  private def skipSpaces(value: String, from: Int): Int =
    var index = from
    while index < value.length && value.charAt(index) == ' ' do index += 1
    index

  /** Where the word of `value` beginning at `start` ends: at the next unquoted space or the end,
    * honoring `"..."` quotes and `\"` / `\\` escapes inside them. */
  private def wordEnd(value: String, start: Int): Int =
    var index = start
    var quoted = false
    while index < value.length && (quoted || value.charAt(index) != ' ') do
      value.charAt(index) match
        case '\\' if quoted => index += 1
        case '"' => quoted = !quoted
        case _ => ()
      index += 1
    index.min(value.length)

  /** Windows spellings of one command. A variable's name ignores case, and in the program word
    * `\` separates like `/` and the standard executable and script suffixes are details, so a
    * deny on `git push*` cannot be bypassed as `GIT.EXE push`. Explicit paths stay explicit and
    * must still be granted as such. The case of the program word is [[programWord]]'s matter. */
  private def normalizeCommand(value: String, isPattern: Boolean, stripSuffix: Boolean = true): String =
    if !Platform.isWindows then value
    else
      assignmentEnd(value, allowWildcardName = isPattern) match
        case Some(end) =>
          // `NAME=value command`, how a variable is permitted: the name ignores case,
          // the value keeps it, and the command after it is normalized as usual.
          val equals = value.indexOf('=')
          val assignment = value.substring(0, equals).toUpperCase(Locale.ROOT) + value.substring(equals, end)
          val restStart = skipSpaces(value, end)
          if restStart >= value.length then assignment
          else assignment + " " + normalizeCommand(value.substring(restStart), isPattern, stripSuffix)
        case None => normalizeProgram(value, stripSuffix)

  /** Whether a command line or pattern begins with a `NAME=` word: how a variable a command
    * runs with is matched. */
  def startsWithAssignment(value: String): Boolean =
    assignmentEnd(value.trim, allowWildcardName = true).isDefined

  private[atc] def leadingAssignments(value: String): List[String] =
    @tailrec
    def loop(current: String, acc: List[String]): List[String] =
      assignmentEnd(current, allowWildcardName = true) match
        case Some(end) =>
          val item = current.substring(0, end)
          val restStart = skipSpaces(current, end)
          val next = if restStart >= current.length then "" else current.substring(restStart)
          loop(next, item :: acc)
        case None => acc.reverse
    loop(value.trim, Nil)

  private[atc] def leadingAssignmentNames(value: String): List[String] =
    leadingAssignments(value).map(a => a.substring(0, a.indexOf('=')))

  /** Strip any leading `NAME=value ` assignments from a command pattern, returning the command part. */
  private[atc] def stripLeadingAssignments(value: String): String =
    @tailrec
    def loop(current: String): String =
      assignmentEnd(current, allowWildcardName = true) match
        case Some(end) =>
          val restStart = skipSpaces(current, end)
          if restStart >= current.length then "" else loop(current.substring(restStart))
        case None => current
    loop(value.trim)

  /** Where a leading `NAME=value` word ends (at the space after it, or the end): the
    * value as `CommandLine.assignment` renders it, plain or in `"..."` with `\` escapes.
    * A program word never has that shape; the command parser refuses it. */
  private def assignmentEnd(value: String, allowWildcardName: Boolean): Option[Int] =
    val equals = value.indexOf('=')
    val nameRe = if allowWildcardName then EnvironmentRule.ValidNamePatternRe else EnvironmentRule.ValidNameRe
    if equals <= 0 || !nameRe.matches(value.substring(0, equals)) then None
    else Some(wordEnd(value, equals + 1))

  private def normalizeProgram(value: String, stripSuffix: Boolean): String =
    val boundary = wordEnd(value, 0)
    val command = value.substring(0, boundary).replace('\\', '/')
    val suffix = value.substring(boundary)
    val plainName = stripSuffix && !command.exists(c => c == '/' || c == '*' || c == '?')
    val executableSuffix =
      if !plainName then None
      else
        WindowsExecutableSuffixes.find(s =>
          command.length > s.length && command.regionMatches(true, command.length - s.length, s, 0, s.length)
        )
    executableSuffix.fold(command)(extension => command.dropRight(extension.length)) + suffix

  // ── host & IP normalization ───────────────────────────────────────

  /** Normalize a concrete host or host pattern without resolving DNS names. Exact numeric literals
    * are canonicalized (including octal/hex IPv4 spellings and IPv6 zone IDs); globs keep their
    * shape with surrounding brackets stripped. Both policy patterns and request hosts pass through
    * this, so an exact `::1` rule also covers `[0:0:0:0:0:0:0:1]` and `[::1%lo0]`. */
  def normalizeHost(value: String): String =
    val normalized = value.trim.stripSuffix(".").toLowerCase(Locale.ROOT)
    val (bare, bracketed) =
      if normalized.startsWith("[") && normalized.endsWith("]") then
        (normalized.substring(1, normalized.length - 1), true)
      else (normalized, false)
    if bare.contains('*') then bare
    else
      val ipv6Candidate = bare.indexOf('%') match
        case -1 => bare
        case zone => bare.substring(0, zone)
      literalIpAddress(bare)
        .orElse(
          if ipv6Candidate.contains(':') && (bracketed || looksLikeIpv6(ipv6Candidate)) then ipv6Literal(ipv6Candidate)
          else None
        )
        .getOrElse(bare)

  private def looksLikeIpv6(value: String): Boolean =
    value.contains(':') && value.forall: char =>
      char == ':' || char == '.' ||
        (char >= '0' && char <= '9') ||
        (char >= 'a' && char <= 'f')

  /** The canonical form of an IPv6 literal. In brackets and with a `:`, `getByName` parses the
    * value as a literal or rejects it; it never falls back to a DNS lookup. */
  private def ipv6Literal(value: String): Option[String] =
    try Some(InetAddress.getByName(s"[$value]").nn.getHostAddress.nn)
    catch case _: UnknownHostException => None

  /** Convert a numeric IPv4 literal with one to four decimal, octal, or hexadecimal parts
    * (`inet_aton` syntax) into canonical dotted-quad form without a DNS lookup. */
  private def literalIpAddress(value: String): Option[String] =
    val parts = value.split("\\.", -1).toList
    if parts.lengthIs > 4 then None
    else
      val numbers = parts.flatMap(parseIpv4Part)
      for
        values <- Option.when(numbers.lengthIs == parts.length)(numbers)
        lastMax = 1L << (8 * (5 - values.length))
        if values.init.forall(_ <= 255) && values.last < lastMax
        address = values.init.zipWithIndex.foldLeft(values.last) { case (current, (part, index)) =>
          current | (part << (8 * (3 - index)))
        }
        bytes = Array.tabulate(4)(index => ((address >> (8 * (3 - index))) & 0xff).toByte)
        canonical <- Try(InetAddress.getByAddress(bytes).nn.getHostAddress.nn).toOption
      yield canonical

  private def parseIpv4Part(part: String): Option[Long] =
    if part.isEmpty then None
    else if part.startsWith("0x") || part.startsWith("0X") then
      val hex = part.drop(2)
      if hex.isEmpty || !hex.forall(c => (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F'))
      then None
      else Try(java.lang.Long.parseUnsignedLong(hex, 16)).toOption.filter(_ <= 0xffffffffL)
    else if part.length > 1 && part.startsWith("0") then
      if !part.forall(c => c >= '0' && c <= '7') then None
      else Try(java.lang.Long.parseUnsignedLong(part, 8)).toOption.filter(_ <= 0xffffffffL)
    else if part.forall(c => c >= '0' && c <= '9') then
      part.toLongOption.filter(_ <= 0xffffffffL)
    else None

  /** RFC 5952 compressed form of an uncompressed 8-group IPv6 literal (`fe80:0:0:0:0:0:0:1` -> `fe80::1`). */
  private[perms] def compressIpv6(expanded: String): String =
    val groups = expanded.split(":", -1)
    if groups.length != 8 then expanded
    else
      var bestStart = -1
      var bestLen = 1
      var i = 0
      while i < 8 do
        if groups(i) == "0" then
          var j = i
          while j < 8 && groups(j) == "0" do j += 1
          if j - i > bestLen then
            bestStart = i
            bestLen = j - i
          i = j
        else i += 1
      if bestStart < 0 then expanded
      else
        val left = groups.slice(0, bestStart).mkString(":")
        val right = groups.slice(bestStart + bestLen, 8).mkString(":")
        s"$left::$right"

  /** RFC 4291 hex-group suffixes (`a9fe:a9fe`, `0a00:0001`) for a canonical dotted-quad IPv4 literal. */
  private def ipv4MappedHexForms(dottedQuad: String): List[String] =
    val octets = dottedQuad.split('.')
    if octets.length != 4 then Nil
    else
      val nums = octets.flatMap(_.toIntOption).filter(n => n >= 0 && n <= 255)
      if nums.length != 4 then Nil
      else
        val hi = (nums(0) << 8) | nums(1)
        val lo = (nums(2) << 8) | nums(3)
        List(f"$hi%x:$lo%x", f"$hi%04x:$lo%04x").distinct

  /** Host matching: normalized plain glob on the host name (case-insensitive), matching both
    * expanded and RFC 5952 compressed IPv6 spellings (and IPv4-mapped IPv6 forms) against wildcards. */
  def matchesHost(host: String, pattern: String): Boolean =
    matchesNormalizedHost(host, normalizeHost(host), normalizeHost(pattern))

  private[perms] def matchesNormalizedHost(rawHost: String, normHost: String, normPattern: String): Boolean =
    if matches(normHost, normPattern) then true
    else if !normPattern.contains('*') then false
    else if normHost.contains(':') then matches(compressIpv6(normHost), normPattern)
    else if (rawHost.contains(':') || normPattern.contains(':')) && literalIpAddress(normHost).isDefined then
      (normHost :: ipv4MappedHexForms(normHost)).exists(s =>
        matches(s"::ffff:$s", normPattern) || matches(s"0:0:0:0:0:ffff:$s", normPattern)
      )
    else false
