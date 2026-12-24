package atc

import atc.perms.Mode

import java.util.Locale

/** Agent-facing API documentation assembled from `// @...` directives across the
  * `atc.lib` source files: mode-filtered compact and full views, plus symbol
  * lookup for `help(name)`.
  *
  * Visibility, hierarchy, descriptions, and displayed signatures are controlled
  * exclusively by special comments — never by scanning for Scala keywords:
  *   - `// @order <int>` sets file ordering (default 100, ties broken by path)
  *   - `// @section <title>` begins a section (optional `@modes`, `@short`, `@full`)
  *   - `// @api <Name>` or `// @api <Owner.member>` begins a documented entry
  *   - `// @modes <m1>, <m2>, ...` restricts modes (`readonly`, `isolate`, `local`, `full`)
  *   - `// @short ...` concise description for compact view (and full/help if `@full` is omitted)
  *   - `// @full ...` complete description for full view and `help`
  *   - `// @code <line>` custom displayed signature line (repeatable; overrides real source)
  *   - `// @show` ... `// @end` capture verbatim lines between markers */
object ApiReference:
  val Unavailable = "(API reference unavailable)"

  val AllModes: Set[Mode] = Mode.values.toSet

  final case class Entry(
    name: String,
    owner: String,
    modes: Set[Mode],
    shortDoc: Vector[String],
    fullDoc: Vector[String],
    code: Vector[String],
    members: Vector[Entry] = Vector.empty,
  ):
    def qualifiedName: String = if owner.isEmpty then name else s"$owner.$name"

  final case class Section(
    title: String,
    modes: Set[Mode],
    shortDoc: Vector[String],
    fullDoc: Vector[String],
    entries: Vector[Entry],
  )

  private final case class RawFile(path: String, order: Int, sections: Vector[Section])

  /** Parsed multi-file API catalog supporting mode-filtered rendering and `help` queries. */
  final class Catalog private[ApiReference] (val sections: Vector[Section]):
    def isEmpty: Boolean = sections.isEmpty

    /** Render the API reference for `mode`, in either `compact` or full form. */
    def render(mode: Mode, compact: Boolean): String =
      val blocks = sections.flatMap(renderSection(_, mode, compact))
      if blocks.isEmpty then "" else blocks.mkString("\n\n").trim + "\n"

    private lazy val allHelpEntries: Vector[Entry] =
      for
        sec <- sections
        top <- sec.entries
        candidate <- top +: top.members
      yield candidate

    /** Full documentation for `query` (`"name"` or `"Owner.member"`) in `mode`.
      * If the symbol exists only outside `mode`, notes the required mode(s). */
    def help(mode: Mode, query: String): String =
      val trimmed = query.trim
      val (ownerFilter, target) = trimmed.lastIndexOf('.') match
        case -1 => (Option.empty[String], trimmed)
        case dot => (Some(trimmed.take(dot)), trimmed.drop(dot + 1))

      val matches =
        if target.isEmpty || ownerFilter.exists(_.isEmpty) then Vector.empty
        else
          allHelpEntries.filter: e =>
            e.name == target && ownerFilter.forall: wanted =>
              if wanted == "Interface" then e.owner.isEmpty else e.owner == wanted

      if matches.isEmpty then
        val q = target.toLowerCase(Locale.ROOT)
        val candidates =
          if q.isEmpty then Vector.empty
          else
            val inModeNames = allHelpEntries.filter(_.modes.contains(mode)).map(_.name).distinct
            val pool = if inModeNames.nonEmpty then inModeNames else allHelpEntries.map(_.name).distinct
            pool
              .filter: n =>
                val lower = n.toLowerCase(Locale.ROOT)
                lower.contains(q) || n.length >= 3 && q.contains(lower)
              .sorted
        if candidates.isEmpty then s"No API name `$query`."
        else s"No API name `$query`; similar names: ${candidates.take(12).mkString(", ")}."
      else
        val inMode = matches.filter(_.modes.contains(mode))
        val (selected, modeNotice, memberModeFilter) =
          if inMode.nonEmpty then (inMode, Option.empty[String], (m: Entry) => m.modes.contains(mode))
          else
            val required = Mode.values.filter(m => matches.exists(_.modes.contains(m))).map(_.label).mkString(" or ")
            val notice = s"// Unavailable in ${mode.label} mode (requires $required mode)."
            (matches, Some(notice), (_: Entry) => true)

        val multiOwner = selected.map(_.owner).distinct.size > 1
        // Group consecutive or same-owner entries so e.g. `enum Json` and `object Json` stay together.
        val groupedOwners = selected.map(_.owner).distinct
        val renderedGroups = groupedOwners.flatMap: owner =>
          val group = selected.filter(_.owner == owner)
          val body = group.flatMap(renderHelpEntry(_, memberModeFilter))
          if body.isEmpty then Option.empty[String]
          else
            val header = Option.when(multiOwner):
              val prefix = if owner.isEmpty then "" else s"$owner."
              s"// $prefix$target"
            Some((header.toVector ++ body).mkString("\n"))
        (modeNotice.toVector ++ renderedGroups).mkString("\n\n")

  /** Bundled `(relativePath, content)` pairs from `/atc/api/sources.txt`. */
  private[atc] lazy val bundledSources: Vector[(String, String)] =
    Resources.text("/atc/api/sources.txt") match
      case None => Vector.empty
      case Some(manifest) =>
        TextFiles.splitLines(manifest).lines
          .map(_.trim)
          .filter(_.nonEmpty)
          .toVector
          .flatMap(rel => Resources.text(s"/atc/api/$rel").map(rel -> _))

  /** Parsed catalog of the bundled `atc.lib` sources. */
  lazy val bundledCatalog: Catalog = parse(bundledSources)

  def render(mode: Mode, compact: Boolean): String =
    if bundledSources.isEmpty then Unavailable
    else bundledCatalog.render(mode, compact)

  def compact(mode: Mode = Mode.Full): String = render(mode, compact = true)

  def full(mode: Mode = Mode.Full): String = render(mode, compact = false)

  def help(mode: Mode, query: String): String =
    if bundledSources.isEmpty then Unavailable
    else bundledCatalog.help(mode, query)

  def help(query: String): String = help(Mode.Full, query)

  // ── Directive parser ──────────────────────────────────────────────

  private val KnownDirectives =
    Set("order", "section", "api", "modes", "short", "full", "code", "show", "end")
  private val DirectiveLine = """^\s?@([A-Za-z_][A-Za-z0-9_]*)(?:\s+(.*))?$""".r

  private def indentOf(line: String): Int = line.takeWhile(_ == ' ').length

  /** Normalize a `@short` or `@full` text buffer: `first` came from the directive line
    * itself; `continuations` are raw strings after `//` on subsequent lines. */
  private def normalizeProse(first: String, continuations: Vector[String]): Vector[String] =
    val nonEmptyCont = continuations.filter(_.trim.nonEmpty)
    val margin = nonEmptyCont.map(indentOf).minOption.getOrElse(0)
    val strippedCont = continuations.map: line =>
      if line.trim.isEmpty then "" else line.drop(math.min(margin, indentOf(line))).stripTrailing
    val all =
      if first.trim.isEmpty then strippedCont
      else first.trim +: strippedCont
    val start = all.indexWhere(_.nonEmpty)
    if start < 0 then Vector.empty
    else
      val end = all.lastIndexWhere(_.nonEmpty)
      all.slice(start, end + 1)

  private def dedentCode(lines: Vector[String]): Vector[String] =
    val start = lines.indexWhere(_.trim.nonEmpty)
    if start < 0 then Vector.empty
    else
      val end = lines.lastIndexWhere(_.trim.nonEmpty)
      val slice = lines.slice(start, end + 1)
      val margin = slice.filter(_.trim.nonEmpty).map(indentOf).minOption.getOrElse(0)
      slice.map(l => if l.trim.isEmpty then "" else l.drop(margin).stripTrailing)

  private def parseTokenSet[A](file: String, lineNo: Int, directive: String, kind: String, raw: String)(
    parse: String => A
  ): Set[A] =
    val tokens = raw.split(',').map(_.trim).filter(_.nonEmpty).toVector
    if tokens.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @$directive requires at least one $kind")
    try tokens.map(parse).toSet
    catch case e: IllegalArgumentException => throw IllegalArgumentException(s"$file:$lineNo: ${e.getMessage}")

  private def isEndDirective(line: String): Boolean =
    val trimmed = line.trim
    if !trimmed.startsWith("//") then false
    else
      trimmed.drop(2) match
        case DirectiveLine("end", restOrNull) => restOrNull == null || restOrNull.trim.isEmpty
        case _ => false

  /** Accumulates a `@short` or `@full` directive and its continuation comment lines. */
  private final class ProseBuffer:
    private var defined: Boolean = false
    private var first: String = ""
    private val continuations = Vector.newBuilder[String]

    def start(file: String, lineNo: Int, directive: String, firstLine: String): Unit =
      if defined then throw IllegalArgumentException(s"$file:$lineNo: duplicate @$directive")
      defined = true
      first = firstLine

    def append(line: String): Unit = continuations += line

    def build(): Vector[String] =
      if defined then normalizeProse(first, continuations.result()) else Vector.empty

  /** Parse `(filePath, sourceText)` pairs into a unified [[Catalog]]. */
  def parse(sources: Seq[(String, String)]): Catalog =
    val rawFiles = sources.toVector.map((path, text) => parseFile(path, text))
    val ordered = rawFiles.sortBy(f => (f.order, f.path))
    // Resolve `Owner.member` entries onto the most recently declared top-level `@api Owner`.
    val resolvedSections = attachMembers(ordered.flatMap(_.sections))
    Catalog(resolvedSections)

  private def parseFile(file: String, content: String): RawFile =
    val lines = TextFiles.splitLines(content).lines.toVector
    var fileOrder = 100
    var orderSeen = false

    sealed trait DocTarget:
      var modes: Set[Mode]
      val shortDoc: ProseBuffer = ProseBuffer()
      val fullDoc: ProseBuffer = ProseBuffer()
      def label: String

    final class SectionBuilder(val title: String, val startLine: Int) extends DocTarget:
      var modes: Set[Mode] = AllModes
      val entries = Vector.newBuilder[Entry]
      def label: String = s"@section $title"
      def build(): Section =
        Section(
          title = title,
          modes = modes,
          shortDoc = shortDoc.build(),
          fullDoc = fullDoc.build(),
          entries = entries.result(),
        )

    final class EntryBuilder(val symbol: String, val startLine: Int, defaultModes: Set[Mode]) extends DocTarget:
      val (owner, name) = symbol.lastIndexOf('.') match
        case -1 => ("", symbol)
        case dot => (symbol.take(dot), symbol.drop(dot + 1))
      if name.isEmpty || (symbol.contains('.') && owner.isEmpty) then
        throw IllegalArgumentException(s"$file:$startLine: invalid @api symbol '$symbol'")
      var modes: Set[Mode] = defaultModes
      val codeLines = Vector.newBuilder[String]
      var shownLines: Option[Vector[String]] = None
      def label: String = s"@api $symbol"

      def build(): Entry =
        val builtCode = codeLines.result()
        val code = (builtCode.nonEmpty, shownLines) match
          case (true, None) => builtCode
          case (false, Some(shown)) => shown
          case _ =>
            throw IllegalArgumentException(
              s"$file:$startLine: @api $symbol must specify exactly one of @code or @show..@end"
            )
        Entry(
          name = name,
          owner = owner,
          modes = modes,
          shortDoc = shortDoc.build(),
          fullDoc = fullDoc.build(),
          code = code,
        )

    enum ParseState:
      case Idle(section: Option[SectionBuilder])
      case Block(section: SectionBuilder, target: DocTarget, prose: Option[ProseBuffer])

    val sections = Vector.newBuilder[Section]
    var state: ParseState = ParseState.Idle(None)

    def inActiveBlock: Boolean = state match
      case _: ParseState.Idle => false
      case _: ParseState.Block => true

    def flushBlock(): Option[SectionBuilder] = state match
      case ParseState.Block(sec, eb: EntryBuilder, _) =>
        sec.entries += eb.build()
        state = ParseState.Idle(Some(sec))
        Some(sec)
      case ParseState.Block(sec, _: SectionBuilder, _) =>
        state = ParseState.Idle(Some(sec))
        Some(sec)
      case ParseState.Idle(secOpt) => secOpt

    def flushSection(): Unit =
      flushBlock().foreach(sec => sections += sec.build())
      state = ParseState.Idle(None)

    def parseDirective(lineNo: Int, afterSlashes: String): Option[(String, String)] =
      afterSlashes match
        case DirectiveLine(tag, restOrNull) =>
          val name = tag.nn
          if KnownDirectives.contains(name) then
            val arg = if restOrNull == null then "" else restOrNull
            Some((name, arg))
          else if inActiveBlock then
            throw IllegalArgumentException(s"$file:$lineNo: unknown API directive @$name")
          else None
        case _ => None

    var i = 0
    while i < lines.length do
      val lineNo = i + 1
      val trimmed = lines(i).trim
      if trimmed.startsWith("//") then
        val afterSlashes = trimmed.drop(2)
        parseDirective(lineNo, afterSlashes) match
          case Some(("order", arg)) =>
            flushBlock()
            if orderSeen then throw IllegalArgumentException(s"$file:$lineNo: duplicate @order directive")
            orderSeen = true
            fileOrder = arg.trim.toIntOption.getOrElse(
              throw IllegalArgumentException(s"$file:$lineNo: @order expects an integer, got '${arg.trim}'")
            )
          case Some(("section", arg)) =>
            flushSection()
            val title = arg.trim
            if title.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @section requires a title")
            val sec = SectionBuilder(title, lineNo)
            state = ParseState.Block(sec, sec, None)
          case Some(("api", arg)) =>
            val sec = flushBlock().getOrElse(SectionBuilder("", lineNo))
            val symbol = arg.trim
            if symbol.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @api requires a symbol name")
            state = ParseState.Block(sec, EntryBuilder(symbol, lineNo, sec.modes), None)
          case Some(("modes", arg)) =>
            val parsed = parseTokenSet(file, lineNo, "modes", "mode", arg)(Mode.parse)
            state match
              case ParseState.Block(sec, target, _) =>
                target.modes = parsed
                state = ParseState.Block(sec, target, None)
              case ParseState.Idle(_) =>
                throw IllegalArgumentException(s"$file:$lineNo: @modes must appear inside a @section or @api block")
          case Some((tag @ ("short" | "full"), arg)) =>
            state match
              case ParseState.Block(sec, target, _) =>
                val buf = if tag == "short" then target.shortDoc else target.fullDoc
                buf.start(file, lineNo, tag, arg)
                state = ParseState.Block(sec, target, Some(buf))
              case ParseState.Idle(_) =>
                throw IllegalArgumentException(s"$file:$lineNo: @$tag must appear inside a @section or @api block")
          case Some(("code", _)) =>
            state match
              case ParseState.Block(sec, eb: EntryBuilder, _) =>
                val idx = afterSlashes.indexOf("@code")
                val rawCode = afterSlashes.drop(idx + "@code".length)
                val cleaned = if rawCode.startsWith(" ") then rawCode.drop(1) else rawCode
                eb.codeLines += cleaned.stripTrailing
                state = ParseState.Block(sec, eb, None)
              case _ =>
                throw IllegalArgumentException(s"$file:$lineNo: @code must appear inside an @api block")
          case Some(("show", arg)) =>
            if arg.trim.nonEmpty then
              throw IllegalArgumentException(s"$file:$lineNo: @show takes no arguments")
            state match
              case ParseState.Block(_, eb: EntryBuilder, _) =>
                val captured = Vector.newBuilder[String]
                var closed = false
                var k = i + 1
                while k < lines.length && !closed do
                  if isEndDirective(lines(k)) then closed = true
                  else
                    captured += lines(k)
                    k += 1
                if !closed then
                  throw IllegalArgumentException(
                    s"$file:$lineNo: unclosed @show for @api ${eb.symbol} (missing // @end)"
                  )
                val dedented = dedentCode(captured.result())
                if dedented.isEmpty then
                  throw IllegalArgumentException(s"$file:$lineNo: empty @show..@end block for @api ${eb.symbol}")
                eb.shownLines = Some(dedented)
                i = k
                flushBlock()
              case _ =>
                throw IllegalArgumentException(s"$file:$lineNo: @show must appear inside an @api block")
          case Some(("end", _)) =>
            throw IllegalArgumentException(s"$file:$lineNo: unexpected @end without matching @show")
          case Some((other, _)) =>
            throw IllegalArgumentException(s"$file:$lineNo: unhandled directive @$other")
          case None =>
            // Continuation line inside an active @short or @full field, or an ordinary comment outside blocks.
            state match
              case ParseState.Block(_, _, Some(buf)) => buf.append(afterSlashes)
              case ParseState.Block(_, target, None) if afterSlashes.trim.nonEmpty =>
                throw IllegalArgumentException(
                  s"$file:$lineNo: comment inside ${target.label} is not attached to @short or @full"
                )
              case _ => ()
      else
        // Any non-comment line terminates an open @api or @section header block.
        flushBlock()
      i += 1

    flushSection()
    RawFile(file, fileOrder, sections.result())

  /** Attach each `Owner.member` entry onto the most recent top-level `@api Owner` entry. */
  private def attachMembers(rawSections: Vector[Section]): Vector[Section] =
    // Locate each member's target (sectionIndex, entryIndex) in a linear pass.
    val latestOwner = scala.collection.mutable.Map.empty[String, (Int, Int)]
    val topEntries = Array.fill(rawSections.size)(scala.collection.mutable.ArrayBuffer.empty[Entry])
    val memberBuilders =
      scala.collection.mutable.Map.empty[(Int, Int), scala.collection.mutable.Builder[Entry, Vector[Entry]]]

    for (sec, sIdx) <- rawSections.zipWithIndex do
      val bucket = topEntries(sIdx)
      for entry <- sec.entries do
        if entry.owner.isEmpty then
          val eIdx = bucket.size
          bucket += entry
          latestOwner.update(entry.name, (sIdx, eIdx))
        else
          latestOwner.get(entry.owner) match
            case None =>
              throw IllegalArgumentException(
                s"@api ${entry.qualifiedName} has no preceding top-level @api ${entry.owner}"
              )
            case Some(target @ (pSecIdx, pEntryIdx)) =>
              val parent = topEntries(pSecIdx)(pEntryIdx)
              val resolved = entry.copy(modes = entry.modes & parent.modes)
              memberBuilders.getOrElseUpdate(target, Vector.newBuilder[Entry]) += resolved

    rawSections.indices.toVector.map: sIdx =>
      val bucket = topEntries(sIdx)
      val out = Vector.newBuilder[Entry]
      out.sizeHint(bucket.size)
      var eIdx = 0
      while eIdx < bucket.size do
        val e = bucket(eIdx)
        val members = memberBuilders.get((sIdx, eIdx)).fold(Vector.empty[Entry])(_.result())
        out += e.copy(members = members)
        eIdx += 1
      rawSections(sIdx).copy(entries = out.result())

  // ── Rendering ─────────────────────────────────────────────────────

  private def sectionDivider(title: String): String =
    val dashes = "─" * math.max(3, 72 - title.length)
    s"// ─── $title $dashes"

  private def selectDoc(
    shortDoc: Vector[String],
    fullDoc: Vector[String],
    compact: Boolean
  ): (Vector[String], Boolean) =
    if compact then
      val hasMore = shortDoc.nonEmpty && fullDoc.nonEmpty && fullDoc != shortDoc
      (shortDoc, hasMore)
    else
      val chosen = if fullDoc.nonEmpty then fullDoc else shortDoc
      (chosen, false)

  private def formatDocComment(lines: Vector[String], indent: Int, cut: Boolean): Vector[String] =
    if lines.isEmpty then Vector.empty
    else
      val pad = " " * indent
      if lines.size == 1 then
        val suffix = if cut then " …" else ""
        Vector(s"$pad/** ${lines.head}$suffix */")
      else
        val head = s"$pad/** ${lines.head}"
        val tailLines = lines.tail
        val middle = tailLines.indices.toVector.map: idx =>
          val raw = tailLines(idx)
          val isLast = idx == tailLines.size - 1
          val line = if isLast && cut && !raw.startsWith("}}}") then raw + " …" else raw
          if line.isEmpty then s"$pad *" else s"$pad *  $line"
        (head +: middle) :+ s"$pad */"

  private def renderEntryDoc(
    entry: Entry,
    includeMember: Entry => Boolean,
    compact: Boolean,
    indent: Int,
  ): Vector[String] =
    val visibleMembers = entry.members.filter(includeMember)
    val (docText, memberCut) = selectDoc(entry.shortDoc, entry.fullDoc, compact)
    // Also mark `…` on a container in compact mode if any visible member omits full-only docs.
    val hiddenMemberDetail = compact && visibleMembers.exists(m => m.shortDoc.isEmpty && m.fullDoc.nonEmpty)
    val doc = formatDocComment(docText, indent, memberCut || hiddenMemberDetail)
    val pad = " " * indent
    val raw = entry.code
    val codeOut =
      if visibleMembers.isEmpty then
        val adjusted =
          if raw.size == 1 && raw.head.endsWith(":") then Vector(raw.head.dropRight(1))
          else raw
        adjusted.map(l => if l.isEmpty then "" else pad + l)
      else
        val header =
          if raw.size == 1 && !raw.head.endsWith(":") then Vector(pad + raw.head + ":")
          else raw.map(l => if l.isEmpty then "" else pad + l)
        val children = visibleMembers.flatMap(renderEntryDoc(_, includeMember, compact, indent + 2))
        header ++ children
    doc ++ codeOut

  private def renderEntry(entry: Entry, mode: Mode, compact: Boolean, indent: Int): Vector[String] =
    if !entry.modes.contains(mode) then Vector.empty
    else renderEntryDoc(entry, _.modes.contains(mode), compact, indent)

  private def renderHelpEntry(entry: Entry, includeMember: Entry => Boolean): Vector[String] =
    renderEntryDoc(entry, includeMember, compact = false, indent = 0)

  private def renderSection(section: Section, mode: Mode, compact: Boolean): Option[String] =
    if !section.modes.contains(mode) then None
    else
      val (proseLines, _) = selectDoc(section.shortDoc, section.fullDoc, compact)
      val entryBlocks = section.entries
        .map(renderEntry(_, mode, compact, indent = 0))
        .filter(_.nonEmpty)
      if proseLines.isEmpty && entryBlocks.isEmpty then None
      else
        val header = Option.when(section.title.nonEmpty)(sectionDivider(section.title)).toVector
        val prose = proseLines.map(l => if l.isEmpty then "//" else s"// $l")
        val intro = header ++ prose
        val sep = if compact then "\n" else "\n\n"
        val body = entryBlocks.map(_.mkString("\n")).mkString(sep)
        val combined =
          if intro.isEmpty then body
          else if body.isEmpty then intro.mkString("\n")
          else intro.mkString("\n") + "\n" + (if compact then "" else "\n") + body
        Some(combined)
