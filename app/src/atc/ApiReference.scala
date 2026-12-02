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
  *   - `// @section <title>` begins a section (optional `@modes`, `@views`, `@short`, `@full`)
  *   - `// @api <Name>` or `// @api <Owner.member>` begins a documented entry
  *   - `// @modes <m1>, <m2>, ...` restricts modes (`readonly`, `local`, `full`)
  *   - `// @views <v1>, <v2>, ...` restricts views (`compact`, `full`, `help`)
  *   - `// @short ...` concise description for compact view (and full/help if `@full` is omitted)
  *   - `// @full ...` complete description for full view and `help`
  *   - `// @code <line>` custom displayed signature line (repeatable; overrides real source)
  *   - `// @nocode` omit code lines entirely (description only)
  *   - `// @show` ... `// @end` capture verbatim lines between markers */
object ApiReference:
  val Unavailable = "(API reference unavailable)"

  enum View:
    case Compact, Full, Help

  object View:
    val All: Set[View] = values.toSet
    val PromptViews: Set[View] = Set(Compact, Full)
    def parse(token: String): View = token.trim.toLowerCase(Locale.ROOT) match
      case "compact" => Compact
      case "full" => Full
      case "help" => Help
      case other => throw IllegalArgumentException(s"Unknown view '$other' (expected compact|full|help)")

  val AllModes: Set[Mode] = Mode.values.toSet

  enum CodeSpec:
    case None
    case Lines(lines: Vector[String])

  final case class Entry(
    name: String,
    owner: String,
    modes: Set[Mode],
    explicitModes: Boolean,
    views: Set[View],
    shortDoc: Vector[String],
    fullDoc: Vector[String],
    code: CodeSpec,
    members: Vector[Entry] = Vector.empty,
  ):
    def qualifiedName: String = if owner.isEmpty then name else s"$owner.$name"

  final case class Section(
    title: String,
    modes: Set[Mode],
    views: Set[View],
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
      val view = if compact then View.Compact else View.Full
      val blocks = sections.flatMap(renderSection(_, mode, view, compact))
      if blocks.isEmpty then "" else blocks.mkString("\n\n").trim + "\n"

    /** Full documentation for `query` (`"name"` or `"Owner.member"`) in `mode`.
      * If the symbol exists only outside `mode`, notes the required mode(s). */
    def help(mode: Mode, query: String): String =
      val trimmed = query.trim
      val (ownerFilter, target) = trimmed.lastIndexOf('.') match
        case -1 => (Option.empty[String], trimmed)
        case dot => (Some(trimmed.take(dot)), trimmed.drop(dot + 1))
      val allHelpEntries =
        for
          sec <- sections
          top <- sec.entries
          candidate <- top +: top.members
          if candidate.views.contains(View.Help)
        yield candidate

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
            val label = ownerFilter.fold(target)(o => s"$o.$target")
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
    Set("order", "section", "api", "modes", "views", "short", "full", "code", "nocode", "show", "end")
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

  private def parseModes(file: String, lineNo: Int, raw: String): Set[Mode] =
    val tokens = raw.split(',').map(_.trim).filter(_.nonEmpty).toVector
    if tokens.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @modes requires at least one mode")
    try tokens.map(Mode.parse).toSet
    catch case e: IllegalArgumentException => throw IllegalArgumentException(s"$file:$lineNo: ${e.getMessage}")

  private def parseViews(file: String, lineNo: Int, raw: String): Set[View] =
    val tokens = raw.split(',').map(_.trim).filter(_.nonEmpty).toVector
    if tokens.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @views requires at least one view")
    try tokens.map(View.parse).toSet
    catch case e: IllegalArgumentException => throw IllegalArgumentException(s"$file:$lineNo: ${e.getMessage}")

  private enum TextTarget:
    case None, Short, Full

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

    final class SectionBuilder(val title: String, val startLine: Int):
      var modes: Set[Mode] = AllModes
      var views: Set[View] = View.PromptViews
      var shortFirst: String = ""
      val shortCont = Vector.newBuilder[String]
      var hasShort: Boolean = false
      var fullFirst: String = ""
      val fullCont = Vector.newBuilder[String]
      var hasFull: Boolean = false
      val entries = Vector.newBuilder[Entry]
      def build(): Section =
        Section(
          title = title,
          modes = modes,
          views = views,
          shortDoc = if hasShort then normalizeProse(shortFirst, shortCont.result()) else Vector.empty,
          fullDoc = if hasFull then normalizeProse(fullFirst, fullCont.result()) else Vector.empty,
          entries = entries.result(),
        )

    final class EntryBuilder(val symbol: String, val startLine: Int, defaultModes: Set[Mode]):
      val (owner, name) = symbol.lastIndexOf('.') match
        case -1 => ("", symbol)
        case dot => (symbol.take(dot), symbol.drop(dot + 1))
      if name.isEmpty || (symbol.contains('.') && owner.isEmpty) then
        throw IllegalArgumentException(s"$file:$startLine: invalid @api symbol '$symbol'")
      var modes: Set[Mode] = defaultModes
      var explicitModes: Boolean = false
      var views: Set[View] = View.All
      var shortFirst: String = ""
      val shortCont = Vector.newBuilder[String]
      var hasShort: Boolean = false
      var fullFirst: String = ""
      val fullCont = Vector.newBuilder[String]
      var hasFull: Boolean = false
      val codeLines = Vector.newBuilder[String]
      var noCode: Boolean = false
      var shownLines: Option[Vector[String]] = None

      def build(): Entry =
        val builtCode = codeLines.result()
        val specCount =
          (if builtCode.nonEmpty then 1 else 0) +
            (if noCode then 1 else 0) +
            (if shownLines.isDefined then 1 else 0)
        if specCount != 1 then
          throw IllegalArgumentException(
            s"$file:$startLine: @api $symbol must specify exactly one of @code, @nocode, or @show..@end"
          )
        val codeSpec =
          if noCode then CodeSpec.None
          else if builtCode.nonEmpty then CodeSpec.Lines(builtCode)
          else CodeSpec.Lines(shownLines.get)
        Entry(
          name = name,
          owner = owner,
          modes = modes,
          explicitModes = explicitModes,
          views = views,
          shortDoc = if hasShort then normalizeProse(shortFirst, shortCont.result()) else Vector.empty,
          fullDoc = if hasFull then normalizeProse(fullFirst, fullCont.result()) else Vector.empty,
          code = codeSpec,
        )

    val sections = Vector.newBuilder[Section]
    var currentSection: Option[SectionBuilder] = None
    var inSectionHeader = false
    var currentEntry: Option[EntryBuilder] = None
    var textTarget: TextTarget = TextTarget.None

    def ensureSection(lineNo: Int): SectionBuilder =
      currentSection match
        case Some(sec) => sec
        case None =>
          val sec = SectionBuilder("", lineNo)
          currentSection = Some(sec)
          sec

    def flushEntry(): Unit =
      currentEntry.foreach: eb =>
        ensureSection(eb.startLine).entries += eb.build()
      currentEntry = None
      textTarget = TextTarget.None

    def flushSection(): Unit =
      flushEntry()
      currentSection.foreach(sec => sections += sec.build())
      currentSection = None
      inSectionHeader = false
      textTarget = TextTarget.None

    def parseDirective(lineNo: Int, afterSlashes: String): Option[(String, String)] =
      afterSlashes match
        case DirectiveLine(tag, restOrNull) =>
          val name = tag.nn
          if KnownDirectives.contains(name) then
            val arg = if restOrNull == null then "" else restOrNull
            Some((name, arg))
          else if currentEntry.isDefined || inSectionHeader then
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
            flushEntry()
            inSectionHeader = false
            if orderSeen then throw IllegalArgumentException(s"$file:$lineNo: duplicate @order directive")
            orderSeen = true
            fileOrder = arg.trim.toIntOption.getOrElse(
              throw IllegalArgumentException(s"$file:$lineNo: @order expects an integer, got '${arg.trim}'")
            )
          case Some(("section", arg)) =>
            flushSection()
            val title = arg.trim
            if title.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @section requires a title")
            currentSection = Some(SectionBuilder(title, lineNo))
            inSectionHeader = true
          case Some(("api", arg)) =>
            flushEntry()
            inSectionHeader = false
            val symbol = arg.trim
            if symbol.isEmpty then throw IllegalArgumentException(s"$file:$lineNo: @api requires a symbol name")
            val sec = ensureSection(lineNo)
            currentEntry = Some(EntryBuilder(symbol, lineNo, sec.modes))
          case Some(("modes", arg)) =>
            textTarget = TextTarget.None
            val parsed = parseModes(file, lineNo, arg)
            currentEntry match
              case Some(eb) =>
                eb.modes = parsed
                eb.explicitModes = true
              case None if inSectionHeader =>
                currentSection.get.modes = parsed
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @modes must appear inside a @section or @api block")
          case Some(("views", arg)) =>
            textTarget = TextTarget.None
            val parsed = parseViews(file, lineNo, arg)
            currentEntry match
              case Some(eb) => eb.views = parsed
              case None if inSectionHeader => currentSection.get.views = parsed
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @views must appear inside a @section or @api block")
          case Some(("short", arg)) =>
            currentEntry match
              case Some(eb) =>
                if eb.hasShort then throw IllegalArgumentException(s"$file:$lineNo: duplicate @short")
                eb.hasShort = true
                eb.shortFirst = arg
                textTarget = TextTarget.Short
              case None if inSectionHeader =>
                val sec = currentSection.get
                if sec.hasShort then throw IllegalArgumentException(s"$file:$lineNo: duplicate @short")
                sec.hasShort = true
                sec.shortFirst = arg
                textTarget = TextTarget.Short
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @short must appear inside a @section or @api block")
          case Some(("full", arg)) =>
            currentEntry match
              case Some(eb) =>
                if eb.hasFull then throw IllegalArgumentException(s"$file:$lineNo: duplicate @full")
                eb.hasFull = true
                eb.fullFirst = arg
                textTarget = TextTarget.Full
              case None if inSectionHeader =>
                val sec = currentSection.get
                if sec.hasFull then throw IllegalArgumentException(s"$file:$lineNo: duplicate @full")
                sec.hasFull = true
                sec.fullFirst = arg
                textTarget = TextTarget.Full
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @full must appear inside a @section or @api block")
          case Some(("code", _)) =>
            textTarget = TextTarget.None
            currentEntry match
              case Some(eb) =>
                val idx = afterSlashes.indexOf("@code")
                val rawCode = afterSlashes.drop(idx + "@code".length)
                val cleaned = if rawCode.startsWith(" ") then rawCode.drop(1) else rawCode
                eb.codeLines += cleaned.stripTrailing
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @code must appear inside an @api block")
          case Some(("nocode", arg)) =>
            if arg.trim.nonEmpty then
              throw IllegalArgumentException(s"$file:$lineNo: @nocode takes no arguments")
            textTarget = TextTarget.None
            currentEntry match
              case Some(eb) => eb.noCode = true
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @nocode must appear inside an @api block")
          case Some(("show", arg)) =>
            if arg.trim.nonEmpty then
              throw IllegalArgumentException(s"$file:$lineNo: @show takes no arguments")
            textTarget = TextTarget.None
            currentEntry match
              case Some(eb) =>
                val captured = Vector.newBuilder[String]
                var closed = false
                var k = i + 1
                while k < lines.length && !closed do
                  val nextTrim = lines(k).trim
                  if nextTrim.startsWith("//") && parseDirective(k + 1, nextTrim.drop(2)).exists(_._1 == "end") then
                    closed = true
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
                flushEntry()
              case None =>
                throw IllegalArgumentException(s"$file:$lineNo: @show must appear inside an @api block")
          case Some(("end", _)) =>
            throw IllegalArgumentException(s"$file:$lineNo: unexpected @end without matching @show")
          case Some((other, _)) =>
            throw IllegalArgumentException(s"$file:$lineNo: unhandled directive @$other")
          case None =>
            // Continuation line inside an active @short or @full field, or an ordinary comment outside blocks.
            currentEntry match
              case Some(eb) =>
                textTarget match
                  case TextTarget.Short => eb.shortCont += afterSlashes
                  case TextTarget.Full => eb.fullCont += afterSlashes
                  case TextTarget.None =>
                    if afterSlashes.trim.nonEmpty then
                      throw IllegalArgumentException(
                        s"$file:$lineNo: comment inside @api ${eb.symbol} is not attached to @short or @full"
                      )
              case None if inSectionHeader =>
                val sec = currentSection.get
                textTarget match
                  case TextTarget.Short => sec.shortCont += afterSlashes
                  case TextTarget.Full => sec.fullCont += afterSlashes
                  case TextTarget.None =>
                    if afterSlashes.trim.nonEmpty then
                      throw IllegalArgumentException(
                        s"$file:$lineNo: comment inside @section ${sec.title} is not attached to @short or @full"
                      )
              case None => ()
      else
        // Any non-comment line terminates an open @api or @section header block.
        if currentEntry.isDefined then flushEntry()
        if inSectionHeader then
          inSectionHeader = false
          textTarget = TextTarget.None
      i += 1

    flushSection()
    RawFile(file, fileOrder, sections.result())

  /** Attach each `Owner.member` entry onto the most recent top-level `@api Owner` entry. */
  private def attachMembers(rawSections: Vector[Section]): Vector[Section] =
    // Locate each member's target (sectionIndex, entryIndex) in a linear pass.
    var latestOwner = Map.empty[String, (Int, Int)]
    val topSections = rawSections.map(_.copy(entries = Vector.empty)).toArray
    val memberLists = scala.collection.mutable.Map.empty[(Int, Int), Vector[Entry]]

    for (sec, sIdx) <- rawSections.zipWithIndex do
      for entry <- sec.entries do
        if entry.owner.isEmpty then
          val eIdx = topSections(sIdx).entries.size
          topSections(sIdx) = topSections(sIdx).copy(entries = topSections(sIdx).entries :+ entry)
          latestOwner = latestOwner.updated(entry.name, (sIdx, eIdx))
        else
          latestOwner.get(entry.owner) match
            case None =>
              throw IllegalArgumentException(
                s"@api ${entry.qualifiedName} has no preceding top-level @api ${entry.owner}"
              )
            case Some(target @ (pSecIdx, pEntryIdx)) =>
              val parent = topSections(pSecIdx).entries(pEntryIdx)
              val effectiveModes =
                if entry.explicitModes then entry.modes & parent.modes
                else entry.modes & parent.modes
              val resolved = entry.copy(modes = effectiveModes)
              memberLists.update(target, memberLists.getOrElse(target, Vector.empty) :+ resolved)

    topSections.indices.toVector.map: sIdx =>
      val sec = topSections(sIdx)
      val populated = sec.entries.indices.toVector.map: eIdx =>
        val e = sec.entries(eIdx)
        e.copy(members = memberLists.getOrElse((sIdx, eIdx), Vector.empty))
      sec.copy(entries = populated)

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

  private def renderEntry(entry: Entry, mode: Mode, view: View, compact: Boolean, indent: Int): Vector[String] =
    if !entry.modes.contains(mode) || !entry.views.contains(view) then Vector.empty
    else
      val visibleMembers = entry.members.filter(m => m.modes.contains(mode) && m.views.contains(view))
      val (docText, memberCut) = selectDoc(entry.shortDoc, entry.fullDoc, compact)
      // Also mark `…` on a container in compact mode if any visible member omits full-only docs.
      val hiddenMemberDetail = compact && visibleMembers.exists(m => m.shortDoc.isEmpty && m.fullDoc.nonEmpty)
      val doc = formatDocComment(docText, indent, memberCut || hiddenMemberDetail)
      val pad = " " * indent
      val codeOut = entry.code match
        case CodeSpec.None =>
          visibleMembers.flatMap(renderEntry(_, mode, view, compact, indent))
        case CodeSpec.Lines(raw) =>
          if visibleMembers.isEmpty then
            val adjusted =
              if raw.size == 1 && raw.head.endsWith(":") then Vector(raw.head.dropRight(1))
              else raw
            adjusted.map(l => if l.isEmpty then "" else pad + l)
          else
            val header =
              if raw.size == 1 && !raw.head.endsWith(":") then Vector(pad + raw.head + ":")
              else raw.map(l => if l.isEmpty then "" else pad + l)
            val children = visibleMembers.flatMap(renderEntry(_, mode, view, compact, indent + 2))
            header ++ children
      doc ++ codeOut

  private def renderHelpEntry(entry: Entry, includeMember: Entry => Boolean): Vector[String] =
    val visibleMembers = entry.members.filter(m => includeMember(m) && m.views.contains(View.Help))
    val (docText, _) = selectDoc(entry.shortDoc, entry.fullDoc, compact = false)
    val doc = formatDocComment(docText, indent = 0, cut = false)
    val codeOut = entry.code match
      case CodeSpec.None =>
        visibleMembers.flatMap(m => indentLines(renderHelpEntry(m, includeMember), 2))
      case CodeSpec.Lines(raw) =>
        if visibleMembers.isEmpty then
          if raw.size == 1 && raw.head.endsWith(":") then Vector(raw.head.dropRight(1))
          else raw
        else
          val header =
            if raw.size == 1 && !raw.head.endsWith(":") then Vector(raw.head + ":")
            else raw
          val children = visibleMembers.flatMap(m => indentLines(renderHelpEntry(m, includeMember), 2))
          header ++ children
    doc ++ codeOut

  private def indentLines(lines: Vector[String], spaces: Int): Vector[String] =
    val pad = " " * spaces
    lines.map(l => if l.isEmpty then "" else pad + l)

  private def renderSection(section: Section, mode: Mode, view: View, compact: Boolean): Option[String] =
    if !section.modes.contains(mode) || !section.views.contains(view) then None
    else
      val (proseLines, _) = selectDoc(section.shortDoc, section.fullDoc, compact)
      val entryBlocks = section.entries
        .map(renderEntry(_, mode, view, compact, indent = 0))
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
