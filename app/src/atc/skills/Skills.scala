package atc.skills

import atc.{Debug, TextFiles}
import atc.config.Config
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitOption, FileVisitResult, Files, LinkOption, Path, SimpleFileVisitor}
import java.util.{EnumSet, Locale}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** User- or project-defined Markdown skill (`~/.atc/skills/<name>/SKILL.md`,
  * `~/.atc/skills/<name>.md`, `.atc/skills/<name>/SKILL.md`, or `.atc/skills/<name>.md`).
  * Invoking `/<name> [args]` expands the Markdown template into a normal user prompt
  * rather than executing arbitrary code directly. Unless `disable-model-invocation: true`
  * is set in frontmatter, the model also sees a compact catalog entry and may load the
  * skill's instructions (and companion files in its folder) on demand via `readSkill`. */
final case class Skill(
  name: String,
  description: String,
  template: String,
  source: Skill.Source,
  disableModelInvocation: Boolean = false,
  dir: Option[Path] = None,
  enabled: Boolean = true,
  file: Option[Path] = None,
  entryPath: Option[Path] = None,
  /** Sorted relative POSIX paths of companion files bundled inside this skill's directory
    * (excluding `SKILL.md` and hidden dotfiles), empty for flat `<name>.md` skills. */
  resourceFiles: List[String] = Nil,
):
  /** Slash spelling, e.g. `/review`. */
  val slashName: String = s"/$name"

  /** Whether the agent may see this skill in its catalog and load it via `readSkill`. */
  def modelInvocable: Boolean = enabled && !disableModelInvocation

  /** Usage line shown in `/help` and `/` completion. */
  val usage: String = if template.contains(Skill.ArgsPlaceholder) then s"/$name [args]" else s"/$name"

  /** Description shown in `/help` and `/` completion, truncated and tagging repository skills. */
  val helpDescription: String =
    val short = Skills.truncateDescription(description, Skills.MaxHelpDescriptionChars)
    source match
      case Skill.Source.Global => short
      case Skill.Source.Project => s"$short (project)"

  /** Expand the template with the user's argument string. */
  def expand(arg: String): String =
    val trimmed = arg.trim
    if template.contains(Skill.ArgsPlaceholder) then template.replace(Skill.ArgsPlaceholder, trimmed)
    else if trimmed.isEmpty then template
    else s"$template\n\n$trimmed"

  /** Read a companion resource file inside this skill's directory by relative path. */
  def readResource(relativePath: String): String = dir match
    case None => throw IllegalArgumentException(s"Skill '$name' has no companion files.")
    case Some(skillDir) => Skills.readResource(name, skillDir, source, relativePath)

  /** Convert this discovered skill into the agent-facing [[atc.lib.Skill]] value,
    * eagerly loading all readable unclassified UTF-8 text companion files inside its directory. */
  def toLibSkill: atc.lib.Skill = toLibSkill(_ => false)

  def toLibSkill(isClassified: Path => Boolean): atc.lib.Skill =
    val loadedFiles = dir.map(Skills.readTextResources(_, source, isClassified)).getOrElse(Map.empty)
    atc.lib.Skill(
      name = name,
      description = description,
      instructions = template,
      files = loadedFiles,
      disableModelInvocation = disableModelInvocation,
    )

object Skill:
  val ArgsPlaceholder = "$ARGUMENTS"
  enum Source:
    case Global, Project
    def label: String = this match
      case Global => "user"
      case Project => "project"

object Skills:
  private[skills] val SkillFileName = "SKILL.md"
  private[skills] val NameRe = "^[a-z0-9][a-z0-9_-]{0,47}$".r
  private[skills] val MaxFileBytes = 32 * 1024
  private val MaxSkills = 100
  private[skills] val MaxDescriptionChars = 300
  private[skills] val MaxHelpDescriptionChars = 72
  private[skills] val MaxResourceDepth = 4
  private[skills] val MaxResourceFiles = 50
  private[skills] val MaxTotalResourceBytes = 512 * 1024

  /** Normalize a user- or model-supplied skill name (trim, strip leading `/`, lowercase). */
  private[atc] def normalizeName(raw: String): String =
    raw.trim.stripPrefix("/").toLowerCase(Locale.ROOT)

  /** Resolve the project root used for discovering and writing `.atc/skills`:
    * prefers the enclosing project config root when distinct from `globalDir`,
    * falling back to `cwd`. */
  def projectRoot(cwd: Path, globalDir: Path = Config.globalDir): Path =
    Config.projectRoot(cwd)
      .filterNot(r => PlatformPath.samePath(r / ".atc", globalDir))
      .getOrElse(cwd)

  private[skills] final case class Frontmatter(
    description: Option[String],
    disableModelInvocation: Boolean,
    enabled: Boolean = true,
  )

  /** Discover active (enabled) skills from `globalDir/skills` and (optionally)
    * `projectRoot/.atc/skills`. Supports both `<name>/SKILL.md` directories and flat `<name>.md`
    * files (within a layer, `<name>/SKILL.md` takes precedence over `<name>.md`). Names in
    * `reservedNames` (e.g. built-in slash commands and aliases, with or without leading `/`) can
    * never be shadowed, and enabled global user skills take precedence over project skills. */
  def load(
    globalDir: Path,
    projectRoot: Option[Path],
    reservedNames: Set[String] = Set.empty,
  ): List[Skill] =
    active(loadAll(globalDir, projectRoot, reservedNames))

  /** Discover all skills (enabled and disabled, across both user and project layers), keeping
    * same-named user and project skills distinct so `/skills` can manage each independently. */
  def loadAll(
    globalDir: Path,
    projectRoot: Option[Path],
    reservedNames: Set[String] = Set.empty,
  ): List[Skill] =
    val reserved = reservedNames.map(normalizeName)
    val globalSkillsDir = globalDir / "skills"
    val globalSkills = scan(globalSkillsDir, Skill.Source.Global, reserved)
    val projectSkills = projectRoot.toList.flatMap: root =>
      val projectSkillsDir = root / ".atc" / "skills"
      if PlatformPath.samePath(projectSkillsDir, globalSkillsDir) then Nil
      else scan(projectSkillsDir, Skill.Source.Project, reserved)
    (globalSkills ++ projectSkills)
      .sortBy(s => (s.name, if s.source == Skill.Source.Global then 0 else 1))

  /** Active (enabled) skills after applying global-over-project precedence. */
  def active(all: List[Skill]): List[Skill] =
    val byName = mutable.LinkedHashMap[String, Skill]()
    all.filter(s => s.enabled && s.source == Skill.Source.Global).foreach(s => byName.update(s.name, s))
    all.filter(s => s.enabled && s.source == Skill.Source.Project).foreach: s =>
      if !byName.contains(s.name) then byName.update(s.name, s)
    byName.values.toList.sortBy(_.name)

  /** True when `skill` is a project skill hidden by an enabled global skill of the same name. */
  def isShadowed(skill: Skill, all: List[Skill]): Boolean =
    skill.source == Skill.Source.Project &&
      all.exists(other => other.name == skill.name && other.source == Skill.Source.Global && other.enabled)

  /** Human-readable path for `skill`, preferring relative paths inside `cwd`. */
  def displayLocation(skill: Skill, cwd: Path): String =
    skill.file.orElse(skill.entryPath) match
      case None =>
        val root = if skill.source == Skill.Source.Project then ".atc/skills" else "~/.atc/skills"
        if skill.dir.isDefined then s"$root/${skill.name}/$SkillFileName" else s"$root/${skill.name}.md"
      case Some(path) =>
        if skill.source == Skill.Source.Project then PlatformPath.displayRelative(cwd, path)
        else PlatformPath.display(path.toAbsolutePath.nn.normalize.nn)

  private def scan(dir: Path, source: Skill.Source, reserved: Set[String]): List[Skill] =
    if !Files.isDirectory(dir) || OwnerOnlyFiles.foreignOwner(dir).nonEmpty then Nil
    else
      val canonicalDir = PlatformPath.canonical(dir)
      val found = mutable.LinkedHashMap[String, Skill]()
      try
        val entries = Using.resource(Files.list(dir).nn)(_.iterator().nn.asScala.toList).sortBy(_.toString)
        // Check `<name>/SKILL.md` directories first so the standard folder layout takes precedence
        // over a same-named flat `<name>.md` file in the same skills directory.
        val (dirs, files) = entries.partition(Files.isDirectory(_))
        dirs.foreach: skillDir =>
          if found.size < MaxSkills then
            val name = Option(skillDir.getFileName).map(_.toString.toLowerCase(Locale.ROOT)).getOrElse("")
            val skillFile = skillDir / SkillFileName
            if acceptName(name, reserved, found) && Files.exists(skillFile) &&
              OwnerOnlyFiles.foreignOwner(skillDir).isEmpty
            then
              val canonicalSkillDir = PlatformPath.canonical(skillDir)
              val dirAllowed = source == Skill.Source.Global || PlatformPath.within(canonicalSkillDir, canonicalDir)
              if dirAllowed && OwnerOnlyFiles.foreignOwner(canonicalSkillDir).isEmpty then
                readSkill(skillFile, canonicalDir, name, source, Some(canonicalSkillDir), skillDir)
                  .foreach(skill => found.update(name, skill))
        files.foreach: file =>
          if found.size < MaxSkills then
            val fileName = Option(file.getFileName).map(_.toString).getOrElse("")
            if fileName.toLowerCase(Locale.ROOT).endsWith(".md") then
              val stem = fileName.dropRight(3).toLowerCase(Locale.ROOT)
              if acceptName(stem, reserved, found) then
                readSkill(file, canonicalDir, stem, source, None, file).foreach(skill => found.update(stem, skill))
      catch case NonFatal(e) => Debug.trace(e)
      found.values.toList

  private def acceptName(name: String, reserved: Set[String], target: mutable.LinkedHashMap[String, Skill]): Boolean =
    NameRe.matches(name) && !reserved.contains(name) && !target.contains(name)

  private def safeSkillFile(file: Path, canonicalRoot: Path, source: Skill.Source): Option[Path] =
    val canonical = PlatformPath.canonical(file)
    // Project skills must stay inside `.atc/skills` (no planted symlinks reading outside files).
    val allowed = source == Skill.Source.Global || PlatformPath.within(canonical, canonicalRoot)
    if !allowed || !Files.isRegularFile(canonical) || OwnerOnlyFiles.foreignOwner(file).nonEmpty then None
    else if canonical != file && OwnerOnlyFiles.foreignOwner(canonical).nonEmpty then None
    else Some(canonical)

  private def readSkill(
    file: Path,
    canonicalDir: Path,
    name: String,
    source: Skill.Source,
    skillDir: Option[Path],
    entryPath: Path,
  ): Option[Skill] =
    try
      safeSkillFile(file, canonicalDir, source).flatMap: canonical =>
        val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
        if bytes.length > MaxFileBytes then None
        else
          val raw = TextFiles.stripBom(String(bytes, UTF_8))
          val (front, body) = parseFrontmatter(raw)
          val template = body.trim
          if template.isEmpty then None
          else
            val description = front.description.getOrElse(fallbackDescription(template))
            val resources = skillDir.map(listResources(_, source)).getOrElse(Nil)
            Some(
              Skill(
                name = name,
                description = description,
                template = template,
                source = source,
                disableModelInvocation = front.disableModelInvocation,
                dir = skillDir,
                enabled = front.enabled,
                file = Some(file),
                entryPath = Some(entryPath),
                resourceFiles = resources,
              )
            )
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        None

  /** Search model-invocable skills by case-insensitive whitespace-separated keywords
    * across name, description, instructions, and unclassified companion files. Empty/blank
    * queries return all model-invocable skills sorted by name. */
  def search(skills: List[Skill], query: String, isClassified: Path => Boolean = _ => false): List[atc.lib.Skill] =
    val visible = skills.filter(_.modelInvocable)
    val normalized = query.trim.toLowerCase(Locale.ROOT)
    if normalized.isEmpty then visible.sortBy(_.name).map(_.toLibSkill(isClassified))
    else
      val terms = normalized.split("\\s+").toList.filter(_.nonEmpty)
      visible
        .flatMap: skill =>
          val nameLower = skill.name.toLowerCase(Locale.ROOT)
          val descLower = skill.description.toLowerCase(Locale.ROOT)
          val bodyLower = skill.template.toLowerCase(Locale.ROOT)
          val unmatched = terms.filterNot(t => nameLower.contains(t) || descLower.contains(t) || bodyLower.contains(t))
          if unmatched.isEmpty then
            val rank =
              if nameLower == normalized then 0
              else if terms.forall(nameLower.contains) then 1
              else if terms.forall(t => nameLower.contains(t) || descLower.contains(t)) then 2
              else 3
            Some((rank, skill.name, skill.toLibSkill(isClassified)))
          else
            skill.dir.flatMap: skillDir =>
              val loadedFiles = readTextResources(skillDir, skill.source, isClassified)
              val filesLower = loadedFiles.map((p, c) => p.toLowerCase(Locale.ROOT) -> c.toLowerCase(Locale.ROOT))
              val matched = unmatched.forall(t => filesLower.exists((p, c) => p.contains(t) || c.contains(t)))
              Option.when(matched):
                val lib = atc.lib.Skill(
                  name = skill.name,
                  description = skill.description,
                  instructions = skill.template,
                  files = loadedFiles,
                  disableModelInvocation = skill.disableModelInvocation,
                )
                (3, lib.name, lib)
        .sortBy((rank, name, _) => (rank, name))
        .map(_._3)

  /** Load all readable unclassified UTF-8 text companion files under `skillDir` (skipping
    * classified, binary, unreadable, or oversized files) up to [[MaxTotalResourceBytes]]. */
  private[skills] def readTextResources(
    skillDir: Path,
    source: Skill.Source,
    isClassified: Path => Boolean = _ => false,
  ): Map[String, String] =
    val entries = listResourceEntries(skillDir, source)
    if entries.isEmpty then Map.empty
    else
      val out = mutable.LinkedHashMap[String, String]()
      var totalBytes = 0
      entries.foreach: (rel, canonical) =>
        if totalBytes < MaxTotalResourceBytes && !isClassified(canonical) then
          try
            val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
            if bytes.length <= MaxFileBytes && totalBytes + bytes.length <= MaxTotalResourceBytes then
              TextFiles.decodeStrictUtf8(bytes).map(TextFiles.stripBom).filter(!_.contains('\u0000')).foreach: text =>
                out.update(rel, text)
                totalBytes += bytes.length
          catch case NonFatal(e) => Debug.trace(e)
      out.toMap

  private[skills] def listResources(skillDir: Path, source: Skill.Source): List[String] =
    listResourceEntries(skillDir, source).map(_._1)

  private def listResourceEntries(skillDir: Path, source: Skill.Source): List[(String, Path)] =
    if !Files.isDirectory(skillDir) || OwnerOnlyFiles.foreignOwner(skillDir).nonEmpty then Nil
    else
      try
        val canonicalDir = PlatformPath.canonical(skillDir)
        val found = mutable.ArrayBuffer[(String, Path)]()
        Files.walkFileTree(
          canonicalDir,
          EnumSet.noneOf(classOf[FileVisitOption]),
          MaxResourceDepth,
          new SimpleFileVisitor[Path]:
            override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
              if dir == canonicalDir then FileVisitResult.CONTINUE
              else
                val hidden = Option(dir.getFileName).exists(_.toString.startsWith("."))
                if hidden || PlatformPath.isLink(dir) || OwnerOnlyFiles.foreignOwner(dir).nonEmpty then
                  FileVisitResult.SKIP_SUBTREE
                else if source == Skill.Source.Project &&
                  !PlatformPath.within(PlatformPath.canonical(dir), canonicalDir)
                then FileVisitResult.SKIP_SUBTREE
                else FileVisitResult.CONTINUE

            override def visitFile(entry: Path, attrs: BasicFileAttributes): FileVisitResult =
              val hidden = Option(entry.getFileName).exists(_.toString.startsWith("."))
              if !hidden then
                val portable = PlatformPath.portable(canonicalDir.relativize(entry).nn)
                if !portable.equalsIgnoreCase(SkillFileName) then
                  try safeSkillFile(entry, canonicalDir, source).foreach(canonical => found += (portable -> canonical))
                  catch case NonFatal(_) => ()
              FileVisitResult.CONTINUE

            override def visitFileFailed(file: Path, exc: IOException): FileVisitResult =
              FileVisitResult.CONTINUE
        )
        found.sortBy(_._1).take(MaxResourceFiles).toList
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          Nil

  /** Validate and normalize a relative companion/resource path inside a skill directory.
    * Returns its non-empty POSIX segments (never absolute, hidden, or containing `.` / `..`). */
  private[skills] def validateRelativePath(
    rawPath: String,
    label: String,
    maxDepth: Option[Int] = None,
    forbidSkillFile: Boolean = false,
  ): List[String] =
    val cleaned = rawPath.trim.replace('\\', '/')
    if cleaned.isEmpty || cleaned.contains('\u0000') || cleaned.startsWith("/") || cleaned.endsWith("/") then
      throw IllegalArgumentException(s"Invalid $label '$rawPath' (must be a relative path).")
    val parsed =
      try Path.of(cleaned).nn.normalize.nn
      catch case NonFatal(_) => throw IllegalArgumentException(s"Invalid $label '$rawPath'.")
    val parts = parsed.iterator().nn.asScala.map(_.toString).toList
    val invalidPart = parsed.isAbsolute || parts.isEmpty ||
      parts.exists(p => p.isEmpty || p == "." || p == ".." || p.startsWith("."))
    if invalidPart then
      throw IllegalArgumentException(
        s"Invalid $label '$rawPath' (cannot escape skill directory or use hidden segments)."
      )
    maxDepth.foreach: limit =>
      if parts.size > limit then
        throw IllegalArgumentException(s"$label '$rawPath' exceeds the maximum nesting depth of $limit.")
    val portable = parts.mkString("/")
    if forbidSkillFile && portable.equalsIgnoreCase(SkillFileName) then
      throw IllegalArgumentException(
        s"Companion files cannot include '$SkillFileName'; pass the main prompt as `instructions`."
      )
    parts

  private[skills] def readResource(name: String, skillDir: Path, source: Skill.Source, relativePath: String): String =
    val parts = validateRelativePath(relativePath, "skill resource path")
    val canonicalDir = PlatformPath.canonical(skillDir)
    val resolved = canonicalDir / Path.of(parts.mkString("/")).nn
    if !Files.exists(resolved, LinkOption.NOFOLLOW_LINKS) && !Files.exists(resolved) then
      throw IllegalArgumentException(s"Skill '$name' has no resource '$relativePath'.")
    val canonical = safeSkillFile(resolved, canonicalDir, source).getOrElse:
      throw IllegalArgumentException(s"Skill '$name' resource '$relativePath' is not accessible.")
    val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
    if bytes.length > MaxFileBytes then
      throw IllegalArgumentException(
        s"Skill '$name' resource '$relativePath' exceeds the ${MaxFileBytes / 1024} KiB size limit."
      )
    TextFiles.stripBom(String(bytes, UTF_8))

  /** Split `lines` into `(headerLines, bodyLines)` when wrapped in a `--- ... ---` YAML frontmatter fence. */
  private[skills] def splitFrontmatterLines(lines: List[String]): Option[(List[String], List[String])] =
    if lines.headOption.exists(_.trim == "---") then
      val end = lines.indexWhere(_.trim == "---", 1)
      if end > 0 then Some((lines.slice(1, end), lines.drop(end + 1)))
      else None
    else None

  /** Parse optional `--- ... ---` frontmatter for `description:`, `disable-model-invocation:`,
    * and `enabled:` / `disabled:`. */
  private[skills] def parseFrontmatter(text: String): (Frontmatter, String) =
    splitFrontmatterLines(TextFiles.splitLines(text).lines) match
      case Some((header, bodyLines)) =>
        val body = bodyLines.mkString("\n")
        def field(names: String*): Option[String] = header.collectFirst:
          case line if names.exists(n => line.trim.toLowerCase(Locale.ROOT).startsWith(n + ":")) =>
            val colon = line.indexOf(':')
            unquoteYamlScalar(line.substring(colon + 1).trim)
        val description = field("description").map(cleanDescription).filter(_.nonEmpty)
        val disableModel =
          field("disable-model-invocation", "disablemodelinvocation").exists(_.equalsIgnoreCase("true"))
        val enabled =
          !field("enabled").exists(_.equalsIgnoreCase("false")) &&
            !field("disabled").exists(_.equalsIgnoreCase("true"))
        (Frontmatter(description, disableModel, enabled), body)
      case None =>
        (Frontmatter(None, false, enabled = true), text)

  private def fallbackDescription(body: String): String =
    val lines = body.linesIterator.map(_.trim).filter(_.nonEmpty).toList
    val candidate = lines
      .find(!_.startsWith("#"))
      .orElse(lines.headOption.map(_.dropWhile(_ == '#').trim))
      .getOrElse("skill")
    val cleaned = cleanDescription(candidate)
    if cleaned.nonEmpty then cleaned else "skill"

  private def unquoteYamlScalar(raw: String): String =
    if raw.length >= 2 && raw.head == '"' && raw.last == '"' then
      val inner = raw.substring(1, raw.length - 1)
      val out = StringBuilder(inner.length)
      var i = 0
      while i < inner.length do
        val c = inner.charAt(i)
        if c == '\\' && i + 1 < inner.length then
          inner.charAt(i + 1) match
            case '"' => out.append('"')
            case '\\' => out.append('\\')
            case 'n' => out.append('\n')
            case 'r' => out.append('\r')
            case 't' => out.append('\t')
            case other => out.append('\\').append(other)
          i += 2
        else
          out.append(c)
          i += 1
      out.toString.trim
    else if raw.length >= 2 && raw.head == '\'' && raw.last == '\'' then
      raw.substring(1, raw.length - 1).replace("''", "'").trim
    else raw

  private def cleanDescription(value: String): String =
    truncateDescription(TextFiles.collapseWhitespace(value), MaxDescriptionChars)

  private[atc] def truncateDescription(oneLine: String, maxChars: Int): String =
    TextFiles.truncateEllipsis(oneLine, maxChars)
