package atc.skills

import atc.{Debug, TextFiles}
import atc.config.Config
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import java.util.Locale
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

  /** Sorted relative POSIX paths of companion files bundled inside this skill's directory
    * (excluding `SKILL.md` and hidden dotfiles), empty for flat `<name>.md` skills. */
  def resourceFiles: List[String] = dir match
    case None => Nil
    case Some(skillDir) => Skills.listResources(skillDir, source)

  /** Read a companion resource file inside this skill's directory by relative path. */
  def readResource(relativePath: String): String = dir match
    case None => throw IllegalArgumentException(s"Skill '$name' has no companion files.")
    case Some(skillDir) => Skills.readResource(name, skillDir, source, relativePath)

  /** Convert this discovered skill into the agent-facing [[atc.lib.Skill]] value,
    * eagerly loading all readable UTF-8 text companion files inside its directory. */
  def toLibSkill: atc.lib.Skill =
    val loadedFiles = dir.map(Skills.readTextResources(_, source)).getOrElse(Map.empty)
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
  private val MaxTotalResourceBytes = 512 * 1024

  /** Resolve the project root used for discovering and writing `.atc/skills`:
    * prefers the enclosing project config root when distinct from `globalDir`,
    * falling back to `cwd`. */
  def projectRoot(cwd: Path, globalDir: Path = Config.globalDir): Path =
    Config.projectRoot(cwd)
      .filterNot(r => Config.samePath(r.resolve(".atc").nn, globalDir))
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
    val reserved = reservedNames.map(n => n.trim.toLowerCase(Locale.ROOT).stripPrefix("/"))
    val globalSkillsDir = globalDir.resolve("skills").nn
    val globalMap = mutable.LinkedHashMap[String, Skill]()
    scan(globalSkillsDir, Skill.Source.Global, reserved, globalMap)
    val projectMap = mutable.LinkedHashMap[String, Skill]()
    projectRoot.foreach: root =>
      val projectSkillsDir = root.resolve(".atc").nn.resolve("skills").nn
      if !Config.samePath(projectSkillsDir, globalSkillsDir) then
        scan(projectSkillsDir, Skill.Source.Project, reserved, projectMap)
    (globalMap.values.toList ++ projectMap.values.toList)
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
        val abs = path.toAbsolutePath.nn.normalize.nn
        val absCwd = cwd.toAbsolutePath.nn.normalize.nn
        if skill.source == Skill.Source.Project && abs.startsWith(absCwd) then
          PlatformPath.portable(absCwd.relativize(abs).nn)
        else PlatformPath.display(abs)

  private def scan(
    dir: Path,
    source: Skill.Source,
    reserved: Set[String],
    target: mutable.LinkedHashMap[String, Skill],
  ): Unit =
    if Files.isDirectory(dir) && OwnerOnlyFiles.foreignOwner(dir).isEmpty then
      val canonicalDir = PlatformPath.canonical(dir)
      try
        val entries = Using.resource(Files.list(dir).nn)(_.iterator().nn.asScala.toList).sortBy(_.toString)
        // Check `<name>/SKILL.md` directories first so the standard folder layout takes precedence
        // over a same-named flat `<name>.md` file in the same skills directory.
        val (dirs, files) = entries.partition(Files.isDirectory(_))
        dirs.foreach: skillDir =>
          if target.size < MaxSkills then
            val name = Option(skillDir.getFileName).map(_.toString.toLowerCase(Locale.ROOT)).getOrElse("")
            val skillFile = skillDir.resolve(SkillFileName).nn
            if acceptName(name, reserved, target) && Files.exists(skillFile) &&
              OwnerOnlyFiles.foreignOwner(skillDir).isEmpty
            then
              val canonicalSkillDir = PlatformPath.canonical(skillDir)
              val dirAllowed = source == Skill.Source.Global || PlatformPath.within(canonicalSkillDir, canonicalDir)
              if dirAllowed && OwnerOnlyFiles.foreignOwner(canonicalSkillDir).isEmpty then
                readSkill(skillFile, canonicalDir, name, source, Some(canonicalSkillDir), skillDir)
                  .foreach(skill => target.update(name, skill))
        files.foreach: file =>
          if target.size < MaxSkills then
            val fileName = Option(file.getFileName).map(_.toString).getOrElse("")
            if fileName.toLowerCase(Locale.ROOT).endsWith(".md") then
              val stem = fileName.dropRight(3).toLowerCase(Locale.ROOT)
              if acceptName(stem, reserved, target) then
                readSkill(file, canonicalDir, stem, source, None, file).foreach(skill => target.update(stem, skill))
      catch case NonFatal(e) => Debug.trace(e)

  private def acceptName(name: String, reserved: Set[String], target: mutable.LinkedHashMap[String, Skill]): Boolean =
    NameRe.matches(name) && !reserved.contains(name) && !target.contains(name)

  private def readSkill(
    file: Path,
    canonicalDir: Path,
    name: String,
    source: Skill.Source,
    skillDir: Option[Path],
    entryPath: Path,
  ): Option[Skill] =
    try
      val canonical = PlatformPath.canonical(file)
      // Project skills must stay inside `.atc/skills` (no planted symlinks reading outside files).
      val allowedPath = source == Skill.Source.Global || PlatformPath.within(canonical, canonicalDir)
      if !allowedPath || !Files.isRegularFile(canonical) || OwnerOnlyFiles.foreignOwner(file).nonEmpty ||
        OwnerOnlyFiles.foreignOwner(canonical).nonEmpty
      then None
      else
        val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
        if bytes.length > MaxFileBytes then None
        else
          val raw = TextFiles.stripBom(String(bytes, UTF_8))
          val (front, body) = parseFrontmatter(raw)
          val template = body.trim
          if template.isEmpty then None
          else
            val description = front.description.getOrElse(fallbackDescription(template))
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
              )
            )
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        None

  /** Search model-invocable skills by case-insensitive whitespace-separated keywords
    * across name, description, instructions, and companion files. Empty/blank queries
    * return all model-invocable skills sorted by name. */
  def search(skills: List[Skill], query: String): List[atc.lib.Skill] =
    val visible = skills.filter(_.modelInvocable)
    val normalized = query.trim.toLowerCase(Locale.ROOT)
    if normalized.isEmpty then visible.sortBy(_.name).map(_.toLibSkill)
    else
      val terms = normalized.split("\\s+").toList.filter(_.nonEmpty)
      visible
        .flatMap: skill =>
          val lib = skill.toLibSkill
          val nameLower = lib.name.toLowerCase(Locale.ROOT)
          val descLower = lib.description.toLowerCase(Locale.ROOT)
          val bodyLower = lib.instructions.toLowerCase(Locale.ROOT)
          val filesLower = lib.files.map((p, c) => p.toLowerCase(Locale.ROOT) -> c.toLowerCase(Locale.ROOT))
          val matchesAll = terms.forall: t =>
            nameLower.contains(t) || descLower.contains(t) || bodyLower.contains(t) ||
              filesLower.exists((p, c) => p.contains(t) || c.contains(t))
          if !matchesAll then None
          else
            val rank =
              if nameLower == normalized then 0
              else if terms.forall(nameLower.contains) then 1
              else if terms.forall(t => nameLower.contains(t) || descLower.contains(t)) then 2
              else 3
            Some((rank, lib.name, lib))
        .sortBy((rank, name, _) => (rank, name))
        .map(_._3)

  /** Load all readable UTF-8 text companion files under `skillDir` (skipping binary,
    * unreadable, or oversized files) up to [[MaxTotalResourceBytes]]. */
  private[skills] def readTextResources(skillDir: Path, source: Skill.Source): Map[String, String] =
    val names = listResources(skillDir, source)
    if names.isEmpty then Map.empty
    else
      val canonicalDir = PlatformPath.canonical(skillDir)
      val out = mutable.LinkedHashMap[String, String]()
      var totalBytes = 0
      names.foreach: rel =>
        if totalBytes < MaxTotalResourceBytes then
          try
            val resolved = canonicalDir.resolve(rel).nn
            val canonical = PlatformPath.canonical(resolved)
            val allowed = source == Skill.Source.Global || PlatformPath.within(canonical, canonicalDir)
            if allowed && Files.isRegularFile(canonical) &&
              OwnerOnlyFiles.foreignOwner(resolved).isEmpty &&
              OwnerOnlyFiles.foreignOwner(canonical).isEmpty
            then
              val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
              if bytes.length <= MaxFileBytes && totalBytes + bytes.length <= MaxTotalResourceBytes then
                TextFiles.decodeStrictUtf8(bytes).map(TextFiles.stripBom).filter(!_.contains('\u0000')).foreach: text =>
                  out.update(rel, text)
                  totalBytes += bytes.length
          catch case NonFatal(e) => Debug.trace(e)
      out.toMap

  private[skills] def listResources(skillDir: Path, source: Skill.Source): List[String] =
    if !Files.isDirectory(skillDir) || OwnerOnlyFiles.foreignOwner(skillDir).nonEmpty then Nil
    else
      try
        val canonicalDir = PlatformPath.canonical(skillDir)
        Using.resource(Files.walk(canonicalDir, MaxResourceDepth).nn): stream =>
          stream
            .iterator()
            .nn
            .asScala
            .flatMap: entry =>
              if entry == canonicalDir then None
              else
                val rel = canonicalDir.relativize(entry).nn
                val portable = PlatformPath.portable(rel)
                val hidden = rel.iterator().nn.asScala.exists(_.toString.startsWith("."))
                if hidden || portable.equalsIgnoreCase(SkillFileName) then None
                else
                  try
                    val canonical = PlatformPath.canonical(entry)
                    val allowed = source == Skill.Source.Global || PlatformPath.within(canonical, canonicalDir)
                    if allowed && Files.isRegularFile(canonical) &&
                      OwnerOnlyFiles.foreignOwner(entry).isEmpty &&
                      OwnerOnlyFiles.foreignOwner(canonical).isEmpty
                    then Some(portable)
                    else None
                  catch case NonFatal(_) => None
            .toList
            .sorted
            .take(MaxResourceFiles)
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          Nil

  private[skills] def readResource(name: String, skillDir: Path, source: Skill.Source, relativePath: String): String =
    val cleaned = relativePath.trim.replace('\\', '/')
    if cleaned.isEmpty || cleaned.contains('\u0000') || cleaned.startsWith("/") then
      throw IllegalArgumentException(s"Invalid skill resource path: '$relativePath' (must be a relative path).")
    val parsed =
      try Path.of(cleaned).nn.normalize.nn
      catch case NonFatal(_) => throw IllegalArgumentException(s"Invalid skill resource path: '$relativePath'.")
    val hasHiddenOrParent = parsed.isAbsolute || parsed.iterator().nn.asScala.exists { part =>
      val s = part.toString
      s == ".." || s.startsWith(".")
    }
    if hasHiddenOrParent then
      throw IllegalArgumentException(s"Invalid skill resource path: '$relativePath' (cannot escape skill directory).")
    val canonicalDir = PlatformPath.canonical(skillDir)
    val resolved = canonicalDir.resolve(parsed).nn
    if !Files.exists(resolved, LinkOption.NOFOLLOW_LINKS) && !Files.exists(resolved) then
      throw IllegalArgumentException(s"Skill '$name' has no resource '$relativePath'.")
    val canonical = PlatformPath.canonical(resolved)
    val allowed = source == Skill.Source.Global || PlatformPath.within(canonical, canonicalDir)
    if !allowed || !Files.isRegularFile(canonical) ||
      OwnerOnlyFiles.foreignOwner(resolved).nonEmpty || OwnerOnlyFiles.foreignOwner(canonical).nonEmpty
    then
      throw IllegalArgumentException(s"Skill '$name' resource '$relativePath' is not accessible.")
    val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
    if bytes.length > MaxFileBytes then
      throw IllegalArgumentException(
        s"Skill '$name' resource '$relativePath' exceeds the ${MaxFileBytes / 1024} KiB size limit."
      )
    TextFiles.stripBom(String(bytes, UTF_8))

  /** Parse optional `--- ... ---` frontmatter for `description:`, `disable-model-invocation:`,
    * and `enabled:` / `disabled:`. */
  private[skills] def parseFrontmatter(text: String): (Frontmatter, String) =
    val lines = TextFiles.splitLines(text).lines
    if lines.headOption.exists(_.trim == "---") then
      val end = lines.indexWhere(_.trim == "---", 1)
      if end > 0 then
        val header = lines.slice(1, end)
        val body = lines.drop(end + 1).mkString("\n")
        def field(names: String*): Option[String] = header.collectFirst {
          case line if names.exists(n => line.trim.toLowerCase(Locale.ROOT).startsWith(n + ":")) =>
            val colon = line.indexOf(':')
            unquoteYamlScalar(line.substring(colon + 1).trim)
        }
        val description = field("description").map(cleanDescription).filter(_.nonEmpty)
        val disableModel =
          field("disable-model-invocation", "disablemodelinvocation").exists(_.equalsIgnoreCase("true"))
        val enabled =
          !field("enabled").exists(_.equalsIgnoreCase("false")) &&
            !field("disabled").exists(_.equalsIgnoreCase("true"))
        (Frontmatter(description, disableModel, enabled), body)
      else (Frontmatter(None, false, enabled = true), text)
    else (Frontmatter(None, false, enabled = true), text)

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
    truncateDescription(value.replaceAll("\\s+", " ").trim, MaxDescriptionChars)

  private[atc] def truncateDescription(oneLine: String, maxChars: Int): String =
    if oneLine.length <= maxChars then oneLine
    else TextFiles.takeChars(oneLine, maxChars - 1).trim + "…"
