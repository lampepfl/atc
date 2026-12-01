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
):
  /** Slash spelling, e.g. `/review`. */
  val slashName: String = s"/$name"

  /** Whether the agent may see this skill in its catalog and load it via `readSkill`. */
  def modelInvocable: Boolean = !disableModelInvocation

  /** Usage line shown in `/help` and `/` completion. */
  val usage: String = if template.contains(Skill.ArgsPlaceholder) then s"/$name [args]" else s"/$name"

  /** Description shown in `/help`, tagging repository-defined skills explicitly. */
  val helpDescription: String = source match
    case Skill.Source.Global => description
    case Skill.Source.Project => s"$description (project)"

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

object Skill:
  val ArgsPlaceholder = "$ARGUMENTS"
  enum Source:
    case Global, Project

object Skills:
  private val SkillFileName = "SKILL.md"
  private val NameRe = "^[a-z0-9][a-z0-9_-]{0,47}$".r
  private val MaxFileBytes = 32 * 1024
  private val MaxSkills = 100
  private val MaxDescriptionChars = 72
  private val MaxResourceDepth = 4
  private val MaxResourceFiles = 50

  private[skills] final case class Frontmatter(
    description: Option[String],
    disableModelInvocation: Boolean,
  )

  /** Discover skills from `globalDir/skills` and (optionally) `projectRoot/.atc/skills`.
    * Supports both `<name>/SKILL.md` directories and flat `<name>.md` files (within a layer,
    * `<name>/SKILL.md` takes precedence over `<name>.md`). Names in `reservedNames` (e.g.
    * built-in slash commands and aliases, with or without leading `/`) can never be shadowed,
    * and global user skills always take precedence over project skills. */
  def load(
    globalDir: Path,
    projectRoot: Option[Path],
    reservedNames: Set[String] = Set.empty,
  ): List[Skill] =
    val reserved = reservedNames.map(n => n.trim.toLowerCase(Locale.ROOT).stripPrefix("/"))
    val byName = mutable.LinkedHashMap[String, Skill]()
    val globalSkillsDir = globalDir.resolve("skills").nn
    scan(globalSkillsDir, Skill.Source.Global, reserved, byName)
    projectRoot.foreach: root =>
      val projectSkillsDir = root.resolve(".atc").nn.resolve("skills").nn
      if !Config.samePath(projectSkillsDir, globalSkillsDir) then
        scan(projectSkillsDir, Skill.Source.Project, reserved, byName)
    byName.values.toList.sortBy(_.name)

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
                readSkill(skillFile, canonicalDir, name, source, Some(canonicalSkillDir))
                  .foreach(skill => target.update(name, skill))
        files.foreach: file =>
          if target.size < MaxSkills then
            val fileName = Option(file.getFileName).map(_.toString).getOrElse("")
            if fileName.toLowerCase(Locale.ROOT).endsWith(".md") then
              val stem = fileName.dropRight(3).toLowerCase(Locale.ROOT)
              if acceptName(stem, reserved, target) then
                readSkill(file, canonicalDir, stem, source, None).foreach(skill => target.update(stem, skill))
      catch case NonFatal(e) => Debug.trace(e)

  private def acceptName(name: String, reserved: Set[String], target: mutable.LinkedHashMap[String, Skill]): Boolean =
    NameRe.matches(name) && !reserved.contains(name) && !target.contains(name)

  private def readSkill(
    file: Path,
    canonicalDir: Path,
    name: String,
    source: Skill.Source,
    skillDir: Option[Path],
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
            Some(Skill(name, description, template, source, front.disableModelInvocation, skillDir))
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        None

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

  /** Parse optional `--- ... ---` frontmatter for `description:` and `disable-model-invocation:`. */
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
            val raw = line.substring(colon + 1).trim
            if raw.length >= 2 && ((raw.head == '"' && raw.last == '"') || (raw.head == '\'' && raw.last == '\''))
            then raw.drop(1).dropRight(1).trim
            else raw
        }
        val description = field("description").map(cleanDescription).filter(_.nonEmpty)
        val disableModel =
          field("disable-model-invocation", "disablemodelinvocation").exists(_.equalsIgnoreCase("true"))
        (Frontmatter(description, disableModel), body)
      else (Frontmatter(None, false), text)
    else (Frontmatter(None, false), text)

  private def fallbackDescription(body: String): String =
    val lines = body.linesIterator.map(_.trim).filter(_.nonEmpty).toList
    val candidate = lines
      .find(!_.startsWith("#"))
      .orElse(lines.headOption.map(_.dropWhile(_ == '#').trim))
      .getOrElse("skill")
    val cleaned = cleanDescription(candidate)
    if cleaned.nonEmpty then cleaned else "skill"

  private def cleanDescription(value: String): String =
    val oneLine = value.replaceAll("\\s+", " ").trim
    if oneLine.length <= MaxDescriptionChars then oneLine
    else TextFiles.takeChars(oneLine, MaxDescriptionChars - 1).trim + "…"
