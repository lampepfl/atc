package atc.skills

import atc.TextFiles
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{FileVisitResult, Files, LinkOption, Path, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.util.Locale
import scala.util.Using

/** User-initiated management of discovered skills: resolving skill references, toggling
  * `enabled: false` in frontmatter, and safely deleting a skill directory or flat `.md` file
  * without ever following symlinks out of the skills root or deleting symlink targets. */
object SkillManager:

  /** Resolve a user-supplied skill reference (`name`, `/name`, `user:name`, `global:name`, or
    * `project:name`) against `all`. Ambiguous bare names that exist in both user and project
    * scopes return an actionable error asking the user to qualify the scope. */
  def resolveTarget(all: List[Skill], rawRef: String): Either[String, Skill] =
    val cleaned = rawRef.trim
    if cleaned.isEmpty then Left("Specify a skill name.")
    else
      val parsed: Either[String, (Option[Skill.Source], String)] = cleaned.indexOf(':') match
        case idx if idx > 0 =>
          val prefix = cleaned.substring(0, idx).trim.toLowerCase(Locale.ROOT)
          val rest = cleaned.substring(idx + 1).trim
          prefix match
            case "user" | "global" => Right((Some(Skill.Source.Global), rest))
            case "project" => Right((Some(Skill.Source.Project), rest))
            case other => Left(s"Unknown skill scope '$other' (use user:<name> or project:<name>).")
        case _ => Right((None, cleaned))
      parsed.flatMap: (scopeOpt, rawName) =>
        val name = rawName.stripPrefix("/").toLowerCase(Locale.ROOT)
        if name.isEmpty then Left("Specify a skill name.")
        else
          val matches = all.filter(s => s.name == name && scopeOpt.forall(_ == s.source))
          matches match
            case Nil =>
              val qualified = scopeOpt.fold(s"/$name")(src => s"${src.label}:/$name")
              Left(s"Unknown skill $qualified (run /skills to list available skills).")
            case single :: Nil => Right(single)
            case _ =>
              Left(s"Both user and project define '/$name'. Specify user:$name or project:$name.")

  /** Short reference used in completions and messages: bare `name` when unique across layers,
    * or `user:name` / `project:name` when both layers define the same skill name. */
  def refFor(skill: Skill, all: List[Skill]): String =
    val duplicate = all.count(_.name == skill.name) > 1
    if duplicate then s"${skill.source.label}:${skill.name}" else skill.name

  /** Resolve a skill by exact `(name, source)` pair (used by interactive UI actions). */
  def findExact(all: List[Skill], name: String, source: Skill.Source): Option[Skill] =
    val normalized = name.trim.stripPrefix("/").toLowerCase(Locale.ROOT)
    all.find(s => s.name == normalized && s.source == source)

  /** Parse a protocol scope string (`"user"` / `"global"` / `"project"`). */
  def parseSource(raw: String): Option[Skill.Source] = raw.trim.toLowerCase(Locale.ROOT) match
    case "user" | "global" => Some(Skill.Source.Global)
    case "project" => Some(Skill.Source.Project)
    case _ => None

  /** Enable or disable `skill` by updating `enabled: false` in its Markdown frontmatter.
    * Preserves existing frontmatter fields, instructions, line endings, and file permissions. */
  def setEnabled(
    skill: Skill,
    enabled: Boolean,
    globalDir: Path,
    projectRoot: Option[Path],
  ): Skill =
    val skillsRoot = skillsDirFor(skill.source, globalDir, projectRoot)
    val file = skill.file.getOrElse(
      throw IllegalArgumentException(s"Skill '/${skill.name}' has no backing file on disk.")
    )
    verifyFilePath(skill, file, skillsRoot)

    val canonical = PlatformPath.canonical(file)
    if !Files.isRegularFile(canonical) then
      throw IllegalArgumentException(s"Skill file no longer exists: ${PlatformPath.display(file)}")
    if OwnerOnlyFiles.foreignOwner(file).nonEmpty || OwnerOnlyFiles.foreignOwner(canonical).nonEmpty then
      throw SecurityException(s"Refusing to modify skill file owned by another user: ${PlatformPath.display(file)}")

    val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(Skills.MaxFileBytes + 1).nn)
    if bytes.length > Skills.MaxFileBytes then
      throw IllegalArgumentException(
        s"Skill '/${skill.name}' exceeds the ${Skills.MaxFileBytes / 1024} KiB size limit."
      )
    val raw = String(bytes, UTF_8)
    val hasBom = raw.startsWith("\uFEFF")
    val withoutBom = if hasBom then raw.substring(1) else raw
    val updatedBody = updateEnabledFrontmatter(withoutBom, enabled)
    val finalText = if hasBom then "\uFEFF" + updatedBody else updatedBody
    val outBytes = finalText.getBytes(UTF_8)
    if outBytes.length > Skills.MaxFileBytes then
      throw IllegalArgumentException(
        s"Updated skill '/${skill.name}' would exceed the ${Skills.MaxFileBytes / 1024} KiB size limit."
      )
    if finalText != raw then
      OwnerOnlyFiles.replace(canonical, outBytes, keepPermissions = true)
    skill.copy(enabled = enabled)

  /** Safely delete `skill` from disk (either its `<name>/` directory or its flat `<name>.md`
    * file). Never follows symbolic links out of the skills directory or deletes symlink targets. */
  def delete(
    skill: Skill,
    globalDir: Path,
    projectRoot: Option[Path],
    cwd: Path,
  ): String =
    val skillsRoot = skillsDirFor(skill.source, globalDir, projectRoot)
    val entry = skill.entryPath.orElse(skill.file).getOrElse(
      throw IllegalArgumentException(s"Skill '/${skill.name}' has no backing path on disk.")
    )
    verifyEntryDirectChild(skill, entry, skillsRoot)
    val display = Skills.displayLocation(skill, cwd)

    if !Files.exists(entry, LinkOption.NOFOLLOW_LINKS) then
      throw IllegalArgumentException(s"Skill '/${skill.name}' no longer exists at $display.")
    if OwnerOnlyFiles.foreignOwner(entry).nonEmpty then
      throw SecurityException(s"Refusing to delete skill owned by another user: $display")

    if Files.isSymbolicLink(entry) then
      // Remove only the symlink itself; never traverse into or delete the symlink target.
      Files.delete(entry)
    else if Files.isDirectory(entry, LinkOption.NOFOLLOW_LINKS) then
      deleteTreeSafely(entry)
    else if Files.isRegularFile(entry, LinkOption.NOFOLLOW_LINKS) then
      Files.delete(entry)
    else
      throw SecurityException(s"Refusing to delete non-standard skill entry: $display")
    display

  /** Update `enabled` in Markdown YAML frontmatter while preserving other keys, comments, body,
    * and newline style. Setting `enabled = true` omits the default `enabled` key (and removes an
    * empty frontmatter fence); setting `enabled = false` records `enabled: false`. */
  private[skills] def updateEnabledFrontmatter(text: String, enabled: Boolean): String =
    val eol = if text.contains("\r\n") then "\r\n" else "\n"
    val trailingNewline = text.endsWith("\n")
    val split = TextFiles.splitLines(text)
    val lines = split.lines

    def isEnabledKey(line: String): Boolean =
      val lower = line.trim.toLowerCase(Locale.ROOT)
      lower.startsWith("enabled:") || lower.startsWith("disabled:")

    if lines.headOption.exists(_.trim == "---") then
      val end = lines.indexWhere(_.trim == "---", 1)
      if end > 0 then
        val header = lines.slice(1, end).filterNot(isEnabledKey)
        val bodyLines = lines.drop(end + 1)
        val newLines =
          if enabled then
            if header.forall(_.trim.isEmpty) then bodyLines.dropWhile(_.trim.isEmpty)
            else ("---" +: header :+ "---") ++ bodyLines
          else
            ("---" +: (header :+ "enabled: false") :+ "---") ++ bodyLines
        val joined = newLines.mkString(eol)
        if trailingNewline && !joined.endsWith(eol) then joined + eol else joined
      else prependWhenDisabled(text, enabled, eol)
    else prependWhenDisabled(text, enabled, eol)

  private def prependWhenDisabled(text: String, enabled: Boolean, eol: String): String =
    if enabled then text
    else s"---${eol}enabled: false${eol}---${eol}${eol}$text"

  private def skillsDirFor(source: Skill.Source, globalDir: Path, projectRoot: Option[Path]): Path =
    source match
      case Skill.Source.Global => globalDir.resolve("skills").nn
      case Skill.Source.Project =>
        val root = projectRoot.getOrElse(
          throw IllegalArgumentException("No project directory is active for project skills.")
        )
        root.resolve(".atc").nn.resolve("skills").nn

  private def verifyEntryDirectChild(skill: Skill, entry: Path, skillsRoot: Path): Unit =
    if !Files.isDirectory(skillsRoot) || OwnerOnlyFiles.foreignOwner(skillsRoot).nonEmpty then
      throw SecurityException(s"Skills directory is not safely accessible: ${PlatformPath.display(skillsRoot)}")
    val absRoot = skillsRoot.toAbsolutePath.nn.normalize.nn
    val absEntry = entry.toAbsolutePath.nn.normalize.nn
    val parent = Option(absEntry.getParent)
    val fileName = Option(absEntry.getFileName).map(_.toString.toLowerCase(Locale.ROOT)).getOrElse("")
    val validName = fileName == skill.name || fileName == s"${skill.name}.md"
    if !parent.exists(_ == absRoot) || !validName then
      throw SecurityException(s"Refusing to touch path outside skills directory: ${PlatformPath.display(entry)}")
    if skill.source == Skill.Source.Project then
      val canonicalRoot = PlatformPath.canonical(skillsRoot)
      if !Files.isSymbolicLink(absEntry) then
        val canonicalEntry = PlatformPath.canonical(absEntry)
        if !PlatformPath.within(canonicalEntry, canonicalRoot) then
          throw SecurityException(
            s"Refusing to modify project skill outside .atc/skills: ${PlatformPath.display(entry)}"
          )

  private def verifyFilePath(skill: Skill, file: Path, skillsRoot: Path): Unit =
    if !Files.isDirectory(skillsRoot) || OwnerOnlyFiles.foreignOwner(skillsRoot).nonEmpty then
      throw SecurityException(s"Skills directory is not safely accessible: ${PlatformPath.display(skillsRoot)}")
    val entry = skill.entryPath.getOrElse(file)
    verifyEntryDirectChild(skill, entry, skillsRoot)
    val absEntry = entry.toAbsolutePath.nn.normalize.nn
    val absFile = file.toAbsolutePath.nn.normalize.nn
    val fileName = Option(absFile.getFileName).map(_.toString).getOrElse("")
    val expected =
      if absFile == absEntry then fileName.toLowerCase(Locale.ROOT) == s"${skill.name}.md"
      else Option(absFile.getParent).contains(absEntry) && fileName == Skills.SkillFileName
    if !expected then
      throw SecurityException(s"Refusing to modify unexpected skill file path: ${PlatformPath.display(file)}")
    if skill.source == Skill.Source.Project then
      val canonicalRoot = PlatformPath.canonical(skillsRoot)
      val canonicalFile = PlatformPath.canonical(absFile)
      if PlatformPath.isLink(absEntry) || PlatformPath.isLink(absFile) ||
        !PlatformPath.within(canonicalFile, canonicalRoot)
      then
        throw SecurityException(s"Refusing to modify project skill outside .atc/skills: ${PlatformPath.display(file)}")

  /** Delete `root` and its descendants without following symlinks and checking ownership on each node. */
  private def deleteTreeSafely(root: Path): Unit =
    val canonicalRoot = PlatformPath.canonical(root)
    val ownedPaths = scala.collection.mutable.ListBuffer[Path]()
    // First pass: verify ownership and containment on every entry before deleting anything.
    Files.walkFileTree(
      root,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
          if OwnerOnlyFiles.foreignOwner(dir).nonEmpty then
            throw SecurityException(s"Refusing to delete foreign-owned directory: ${PlatformPath.display(dir)}")
          if !Files.isSymbolicLink(dir) && !PlatformPath.within(PlatformPath.canonical(dir), canonicalRoot) then
            throw SecurityException(s"Refusing to traverse outside skill directory: ${PlatformPath.display(dir)}")
          FileVisitResult.CONTINUE

        override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
          if OwnerOnlyFiles.foreignOwner(file).nonEmpty then
            throw SecurityException(s"Refusing to delete foreign-owned file: ${PlatformPath.display(file)}")
          ownedPaths += file
          FileVisitResult.CONTINUE

        override def postVisitDirectory(dir: Path, exc: IOException | Null): FileVisitResult =
          if exc != null then throw exc
          ownedPaths += dir
          FileVisitResult.CONTINUE
    )
    ownedPaths.foreach(Files.deleteIfExists)
