package atc.skills

import atc.TextFiles
import atc.config.Config
import atc.lib.Skill as LibSkill
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import java.util.Locale
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Per-file change kind inside a skill creation/update proposal. */
enum SkillFileAction:
  case Create, Update, Delete, Unchanged

/** Semantic line kind for rendering colored content/diff previews in the approval prompt. */
enum DiffLineKind:
  case Hunk, Context, Added, Removed

final case class SkillDiffLine(kind: DiffLineKind, text: String)

/** Preview of one file to be created, updated, or deleted inside `<project>/.atc/skills/<name>/`. */
final case class SkillFilePreview(
  relativePath: String,
  action: SkillFileAction,
  addedLines: Int,
  removedLines: Int,
  lines: List[SkillDiffLine],
)

/** Complete, UI-ready preview of a validated skill proposal shown to the user before writing. */
final case class SkillWritePreview(
  name: String,
  isUpdate: Boolean,
  displayDir: String,
  disableModelInvocation: Boolean,
  reason: String,
  files: List[SkillFilePreview],
  notes: List[String],
)

/** One validated file queued to be written or deleted by [[SkillWriter.applyWrite]]. */
final case class PreparedSkillFile(
  relativePath: String,
  displayPath: String,
  target: Path,
  content: String,
  action: SkillFileAction,
  existed: Boolean,
  beforeText: Option[String],
)

/** Validated, ready-to-apply skill write carrying both the approval preview and disk targets. */
final case class PreparedSkillWrite(
  preview: SkillWritePreview,
  projectRoot: Path,
  globalDir: Path,
  skillDir: Path,
  writes: List[PreparedSkillFile],
)

/** Validates, previews (with unified diffs on update and full red diffs on companion deletion),
  * and safely writes project skills under `<project>/.atc/skills/<name>/SKILL.md` plus companion
  * files. Never follows symbolic links or writes into the global `~/.atc` directory. */
object SkillWriter:
  private val MaxReasonChars = 300
  private val DiffContextLines = 2
  private val MaxLcsCells = 250_000L

  /** Render `SKILL.md` with properly quoted YAML frontmatter and normalized LF newlines. */
  def renderSkillMarkdown(
    name: String,
    description: String,
    instructions: String,
    disableModelInvocation: Boolean = false,
  ): String =
    val cleanDesc = description.replaceAll("\\s+", " ").trim
    val normalizedBody = normalizeText(instructions).trim
    val disableLine = if disableModelInvocation then "\ndisable-model-invocation: true" else ""
    s"---\nname: $name\ndescription: ${yamlQuote(cleanDesc)}$disableLine\n---\n\n$normalizedBody\n"

  /** Validate `skill`, inspect any existing skill on disk, and build a preview + write plan
    * without modifying the filesystem. Throws `IllegalArgumentException` on invalid inputs and
    * `SecurityException` on policy/symlink/global-directory violations. */
  def prepare(
    projectRoot: Path,
    globalDir: Path,
    reservedNames: Set[String],
    skill: LibSkill,
    reason: String = "",
  ): PreparedSkillWrite =
    val name = skill.name.trim.toLowerCase(Locale.ROOT).stripPrefix("/")
    if !Skills.NameRe.matches(name) then
      throw IllegalArgumentException(
        s"Invalid skill name '${skill.name}': must be 1-48 lowercase letters, digits, '-' or '_', starting with a letter or digit."
      )
    val reserved = reservedNames.map(n => n.trim.toLowerCase(Locale.ROOT).stripPrefix("/"))
    if reserved.contains(name) then
      throw IllegalArgumentException(
        s"Skill name '$name' is reserved by a built-in slash command and cannot be shadowed."
      )

    if !Files.exists(projectRoot) || !Files.isDirectory(projectRoot) then
      throw IllegalArgumentException(s"Project directory does not exist: ${PlatformPath.display(projectRoot)}")

    val canonicalProject = PlatformPath.canonical(projectRoot)
    val projectAtc = canonicalProject.resolve(".atc").nn
    val projectSkillsDir = projectAtc.resolve("skills").nn
    val globalSkillsDir = globalDir.resolve("skills").nn
    if Config.samePath(projectAtc, globalDir) || Config.samePath(projectSkillsDir, globalSkillsDir) then
      throw SecurityException(
        "Refusing to write a project skill inside the global ~/.atc directory; open a project directory instead."
      )

    validateDescription(skill.description)
    validateInstructions(skill.instructions)

    val skillDir = projectSkillsDir.resolve(name).nn
    val skillFile = skillDir.resolve(Skills.SkillFileName).nn
    val skillMarkdown = renderSkillMarkdown(name, skill.description, skill.instructions, skill.disableModelInvocation)
    checkByteLimit(Skills.SkillFileName, skillMarkdown)

    val normalizedCompanions = validateCompanionFiles(skill.files)

    // Verify existing directory chain and targets are safe (no symlinks, foreign owners, or escapes).
    verifyDirectoryChain(canonicalProject, List(projectAtc, projectSkillsDir, skillDir))

    val skillTargetPrepared =
      verifyTargetFile(canonicalProject, skillDir, skillFile, Skills.SkillFileName)
      val existed = Files.exists(skillFile, LinkOption.NOFOLLOW_LINKS)
      val beforeText = if existed then Some(readExistingUtf8(skillFile, Skills.SkillFileName)) else None
      val action = beforeText match
        case None => SkillFileAction.Create
        case Some(old) if old == skillMarkdown => SkillFileAction.Unchanged
        case Some(_) => SkillFileAction.Update
      PreparedSkillFile(
        Skills.SkillFileName,
        s".atc/skills/$name/${Skills.SkillFileName}",
        skillFile,
        skillMarkdown,
        action,
        existed,
        beforeText,
      )

    val companionTargetsPrepared = normalizedCompanions.map: (relPath, rawContent, normalizedContent) =>
      val target = skillDir.resolve(relPath).nn
      verifyTargetFile(canonicalProject, skillDir, target, relPath)
      val existed = Files.exists(target, LinkOption.NOFOLLOW_LINKS)
      val beforeText = if existed then Some(readExistingUtf8(target, relPath)) else None
      // Preserve untouched files byte-for-byte (including CRLF) when the caller passed back what readSkill returned.
      val (action, finalContent) = beforeText match
        case None => (SkillFileAction.Create, normalizedContent)
        case Some(old) if old == rawContent || old == normalizedContent => (SkillFileAction.Unchanged, old)
        case Some(_) => (SkillFileAction.Update, normalizedContent)
      PreparedSkillFile(relPath, s".atc/skills/$name/$relPath", target, finalContent, action, existed, beforeText)

    // Detect existing text companion files omitted from `skill.files` so removals are shown explicitly in red.
    val proposedPaths = normalizedCompanions.map(_._1).toSet
    val deletedTargetsPrepared =
      if !Files.isDirectory(skillDir, LinkOption.NOFOLLOW_LINKS) then Nil
      else
        val existingText = Skills.readTextResources(skillDir, Skill.Source.Project)
        existingText.toList
          .filterNot((relPath, _) => proposedPaths.contains(relPath))
          .sortBy(_._1)
          .map: (relPath, oldContent) =>
            val target = skillDir.resolve(relPath).nn
            verifyTargetFile(canonicalProject, skillDir, target, relPath)
            PreparedSkillFile(
              relPath,
              s".atc/skills/$name/$relPath",
              target,
              "",
              SkillFileAction.Delete,
              existed = true,
              beforeText = Some(oldContent),
            )

    val preparedFiles = (skillTargetPrepared :: companionTargetsPrepared) ++ deletedTargetsPrepared
    if preparedFiles.forall(_.action == SkillFileAction.Unchanged) then
      throw IllegalArgumentException(s"Project skill '$name' already has identical content; no changes to write.")

    val isUpdate = Files.exists(skillFile, LinkOption.NOFOLLOW_LINKS)
    val filePreviews = preparedFiles.map: file =>
      file.action match
        case SkillFileAction.Create =>
          val lines = TextFiles.splitLines(file.content).lines.map(SkillDiffLine(DiffLineKind.Added, _))
          SkillFilePreview(file.relativePath, SkillFileAction.Create, lines.size, 0, lines)
        case SkillFileAction.Update =>
          val (added, removed, lines) = diffLines(file.beforeText.getOrElse(""), file.content)
          SkillFilePreview(file.relativePath, SkillFileAction.Update, added, removed, lines)
        case SkillFileAction.Delete =>
          val lines =
            TextFiles.splitLines(file.beforeText.getOrElse("")).lines.map(SkillDiffLine(DiffLineKind.Removed, _))
          SkillFilePreview(file.relativePath, SkillFileAction.Delete, 0, lines.size, lines)
        case SkillFileAction.Unchanged =>
          SkillFilePreview(file.relativePath, SkillFileAction.Unchanged, 0, 0, Nil)

    val notes = buildNotes(
      name = name,
      isUpdate = isUpdate,
      disableModelInvocation = skill.disableModelInvocation,
      projectSkillsDir = projectSkillsDir,
      globalSkillsDir = globalSkillsDir,
      deletedPaths = deletedTargetsPrepared.map(_.relativePath),
    )
    val cleanReason = reason.replaceAll("\\s+", " ").trim.take(MaxReasonChars)
    val preview = SkillWritePreview(
      name = name,
      isUpdate = isUpdate,
      displayDir = s".atc/skills/$name/",
      disableModelInvocation = skill.disableModelInvocation,
      reason = cleanReason,
      files = filePreviews,
      notes = notes,
    )
    PreparedSkillWrite(preview, canonicalProject, globalDir, skillDir, preparedFiles)

  /** Apply a prepared, user-approved skill write. Re-checks every directory component and target
    * against symlinks, foreign owners, and path escapes immediately before writing or deleting
    * (TOCTOU defense). Returns the subset of files actually created, updated, or deleted. */
  def applyWrite(prepared: PreparedSkillWrite): List[PreparedSkillFile] =
    val projectAtc = prepared.projectRoot.resolve(".atc").nn
    val projectSkillsDir = projectAtc.resolve("skills").nn
    val globalSkillsDir = prepared.globalDir.resolve("skills").nn
    if Config.samePath(projectAtc, prepared.globalDir) || Config.samePath(projectSkillsDir, globalSkillsDir) then
      throw SecurityException("Refusing to write a project skill inside the global ~/.atc directory.")

    val changed = prepared.writes.filterNot(_.action == SkillFileAction.Unchanged)
    if changed.isEmpty then Nil
    else
      verifyDirectoryChain(prepared.projectRoot, List(projectAtc, projectSkillsDir, prepared.skillDir))
      changed.foreach(file => verifyTargetFile(prepared.projectRoot, prepared.skillDir, file.target, file.relativePath))

      val (toDelete, toWrite) = changed.partition(_.action == SkillFileAction.Delete)
      if toWrite.nonEmpty then
        ensureDirectoryChain(prepared.projectRoot, List(projectAtc, projectSkillsDir, prepared.skillDir))
        toWrite.foreach: file =>
          val parents = intermediateDirs(prepared.skillDir, file.target)
          ensureDirectoryChain(prepared.projectRoot, parents)
          verifyTargetFile(prepared.projectRoot, prepared.skillDir, file.target, file.relativePath)
          Files.writeString(
            file.target,
            file.content,
            UTF_8,
            StandardOpenOption.CREATE,
            StandardOpenOption.TRUNCATE_EXISTING,
            StandardOpenOption.WRITE,
            LinkOption.NOFOLLOW_LINKS,
          )

      toDelete.foreach: file =>
        verifyTargetFile(prepared.projectRoot, prepared.skillDir, file.target, file.relativePath)
        Files.deleteIfExists(file.target)
        pruneEmptyParents(prepared.skillDir, file.target)

      changed

  private def pruneEmptyParents(skillDir: Path, deletedFile: Path): Unit =
    val canonicalSkillDir = PlatformPath.canonical(skillDir)
    var cur = deletedFile.getParent
    var continue = true
    while continue && cur != null do
      val parent = cur.nn
      if PlatformPath.isLink(parent) || !Files.isDirectory(parent, LinkOption.NOFOLLOW_LINKS) then continue = false
      else
        val canonicalParent = PlatformPath.canonical(parent)
        if canonicalParent == canonicalSkillDir || !PlatformPath.within(canonicalParent, canonicalSkillDir) then
          continue = false
        else
          val empty =
            try Using.resource(Files.list(parent).nn)(_.findFirst().nn.isEmpty)
            catch case NonFatal(_) => false
          if empty then
            Files.deleteIfExists(parent)
            cur = parent.getParent
          else continue = false

  private def validateDescription(description: String): Unit =
    if description.contains('\u0000') then
      throw IllegalArgumentException("Skill description must not contain NUL characters.")
    val cleaned = description.replaceAll("\\s+", " ").trim
    if cleaned.isEmpty then
      throw IllegalArgumentException("Skill description must not be empty.")
    if cleaned.length > Skills.MaxDescriptionChars then
      throw IllegalArgumentException(
        s"Skill description exceeds ${Skills.MaxDescriptionChars} characters (got ${cleaned.length}); keep it concise."
      )

  private def validateInstructions(instructions: String): Unit =
    if instructions.contains('\u0000') then
      throw IllegalArgumentException("Skill instructions must not contain NUL characters.")
    if normalizeText(instructions).trim.isEmpty then
      throw IllegalArgumentException("Skill instructions must not be empty.")

  private def validateCompanionFiles(files: Map[String, String]): List[(String, String, String)] =
    if files.size > Skills.MaxResourceFiles then
      throw IllegalArgumentException(
        s"Too many companion files (${files.size}); at most ${Skills.MaxResourceFiles} are allowed per skill."
      )
    val seenLower = mutable.HashMap[String, String]()
    val normalized = files.toList.map: (rawPath, rawContent) =>
      val rel = normalizeCompanionPath(rawPath)
      val lower = rel.toLowerCase(Locale.ROOT)
      seenLower.get(lower).foreach: existing =>
        throw IllegalArgumentException(
          s"Duplicate companion file path '$rawPath' collides with '$existing'."
        )
      seenLower.update(lower, rawPath)
      if rawContent.contains('\u0000') then
        throw IllegalArgumentException(s"Companion file '$rel' must not contain NUL characters (text files only).")
      val content = normalizeText(rawContent)
      checkByteLimit(rel, content)
      (rel, rawContent, content)
    normalized.sortBy(_._1)

  private def normalizeCompanionPath(rawPath: String): String =
    val cleaned = rawPath.trim.replace('\\', '/')
    if cleaned.isEmpty || cleaned.contains('\u0000') || cleaned.startsWith("/") || cleaned.endsWith("/") then
      throw IllegalArgumentException(
        s"Invalid companion file path '$rawPath' (must be a relative file path inside the skill folder)."
      )
    val parsed =
      try Path.of(cleaned).nn.normalize.nn
      catch case NonFatal(_) => throw IllegalArgumentException(s"Invalid companion file path '$rawPath'.")
    val parts = parsed.iterator().nn.asScala.map(_.toString).toList
    val invalidPart = parsed.isAbsolute || parts.isEmpty ||
      parts.exists(p => p.isEmpty || p == "." || p == ".." || p.startsWith("."))
    if invalidPart then
      throw IllegalArgumentException(
        s"Invalid companion file path '$rawPath' (must stay inside the skill folder with no hidden or '..' segments)."
      )
    if parts.size > Skills.MaxResourceDepth then
      throw IllegalArgumentException(
        s"Companion file path '$rawPath' exceeds the maximum nesting depth of ${Skills.MaxResourceDepth}."
      )
    val portable = parts.mkString("/")
    if portable.equalsIgnoreCase(Skills.SkillFileName) then
      throw IllegalArgumentException(
        s"Companion files cannot include '${Skills.SkillFileName}'; pass the main prompt as `instructions`."
      )
    portable

  private def checkByteLimit(label: String, content: String): Unit =
    val bytes = content.getBytes(UTF_8).length
    if bytes > Skills.MaxFileBytes then
      throw IllegalArgumentException(
        s"Skill file '$label' exceeds the ${Skills.MaxFileBytes / 1024} KiB size limit ($bytes bytes)."
      )

  private def verifyDirectoryChain(canonicalProject: Path, dirs: List[Path]): Unit =
    dirs.foreach: dir =>
      checkSafeComponent(canonicalProject, dir, expectDirectory = true)

  private def ensureDirectoryChain(canonicalProject: Path, dirs: List[Path]): Unit =
    dirs.foreach: dir =>
      checkSafeComponent(canonicalProject, dir, expectDirectory = true)
      if !Files.exists(dir, LinkOption.NOFOLLOW_LINKS) then Files.createDirectory(dir)
      checkSafeComponent(canonicalProject, dir, expectDirectory = true)

  private def verifyTargetFile(canonicalProject: Path, skillDir: Path, target: Path, label: String): Unit =
    val parents = intermediateDirs(skillDir, target)
    parents.foreach(dir => checkSafeComponent(canonicalProject, dir, expectDirectory = true))
    checkSafeComponent(canonicalProject, target, expectDirectory = false)
    val canonicalTarget = PlatformPath.canonical(target)
    if !PlatformPath.within(canonicalTarget, canonicalProject) then
      throw SecurityException(s"Refusing to write skill file '$label' outside the project directory.")

  private def checkSafeComponent(canonicalProject: Path, path: Path, expectDirectory: Boolean): Unit =
    if PlatformPath.isLink(path) then
      throw SecurityException(
        s"Refusing to write project skill through symbolic link: ${PlatformPath.display(path)}"
      )
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      if OwnerOnlyFiles.foreignOwner(path).nonEmpty then
        throw SecurityException(
          s"Refusing to write project skill under path owned by another user: ${PlatformPath.display(path)}"
        )
      if expectDirectory && !Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then
        throw IllegalArgumentException(
          s"Expected directory at ${PlatformPath.display(path)}, but a file already exists there."
        )
      if !expectDirectory && !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then
        throw IllegalArgumentException(
          s"Expected regular file at ${PlatformPath.display(path)}, but a directory or special file already exists there."
        )
      val canonical = PlatformPath.canonical(path)
      if !PlatformPath.within(canonical, canonicalProject) then
        throw SecurityException(s"Path escapes project directory: ${PlatformPath.display(path)}")

  private def intermediateDirs(skillDir: Path, target: Path): List[Path] =
    val rel = skillDir.relativize(target).nn
    val count = rel.getNameCount
    if count <= 1 then Nil
    else
      val acc = List.newBuilder[Path]
      var cur = skillDir
      var i = 0
      while i < count - 1 do
        cur = cur.resolve(rel.getName(i).nn).nn
        acc += cur
        i += 1
      acc.result()

  private def readExistingUtf8(target: Path, label: String): String =
    val bytes = Using.resource(Files.newInputStream(target).nn)(_.readNBytes(Skills.MaxFileBytes + 1).nn)
    if bytes.length > Skills.MaxFileBytes then
      throw IllegalArgumentException(
        s"Existing skill file '$label' exceeds the ${Skills.MaxFileBytes / 1024} KiB size limit and cannot be overwritten safely."
      )
    val decoded = TextFiles.decodeStrictUtf8(bytes).getOrElse:
      throw IllegalArgumentException(
        s"Existing skill file '$label' is not valid UTF-8 and cannot be overwritten safely."
      )
    val raw = TextFiles.stripBom(decoded)
    if raw.contains('\u0000') then
      throw IllegalArgumentException(s"Existing skill file '$label' appears to be binary and cannot be overwritten.")
    raw

  private def buildNotes(
    name: String,
    isUpdate: Boolean,
    disableModelInvocation: Boolean,
    projectSkillsDir: Path,
    globalSkillsDir: Path,
    deletedPaths: List[String],
  ): List[String] =
    val notes = List.newBuilder[String]
    if disableModelInvocation then
      notes += s"manual /$name only (disable-model-invocation: true); hidden from the agent catalog"
    else if !isUpdate then
      notes += s"saved under .atc/skills/; future sessions in this project will see /$name in the skill catalog"
    val hasGlobal =
      Files.exists(globalSkillsDir.resolve(name).nn.resolve(Skills.SkillFileName)) ||
        Files.exists(globalSkillsDir.resolve(s"$name.md"))
    if hasGlobal then
      notes += s"a global skill /$name in ~/.atc/skills currently takes precedence over this project skill"
    if Files.exists(projectSkillsDir.resolve(s"$name.md"), LinkOption.NOFOLLOW_LINKS) then
      notes += s".atc/skills/$name/SKILL.md takes precedence over existing .atc/skills/$name.md"
    if deletedPaths.nonEmpty then
      val shown = deletedPaths.take(4).mkString(", ")
      val more = if deletedPaths.size > 4 then s" (+${deletedPaths.size - 4} more)" else ""
      notes += s"updating this skill will delete companion file(s): $shown$more"
    notes.result()

  private def normalizeText(text: String): String =
    val stripped = TextFiles.stripBom(text)
    stripped.replace("\r\n", "\n").replace('\r', '\n')

  private[skills] def yamlQuote(value: String): String =
    val escaped = value
      .replace("\\", "\\\\")
      .replace("\"", "\\\"")
      .replace("\n", "\\n")
      .replace("\r", "\\r")
      .replace("\t", "\\t")
    s"\"$escaped\""

  /** Compute a clean unified diff (with context hunks) between `oldText` and `newText`.
    * Uses an exact LCS line diff for normal-sized skill files and falls back to a
    * prefix/suffix diff if the DP table would exceed [[MaxLcsCells]]. */
  private[skills] def diffLines(oldText: String, newText: String): (Int, Int, List[SkillDiffLine]) =
    val a = TextFiles.splitLines(oldText).lines.toVector
    val b = TextFiles.splitLines(newText).lines.toVector
    val minLen = math.min(a.size, b.size)
    var prefix = 0
    while prefix < minLen && a(prefix) == b(prefix) do prefix += 1
    var suffix = 0
    while suffix < minLen - prefix && a(a.size - 1 - suffix) == b(b.size - 1 - suffix) do suffix += 1

    val aMid = a.slice(prefix, a.size - suffix)
    val bMid = b.slice(prefix, b.size - suffix)
    if aMid.isEmpty && bMid.isEmpty then
      (0, 0, List(SkillDiffLine(DiffLineKind.Hunk, "@@ line endings or final newline changed @@")))
    else
      val edits: Vector[(Char, String)] =
        val midEdits =
          if aMid.size.toLong * bMid.size.toLong <= MaxLcsCells then lcsEdits(aMid, bMid)
          else aMid.map('-' -> _) ++ bMid.map('+' -> _)
        a.take(prefix).map('=' -> _) ++ midEdits ++ a.takeRight(suffix).map('=' -> _)

      val added = edits.count(_._1 == '+')
      val removed = edits.count(_._1 == '-')
      val hunks = buildUnifiedHunks(edits, DiffContextLines)
      (added, removed, hunks)

  private def lcsEdits(a: Vector[String], b: Vector[String]): Vector[(Char, String)] =
    val m = a.size
    val n = b.size
    val dp = Array.tabulate(m + 1)(_ => new Array[Int](n + 1))
    var i = m - 1
    while i >= 0 do
      var j = n - 1
      while j >= 0 do
        dp(i)(j) =
          if a(i) == b(j) then dp(i + 1)(j + 1) + 1
          else math.max(dp(i + 1)(j), dp(i)(j + 1))
        j -= 1
      i -= 1
    val out = Vector.newBuilder[(Char, String)]
    var ai = 0
    var bi = 0
    while ai < m || bi < n do
      if ai < m && bi < n && a(ai) == b(bi) then
        out += ('=' -> a(ai))
        ai += 1
        bi += 1
      else if ai < m && (bi == n || dp(ai + 1)(bi) >= dp(ai)(bi + 1)) then
        out += ('-' -> a(ai))
        ai += 1
      else
        out += ('+' -> b(bi))
        bi += 1
    out.result()

  private def buildUnifiedHunks(edits: Vector[(Char, String)], context: Int): List[SkillDiffLine] =
    // Track 1-based (oldLine, newLine) at each edit index so hunk headers are exact.
    val oldPos = new Array[Int](edits.size + 1)
    val newPos = new Array[Int](edits.size + 1)
    var ol = 1
    var nl = 1
    var k = 0
    while k < edits.size do
      oldPos(k) = ol
      newPos(k) = nl
      edits(k)._1 match
        case '=' => ol += 1; nl += 1
        case '-' => ol += 1
        case '+' => nl += 1
      k += 1
    oldPos(edits.size) = ol
    newPos(edits.size) = nl

    val changedIndices = edits.indices.filter(idx => edits(idx)._1 != '=')
    if changedIndices.isEmpty then Nil
    else
      // Merge overlapping or adjacent context windows into contiguous hunks.
      val ranges = mutable.ListBuffer[(Int, Int)]()
      changedIndices.foreach: idx =>
        val start = math.max(0, idx - context)
        val end = math.min(edits.size - 1, idx + context)
        if ranges.nonEmpty && start <= ranges.last._2 + 1 then
          val (prevStart, prevEnd) = ranges.last
          ranges.update(ranges.size - 1, (prevStart, math.max(prevEnd, end)))
        else ranges += (start -> end)

      val out = List.newBuilder[SkillDiffLine]
      ranges.foreach: (start, end) =>
        val slice = edits.slice(start, end + 1)
        val oldCount = slice.count(e => e._1 == '=' || e._1 == '-')
        val newCount = slice.count(e => e._1 == '=' || e._1 == '+')
        val oldStart = if oldCount == 0 then math.max(0, oldPos(start) - 1) else oldPos(start)
        val newStart = if newCount == 0 then math.max(0, newPos(start) - 1) else newPos(start)
        out += SkillDiffLine(DiffLineKind.Hunk, s"@@ -$oldStart,$oldCount +$newStart,$newCount @@")
        slice.foreach: (op, line) =>
          op match
            case '=' => out += SkillDiffLine(DiffLineKind.Context, line)
            case '-' => out += SkillDiffLine(DiffLineKind.Removed, line)
            case '+' => out += SkillDiffLine(DiffLineKind.Added, line)
      out.result()
