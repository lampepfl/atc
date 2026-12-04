package atc.config

import atc.TextFiles
import atc.perms.{
  ExecRequest, FileRequest, MemoryKey, MemoryPattern, MemoryRequest, NetRequest, PathPattern, PermissionRequest
}
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import scala.util.control.NonFatal

/** "Always allow in this project": the grant of an approved request, saved to the project
  * config so that later sessions have it. Commands and hosts join the config's lists. A
  * file grant becomes a `./`-anchored rule, which a project config may only make for its
  * own folder, so paths outside it or inside `.atc` cannot be saved; nor can paths capped
  * lower by a configured rule (where the saved rule would grant nothing), paths with glob
  * or control characters, or paths a symlinked/foreign `.atc` would redirect. */
object ProjectRules:
  /** Where saving `request` would write and what it would add: a top-level list and its new entries. */
  final case class Plan(config: Path, key: String, entries: List[ujson.Value])

  private val GlobChars = "*?[]{}\\"
  private val saveLock = Object()

  private enum Outcome:
    case Add(plan: Plan)
    case AlreadyPresent(config: Path, key: String)
    case Ineligible

  /** Display `config` relative to `cwd` when inside it, otherwise with `~` shortening. */
  def displayTarget(cwd: Path, config: Path): String =
    val here = PlatformPath.canonical(cwd)
    if PlatformPath.within(config, here) && config.getNameCount > here.getNameCount then
      PlatformPath.portable(config.subpath(here.getNameCount, config.getNameCount).nn)
    else PlatformPath.display(config)

  /** The plan for saving `request` in the project `cwd` belongs to (creating `.atc/config.json`
    * in `cwd` when there is none), or `None` when it cannot be saved there or would add
    * nothing. `globalDir` is `~/.atc`. Never throws on an unreadable or malformed existing
    * config so the normal permission prompt still opens. */
  def plan(cwd: Path, request: PermissionRequest, globalDir: Path = Config.globalDir): Option[Plan] =
    try
      targetRoot(cwd, globalDir).flatMap: root =>
        val config = Config.projectPath(root)
        if checkWritableTarget(root).isLeft then None
        else
          val existing =
            if Files.exists(config, LinkOption.NOFOLLOW_LINKS) then
              ConfigLayer.parse(Files.readString(config).nn, config.toString)
            else ujson.Obj()
          evaluate(root, config, existing, request) match
            case Outcome.Add(p) => Some(p)
            case _ => None
    catch case NonFatal(_) => None

  /** Save `request`'s grant to the project config, creating the config if needed, and return
    * a note for the user. Validates the resulting config before writing, refuses symlinks and
    * foreign-owned `.atc` directories, and rolls back on failure. A project whose commands
    * and hosts were trusted stays trusted with the addition; an untrusted one stays untrusted. */
  def save(cwd: Path, request: PermissionRequest, globalDir: Path = Config.globalDir): String =
    saveLock.synchronized:
      val root = targetRoot(cwd, globalDir).getOrElse(
        throw IllegalStateException("this grant cannot be saved to the project config")
      )
      checkWritableTarget(root).left.foreach(reason => throw IllegalArgumentException(reason))
      val config = Config.projectPath(root)
      val atc = config.getParent.nn
      val existed = Files.exists(config, LinkOption.NOFOLLOW_LINKS)
      val atcExisted = Files.exists(atc, LinkOption.NOFOLLOW_LINKS)
      val originalBytes = Option.when(existed)(Files.readAllBytes(config).nn)
      val beforeText = originalBytes.map: bytes =>
        TextFiles.decodeStrictUtf8(bytes).getOrElse(
          throw IllegalArgumentException(s"Cannot read config $config: invalid UTF-8")
        )
      val beforeObj = beforeText.fold(ujson.Obj())(ConfigLayer.parse(_, config.toString))
      val keys = ProjectTrust.readKeys(root, globalDir)
      val trusted = ProjectTrust.pending(root, beforeObj, keys, globalDir).isEmpty
      val shown = PlatformPath.display(config)
      evaluate(root, config, beforeObj, request) match
        case Outcome.Ineligible =>
          throw IllegalStateException("this grant cannot be saved to the project config")
        case Outcome.AlreadyPresent(_, key) =>
          if trusted || key == "files" || key == "memory" then s"already in $shown"
          else s"already in $shown; its commands and hosts apply in later sessions once you trust the project"
        case Outcome.Add(p) =>
          val updatedText = ObjectText.withAppended(
            beforeText.getOrElse("{\n}\n"),
            p.key,
            p.entries,
            after = afterFor(p.key),
            where = config.toString,
          )
          // Validate schema, types and file/memory rules in memory before touching disk.
          val afterObj = ConfigLayer.parse(updatedText, config.toString)
          val afterConfig = ConfigLayer.settings(afterObj, config.toString)
          afterConfig.files.foreach(rule => ConfigValidation.validateRule(LayeredRule(rule, Some(root))))
          afterConfig.memory.foreach(rule =>
            ConfigValidation.validateMemoryRule(LayeredMemoryRule(rule, projectOnly = true))
          )
          val updatedBytes = TextFiles.strictUtf8(updatedText)
          var createdAtc = false
          var createdConfig = false
          var wroteConfig = false
          try
            checkWritableTarget(root).left.foreach(reason => throw IllegalArgumentException(reason))
            if !existed then
              if !atcExisted then
                Files.createDirectory(atc)
                createdAtc = true
              checkWritableTarget(root).left.foreach(reason => throw IllegalArgumentException(reason))
              Files.write(
                config,
                updatedBytes,
                StandardOpenOption.CREATE_NEW,
                StandardOpenOption.WRITE,
                LinkOption.NOFOLLOW_LINKS,
              )
              createdConfig = true
            else
              OwnerOnlyFiles.replace(config, updatedBytes, keepPermissions = true)
              wroteConfig = true
            if trusted && p.key != "files" && p.key != "memory" then ProjectTrust.trust(root, afterObj, keys, globalDir)
          catch
            case NonFatal(e) =>
              def restoring(step: => Unit): Unit =
                try step
                catch case NonFatal(failure) => e.addSuppressed(failure)
              if wroteConfig then
                originalBytes.foreach: bytes =>
                  restoring:
                    if !PlatformPath.isLink(atc) && !PlatformPath.isLink(config) then
                      OwnerOnlyFiles.replace(config, bytes, keepPermissions = true)
              else
                if createdConfig then restoring(Files.deleteIfExists(config))
                if createdAtc then restoring(Files.deleteIfExists(atc))
              throw e
          if trusted || p.key == "files" || p.key == "memory" then s"saved to $shown"
          else s"saved to $shown; its commands and hosts apply in later sessions once you trust the project"

  /** Resolve the project root for saving grants: prefers an enclosing project config distinct
    * from `globalDir`, falling back to `cwd`. Returns `None` in the home directory (whose
    * `.atc` is the global config) and anywhere inside `globalDir`. */
  private def targetRoot(cwd: Path, globalDir: Path): Option[Path] =
    val candidate = Config.projectRoot(cwd)
      .filterNot(r => Config.samePath(r.resolve(".atc").nn, globalDir))
      .getOrElse(cwd)
    val root = PlatformPath.canonical(candidate)
    val atc = root.resolve(".atc").nn
    val config = Config.projectPath(root)
    val canonicalGlobal = PlatformPath.canonical(globalDir)
    val isGlobal =
      Config.samePath(atc, globalDir) ||
        Config.samePath(config, globalDir.resolve("config.json").nn) ||
        PlatformPath.within(root, canonicalGlobal)
    Option.when(!isGlobal)(root)

  /** Refuse symlinked, special, mis-typed, or foreign-owned `.atc` / `.atc/config.json`. */
  private def checkWritableTarget(root: Path): Either[String, Unit] =
    val atc = root.resolve(".atc").nn
    val config = Config.projectPath(root)
    if PlatformPath.isLink(atc) then Left(s"$atc is a symbolic link; atc does not write a project config through it")
    else if PlatformPath.isLink(config) then
      Left(s"$config is a symbolic link; atc does not write a project config through it")
    else if Files.exists(atc, LinkOption.NOFOLLOW_LINKS) && !Files.isDirectory(atc, LinkOption.NOFOLLOW_LINKS) then
      Left(s"$atc is not a directory")
    else if Files.exists(config, LinkOption.NOFOLLOW_LINKS) && !Files.isRegularFile(config, LinkOption.NOFOLLOW_LINKS)
    then Left(s"$config is not a regular file")
    else if OwnerOnlyFiles.foreignOwner(atc).isDefined then
      Left(s"$atc belongs to another user; atc does not write there")
    else if OwnerOnlyFiles.foreignOwner(config).isDefined then
      Left(s"$config belongs to another user; atc does not write there")
    else Right(())

  private def evaluate(root: Path, config: Path, existing: ujson.Obj, request: PermissionRequest): Outcome =
    def strings(key: String, values: List[String]): Outcome =
      val cleaned = values.map(_.trim).filter(_.nonEmpty).distinct
      if cleaned.isEmpty then Outcome.Ineligible
      else
        existing.value.get(key) match
          case Some(v) if v.arrOpt.isEmpty => Outcome.Ineligible
          case existingValue =>
            val listed = existingValue.flatMap(_.arrOpt).fold(Nil)(_.toList.flatMap(_.strOpt))
            val added = cleaned.filterNot(listed.contains)
            if added.nonEmpty then Outcome.Add(Plan(config, key, added.map(ujson.Str(_))))
            else Outcome.AlreadyPresent(config, key)
    request match
      case req: ExecRequest => strings("commands", req.commands)
      case req: NetRequest => strings("hosts", req.hosts)
      case req: MemoryRequest =>
        if existing.value.get("memory").exists(_.arrOpt.isEmpty) then Outcome.Ineligible
        else
          val ns =
            try Some(MemoryKey.normalizeNamespace(req.namespace))
            catch case NonFatal(_) => None
          ns match
            case Some(pattern) if MemoryKey.isProject(pattern) && req.ceiling >= req.access =>
              val safeLiteral =
                !pattern.exists(c => GlobChars.contains(c) || c.isControl) &&
                  (try MemoryPattern(pattern).matches(pattern)
                  catch case NonFatal(_) => false)
              if !safeLiteral then Outcome.Ineligible
              else
                val already = existing.value.get("memory").flatMap(_.arrOpt).exists: items =>
                  items.exists: item =>
                    item.objOpt.exists: obj =>
                      obj.get("pattern").contains(ujson.Str(pattern)) &&
                        obj.get("access").contains(ujson.Str(req.access.label))
                if already then Outcome.AlreadyPresent(config, "memory")
                else
                  Outcome.Add(Plan(
                    config,
                    "memory",
                    List(ujson.Obj("pattern" -> pattern, "access" -> req.access.label))
                  ))
            case _ => Outcome.Ineligible
      case req: FileRequest =>
        if existing.value.get("files").exists(_.arrOpt.isEmpty) then Outcome.Ineligible
        else
          val target = PlatformPath.canonical(req.path)
          val atc = root.resolve(".atc").nn
          if !PlatformPath.within(target, root) || PlatformPath.within(target, atc) || req.ceiling < req.access then
            Outcome.Ineligible
          else
            val relative =
              if target.getNameCount == root.getNameCount then ""
              else PlatformPath.portable(target.subpath(root.getNameCount, target.getNameCount).nn)
            val pattern = if relative.isEmpty then "." else s"./$relative"
            val safeLiteral =
              !relative.exists(c => GlobChars.contains(c) || c.isControl) &&
                !relative.lastOption.exists(_.isWhitespace) &&
                PlatformPath.validationError(pattern).isEmpty &&
                PlatformPath.driveRelativeValidationError(pattern).isEmpty &&
                (try PathPattern(pattern, root).matches(target)
                catch case NonFatal(_) => false)
            if !safeLiteral then Outcome.Ineligible
            else
              val already = existing.value.get("files").flatMap(_.arrOpt).exists: items =>
                items.exists: item =>
                  item.objOpt.exists: obj =>
                    obj.get("path").contains(ujson.Str(pattern)) &&
                      obj.get("access").contains(ujson.Str(req.access.label))
              if already then Outcome.AlreadyPresent(config, "files")
              else Outcome.Add(Plan(config, "files", List(ujson.Obj("path" -> pattern, "access" -> req.access.label))))

  private def afterFor(key: String): List[String] = key match
    case "files" => Nil
    case "memory" => List("files")
    case "commands" => List("memory", "files")
    case "hosts" => List("denyCommands", "commands", "memory", "files")
    case _ => List("files", "memory", "commands")
