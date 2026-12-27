package atc.config

import atc.TextFiles
import atc.concurrent.Locks.withLock
import atc.perms.{
  ExecRequest, FileRequest, MemoryKey, MemoryPattern, MemoryRequest, NetRequest, NetworkPattern, PathPattern,
  PermissionRequest
}
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import java.nio.file.{Files, LinkOption, Path}
import java.util.concurrent.locks.ReentrantLock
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
  private val saveLock = ReentrantLock()

  private enum Outcome:
    case Add(plan: Plan)
    case AlreadyPresent(config: Path, key: String)
    case Ineligible

  /** Display `config` relative to `cwd` when inside it, otherwise with `~` shortening. */
  def displayTarget(cwd: Path, config: Path): String =
    PlatformPath.displayRelative(cwd, config)

  /** The plan for saving `request` in the project `cwd` belongs to (creating `.atc/config.json`
    * in `cwd` when there is none), or `None` when it cannot be saved there or would add
    * nothing. `globalDir` is `~/.atc`. Never throws on an unreadable or malformed existing
    * config so the normal permission prompt still opens. */
  def plan(cwd: Path, request: PermissionRequest, globalDir: Path = Config.globalDir): Option[Plan] =
    try
      ConfigEdits.projectTargetRoot(cwd, globalDir).flatMap: root =>
        val config = Config.projectPath(root)
        if ConfigEdits.checkWritableProjectConfig(root).isLeft then None
        else
          val existing =
            if Files.exists(config, LinkOption.NOFOLLOW_LINKS) then
              ConfigLayer.parse(ConfigLayer.readText(config), config.toString)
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
    saveLock.withLock:
      val root = ConfigEdits.projectTargetRoot(cwd, globalDir).getOrElse(
        throw IllegalStateException("this grant cannot be saved to the project config")
      )
      ConfigEdits.checkWritableProjectConfig(root).left.foreach(reason => throw IllegalArgumentException(reason))
      val config = Config.projectPath(root)
      val atc = config.getParent.nn
      val existed = Files.exists(config, LinkOption.NOFOLLOW_LINKS)
      val atcExisted = Files.exists(atc, LinkOption.NOFOLLOW_LINKS)
      val originalBytes = Option.when(existed):
        val bytes =
          scala.util.Using.resource(Files.newInputStream(config).nn)(_.readNBytes(ConfigLayer.MaxConfigBytes + 1).nn)
        if bytes.length > ConfigLayer.MaxConfigBytes then
          throw IllegalArgumentException(s"Cannot read config $config: exceeds size limit")
        bytes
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
          trustNotice("already in", shown, trusted, key)
        case Outcome.Add(p) =>
          val updatedText = ObjectText.withAppended(
            beforeText.getOrElse("{\n}\n"),
            p.key,
            p.entries,
            after = afterFor(p.key),
            where = config.toString,
          )
          val afterObj = validateUpdatedConfig(updatedText, config, root)
          ConfigEdits.writeProjectConfig(root, existed, atcExisted, originalBytes, TextFiles.strictUtf8(updatedText)):
            if trusted && p.key != "files" && p.key != "memory" then ProjectTrust.trust(root, afterObj, keys, globalDir)
          trustNotice("saved to", shown, trusted, p.key)

  private def validateUpdatedConfig(updatedText: String, config: Path, root: Path): ujson.Obj =
    val afterObj = ConfigLayer.parse(updatedText, config.toString)
    val afterConfig = ConfigLayer.settings(afterObj, config.toString)
    afterConfig.files.foreach(rule => ConfigValidation.validateRule(LayeredRule(rule, Some(root))))
    afterConfig.memory.foreach(rule =>
      ConfigValidation.validateMemoryRule(LayeredMemoryRule(rule, projectOnly = true))
    )
    afterObj

  private def trustNotice(verb: String, shown: String, trusted: Boolean, key: String): String =
    if trusted || key == "files" || key == "memory" then s"$verb $shown"
    else s"$verb $shown; its commands and hosts apply in later sessions once you trust the project"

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
    def networkPatterns(values: List[String]): Outcome =
      val parsed =
        try values.map(_.trim).filter(_.nonEmpty).map(NetworkPattern.parse).distinctBy(_.canonical)
        catch case NonFatal(_) => Nil
      if parsed.isEmpty then Outcome.Ineligible
      else
        existing.value.get("hosts") match
          case Some(v) if v.arrOpt.isEmpty => Outcome.Ineligible
          case existingValue =>
            val listed = existingValue.flatMap(_.arrOpt).fold(Nil)(_.toList.flatMap(_.strOpt))
            val listedCanonical = listed.map(s =>
              try NetworkPattern.parse(s).canonical
              catch case NonFatal(_) => s
            ).toSet
            val added = parsed.map(_.canonical).filterNot(listedCanonical.contains)
            if added.nonEmpty then Outcome.Add(Plan(config, "hosts", added.map(ujson.Str(_))))
            else Outcome.AlreadyPresent(config, "hosts")
    request match
      case req: ExecRequest => strings("commands", req.commands)
      case req: NetRequest => networkPatterns(req.hosts)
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
          val atc = root / ".atc"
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
