package atc.config

import atc.{Debug, TextFiles}
import atc.concurrent.Locks.withLock
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardOpenOption}
import java.security.MessageDigest
import java.util.{HexFormat, Locale}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable
import scala.util.Using
import scala.util.control.NonFatal

/** Whether the user trusts what a project's configuration adds beyond its own files: the
  * commands, hosts, and child environment override pre-approvals its `.atc/config.json`
  * defines, the classified model it names, the provider web search it turns on and the
  * bindings of its `.atc/keys.properties`. A cloned repository can ship both files, so
  * [[Config.load]] leaves these out until the user has trusted them. Trust is a fingerprint
  * of exactly these grants, kept per project in `trusted-projects.json` beside the global
  * config, so a change to them (a `git pull`, say) is put to the user again and other edits
  * are not. */
object ProjectTrust:
  val StoreFile = "trusted-projects.json"

  /** The grants of one project that need trust. `keys` are the names its key file binds. */
  final case class Grants(
    commands: List[String],
    hosts: List[String],
    classifiedModel: Option[String],
    keys: List[String],
    webSearch: Boolean,
    fingerprint: String,
    /** What the project's own providers make of the classified model's name, as
      * `provider/alias (model id)`: the name is the repository's to choose, and "local-vault"
      * may be a remote model. Empty when the name is one of the user's own models. */
    classifiedAs: List[String] = Nil,
    environment: List[atc.perms.EnvironmentRule] = Nil,
  ):
    def isEmpty: Boolean =
      commands.isEmpty && hosts.isEmpty && classifiedModel.isEmpty && keys.isEmpty && !webSearch && environment.isEmpty

    /** What the user is asked to trust, one row per kind, with every entry. */
    def describe: List[String] =
      val snap = Snapshot.from(this)
      GrantRows.flatMap:
        case GrantRow.Items(prefix, suffix, _, fromSnapshot) =>
          val items = fromSnapshot(snap)
          Option.when(items.nonEmpty)(s"$prefix${items.mkString(", ")}$suffix")
        case GrantRow.Single(prefix, fromSnapshot) =>
          fromSnapshot(snap).map(v => s"$prefix$v")
        case GrantRow.Flag(text, fromSnapshot) =>
          Option.when(fromSnapshot(snap))(text)

  /** Non-secret snapshot of previously trusted grants, persisted beside the fingerprint so
    * later changes can be shown as a compact diff. Secret key values are never recorded. */
  final case class Snapshot(
    commands: List[String] = Nil,
    hosts: List[String] = Nil,
    environment: List[String] = Nil,
    classifiedModel: Option[String] = None,
    classifiedAs: List[String] = Nil,
    keys: List[String] = Nil,
    webSearch: Boolean = false,
  )

  private[config] object Snapshot:
    def from(grants: Grants): Snapshot = Snapshot(
      commands = grants.commands.distinct,
      hosts = grants.hosts.distinct,
      environment = grants.environment.map(r => r.copy(values = r.values.distinct.sorted).describe).distinct,
      classifiedModel = grants.classifiedModel,
      classifiedAs = grants.classifiedAs,
      keys = grants.keys.distinct,
      webSearch = grants.webSearch,
    )

    def toJson(s: Snapshot): ujson.Obj =
      val obj = ujson.Obj()
      if s.commands.nonEmpty then obj("commands") = ujson.Arr.from(s.commands)
      if s.hosts.nonEmpty then obj("hosts") = ujson.Arr.from(s.hosts)
      if s.environment.nonEmpty then obj("env") = ujson.Arr.from(s.environment)
      s.classifiedModel.foreach(obj("classifiedModel") = _)
      if s.classifiedAs.nonEmpty then obj("classifiedAs") = ujson.Arr.from(s.classifiedAs)
      if s.keys.nonEmpty then obj("keys") = ujson.Arr.from(s.keys)
      if s.webSearch then obj("webSearch") = ujson.True
      obj

    def fromJson(obj: collection.Map[String, ujson.Value]): Snapshot =
      Snapshot(
        commands = jsonStrings(obj, "commands"),
        hosts = jsonStrings(obj, "hosts"),
        environment = jsonStrings(obj, "env"),
        classifiedModel = obj.get("classifiedModel").flatMap(_.strOpt),
        classifiedAs = jsonStrings(obj, "classifiedAs"),
        keys = jsonStrings(obj, "keys"),
        webSearch = obj.get("webSearch").contains(ujson.True),
      )

  /** One span of a trust diff line. */
  enum DiffPart(val text: String):
    case Plain(value: String) extends DiffPart(value)
    case Added(value: String) extends DiffPart("+ " + value)
    case Removed(value: String) extends DiffPart("- " + value)

  /** Grants of the project at `root` the user has not trusted, and whether an earlier
    * version of them was trusted (with its non-secret grant snapshot when recorded). */
  final case class Pending(
    root: Path,
    grants: Grants,
    changed: Boolean,
    previous: Option[Snapshot] = None,
  ):
    /** Structured rows for the trust prompt. First-time approvals and legacy entries without
      * a recorded snapshot return plain [[Grants.describe]] rows; subsequent changes highlight
      * additions and removals relative to [[previous]] with their source file. */
    def diff: List[List[DiffPart]] = previous match
      case None => grants.describe.map(row => List(DiffPart.Plain(row)))
      case Some(before) => diffAgainst(before)

    private def diffAgainst(before: Snapshot): List[List[DiffPart]] =
      import DiffPart.*
      val now = Snapshot.from(grants)
      val config = PlatformPath.display(Config.projectPath(root))
      val keysFile = PlatformPath.display(Config.keysPath(root))

      def grouped(
        label: String,
        beforeItems: List[String],
        currentItems: List[String],
        unchangedSuffix: String,
        changedSuffix: String,
      ): Option[List[DiffPart]] =
        val beforeSet = beforeItems.toSet
        val currentSet = currentItems.toSet
        val (unchanged, added) = currentItems.partition(beforeSet)
        val removed = beforeItems.filterNot(currentSet)
        val entries = List(
          Option.when(unchanged.nonEmpty)(Plain(unchanged.mkString(", "))),
          Option.when(added.nonEmpty)(Added(added.mkString(", "))),
          Option.when(removed.nonEmpty)(Removed(removed.mkString(", "))),
        ).flatten
        val tail = if added.nonEmpty || removed.nonEmpty then changedSuffix else unchangedSuffix
        Option.when(entries.nonEmpty):
          (Plain(label) :: entries.flatMap(entry => List(Plain(", "), entry)).drop(1)) ++
            Option.when(tail.nonEmpty)(Plain(tail))

      GrantRows.flatMap:
        case GrantRow.Items(prefix, unchangedSuffix, changedSuffix, fromSnapshot) =>
          grouped(prefix, fromSnapshot(before), fromSnapshot(now), unchangedSuffix, changedSuffix(config, keysFile))
        case GrantRow.Single(prefix, fromSnapshot) =>
          (fromSnapshot(before), fromSnapshot(now)) match
            case (None, None) => None
            case (Some(b), Some(n)) if b == n => Some(List(Plain(s"$prefix$n")))
            case (Some(b), Some(n)) =>
              Some(List(Plain(prefix), Added(n), Plain(", "), Removed(b), Plain(s" (in $config)")))
            case (None, Some(n)) => Some(List(Added(s"$prefix$n"), Plain(s" (in $config)")))
            case (Some(b), None) => Some(List(Removed(s"$prefix$b"), Plain(s" (in $config)")))
        case GrantRow.Flag(text, fromSnapshot) =>
          (fromSnapshot(before), fromSnapshot(now)) match
            case (false, false) => None
            case (true, true) => Some(List(Plain(text)))
            case (false, true) => Some(List(Added(text), Plain(s" (in $config)")))
            case (true, false) => Some(List(Removed(text), Plain(s" (in $config)")))

  /** Presentation-neutral summary for a project-trust prompt, shared by terminal and IDE UIs. */
  final case class PromptSummary(
    what: String,
    file: Path,
    changed: Boolean,
    rows: List[List[DiffPart]],
    notes: List[String],
  )

  /** Build the prompt header target, diff rows, and all applicable explanatory notes for `pending`. */
  def promptSummary(pending: Pending): PromptSummary =
    val (what, file) =
      if Files.isRegularFile(Config.projectPath(pending.root)) then
        "project config" -> Config.projectPath(pending.root)
      else "project key file" -> Config.keysPath(pending.root)
    val rows = pending.diff
    val hasVisibleDiff = rows.exists(_.exists { case _: DiffPart.Plain => false; case _ => true })
    val hasHidden =
      pending.grants.keys.nonEmpty || pending.grants.classifiedModel.isDefined ||
        pending.previous.exists(p => p.keys.nonEmpty || p.classifiedModel.isDefined)
    val notes =
      if !pending.changed then Nil
      else
        List(
          Option.when(pending.previous.isEmpty)(
            "The previous approval did not record individual grants; showing all current grants."
          ),
          Option.when(pending.previous.isDefined && !hasVisibleDiff)(
            "The listed grants are unchanged; a key value or classified-model provider setting changed."
          ),
          Option.when(hasHidden && (pending.previous.isEmpty || hasVisibleDiff))(
            "Key values and classified-model provider settings are not shown and may also have changed."
          ),
        ).flatten
    PromptSummary(what, file, pending.changed, rows, notes)

  private enum GrantRow:
    case Items(
      prefix: String,
      unchangedSuffix: String,
      changedSuffix: (String, String) => String,
      fromSnapshot: Snapshot => List[String],
    )
    case Single(prefix: String, fromSnapshot: Snapshot => Option[String])
    case Flag(text: String, fromSnapshot: Snapshot => Boolean)

  private val WebSearchText = "turns on the provider's web search, which the allowed hosts do not limit"

  private val GrantRows: List[GrantRow] = List(
    GrantRow.Items("pre-approves the commands ", "", (config, _) => s" (in $config)", _.commands),
    GrantRow.Items("allows the hosts ", "", (config, _) => s" (in $config)", _.hosts),
    GrantRow.Items("pre-approves child environment overrides: ", "", (config, _) => s" (in $config)", _.environment),
    GrantRow.Single(
      "sends classified data to the model ",
      s => s.classifiedModel.map(classifiedDesc(_, s.classifiedAs)),
    ),
    GrantRow.Items("binds the keys ", " in .atc/keys.properties", (_, keysFile) => s" in $keysFile", _.keys),
    GrantRow.Flag(WebSearchText, _.webSearch),
  )

  private val JvmLocks = ConcurrentHashMap[Path, ReentrantLock]()

  private def jsonStrings(obj: collection.Map[String, ujson.Value], key: String): List[String] =
    obj.get(key).flatMap(_.arrOpt).fold(Nil)(_.toList.flatMap(_.strOpt))

  private def classifiedDesc(model: String, as: List[String]): String =
    if as.isEmpty then model else s"$model, which it defines as ${as.mkString(" and ")}"

  private final case class Recorded(fingerprint: String, grants: Option[Snapshot])

  /** The untrusted grants of the project `cwd` belongs to, with the store in `atcDir`; `None`
    * when it has none or they are trusted. */
  def pending(cwd: Path, atcDir: Path): Option[Pending] =
    Config.nonGlobalProjectRoot(cwd, atcDir)
      .flatMap(root => pending(root, readConfig(root, atcDir), readKeys(root, atcDir), atcDir))

  /** As [[pending]], for the project at `root` whose config reads as `config` and whose key file
    * binds `keys`. In the home directory the "project" is the global config itself, which is the
    * user's own. */
  private[config] def pending(
    root: Path,
    config: ujson.Obj,
    keys: Map[String, String],
    atcDir: Path,
  ): Option[Pending] =
    if Config.samePath(root / ".atc", atcDir) then None
    else
      val grants = of(config, keys)
      val recorded = read(atcDir).get(key(root))
      Option.when(!grants.isEmpty && !recorded.exists(_.fingerprint == grants.fingerprint))(
        Pending(root, grants, changed = recorded.isDefined, previous = recorded.flatMap(_.grants))
      )

  /** Trust what the project `cwd` belongs to grants now. */
  def trust(cwd: Path, atcDir: Path): Unit =
    Config.nonGlobalProjectRoot(cwd, atcDir)
      .foreach(root => record(root, of(readConfig(root, atcDir), readKeys(root, atcDir)), atcDir))

  /** Trust the grants `pending` describes, and not a later version of the files. */
  def trust(pending: Pending, atcDir: Path): Unit = record(pending.root, pending.grants, atcDir)

  /** Trust the exact `config` and `keys` for `root` without re-reading from disk. */
  private[config] def trust(root: Path, config: ujson.Obj, keys: Map[String, String], atcDir: Path): Unit =
    if !Config.samePath(root / ".atc", atcDir) then record(root, of(config, keys), atcDir)

  /** Write the starter project config in `dir` ([[Config.initProject]]) and trust it, since ATC
    * wrote what it grants. A key file that `dir` already had and the user has not trusted keeps
    * the project waiting for the prompt that shows its bindings. Returns the paths written. */
  def initProject(dir: Path, atcDir: Path): List[Path] =
    val root = dir.toAbsolutePath.nn.normalize.nn
    val waiting = pending(root, atcDir).exists(p => Config.samePath(p.root, root))
    val created = Config.initProject(root, atcDir / "config.json")
    if created.nonEmpty && !waiting then record(root, of(readConfig(root, atcDir), readKeys(root, atcDir)), atcDir)
    created

  /** Run `step` holding a JVM lock and an OS file lock on `trusted-projects.json.lock` so
    * concurrent sessions never lose updates when recording trust. */
  private def locked[T](atcDir: Path)(step: => T): T =
    val file = atcDir / StoreFile
    val lockPath = file.toAbsolutePath.nn.resolveSibling(s"${file.getFileName}.lock").nn
    Option(lockPath.getParent).foreach(OwnerOnlyFiles.createDirectories)
    val lockKey = PlatformPath.canonical(lockPath)
    val jvmLock = JvmLocks.computeIfAbsent(lockKey, _ => ReentrantLock()).nn
    jvmLock.withLock:
      val channel = OwnerOnlyFiles.open(lockPath, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      Using.resource(channel)(c => Using.resource(c.lock().nn)(_ => step))

  private def record(root: Path, grants: Grants, atcDir: Path): Unit =
    locked(atcDir):
      val existing = read(atcDir)
      val k = key(root)
      if grants.isEmpty then
        if existing.contains(k) then writeStore(existing - k, atcDir)
      else
        writeStore(existing.updated(k, Recorded(grants.fingerprint, Some(Snapshot.from(grants)))), atcDir)

  private def writeStore(store: Map[String, Recorded], atcDir: Path): Unit =
    val entries = store.toList.sortBy(_._1).map: (path, entry) =>
      path -> entry.grants.fold[ujson.Value](ujson.Str(entry.fingerprint)): snap =>
        ujson.Obj("fingerprint" -> entry.fingerprint, "grants" -> Snapshot.toJson(snap))
    val text = ujson.write(ujson.Obj.from(entries), indent = 2)
    OwnerOnlyFiles.replace(atcDir / StoreFile, TextFiles.strictUtf8(text + "\n"), keepPermissions = false)

  /** `layer` without the settings that need trust. */
  def withoutGrants(layer: ConfigLayer): ConfigLayer =
    val json = new ujson.Obj(ujson.copy(layer.json).obj)
    // A `null` stays: only `classifiedModel` may be null, which unsets the global one and so
    // sends classified data to no model.
    for key <- GrantFields if json.value.get(key).exists(!_.isNull) do json.value.remove(key)
    for entry <- webSearchEntries(json) do entry.remove("webSearch")
    layer.copy(json = json, config = ConfigLayer.settings(json, layer.path.fold("")(_.toString)))

  private val GrantFields = Set("commands", "hosts", "classifiedModel", "env")

  /** The top-level object and the model entries of `json` that turn web search on. */
  private def webSearchEntries(json: ujson.Obj): List[mutable.Map[String, ujson.Value]] =
    val models =
      for
        providers <- json.value.get("providers").flatMap(_.objOpt).toList
        provider <- providers.values.flatMap(_.objOpt)
        entries <- provider.get("models").flatMap(_.objOpt).toList
        entry <- entries.values.flatMap(_.objOpt)
      yield entry
    (json.value :: models).filter(_.get("webSearch").contains(ujson.True))

  /** What the providers of `json` say about the model `reference` names: the matching model
    * entries (`provider/alias`) and which providers are turned off. A change to either can
    * change the provider, model id, or settings the reference resolves to. */
  private def definition(
    json: ujson.Obj,
    reference: String
  ): (List[(String, ujson.Value)], List[(String, ujson.Value)]) =
    val target = reference.trim.toLowerCase(Locale.ROOT)
    def names(name: String) = name.toLowerCase(Locale.ROOT) == target
    val providerFields =
      for
        providers <- json.value.get("providers").flatMap(_.objOpt).toList
        (name, provider) <- providers.toList
        fields <- provider.objOpt
      yield (name, fields)
    val entries =
      for
        (name, fields) <- providerFields
        models <- fields.get("models").flatMap(_.objOpt).toList
        (alias, entry) <- models.toList
        if names(alias) || names(s"$name/$alias")
      yield s"$name/$alias" -> entry
    val switches = providerFields.flatMap: (name, fields) =>
      val enabled = fields.get("enabled").map(s"$name.enabled" -> _)
      // Defining any `models` entry on a provider stops dynamic discovery (`ModelCatalog.from`),
      // which can redirect an unconfigured bare `classifiedModel` alias to another provider.
      val stopsDiscovery = Option.when(
        entries.isEmpty && !reference.contains('/') && fields.get("models").flatMap(_.objOpt).exists(_.nonEmpty)
      )(s"$name.modelsDefined" -> ujson.True)
      enabled.toList ++ stopsDiscovery
    (switches, entries)

  private def readConfig(root: Path, atcDir: Path): ujson.Obj =
    val config = Config.projectPath(root)
    val global = atcDir / "config.json"
    if Files.isRegularFile(config) && !Config.samePath(config, global) then
      ConfigLayer.parse(ConfigLayer.readText(config), config.toString)
    else ujson.Obj()

  private[config] def readKeys(root: Path, atcDir: Path): Map[String, String] =
    val keyFile = Config.keysPath(root)
    val global = atcDir / "keys.properties"
    if Files.isRegularFile(keyFile) && !Config.samePath(keyFile, global) then KeyBindings.read(keyFile)
    else Map.empty

  private def of(json: ujson.Obj, bindings: Map[String, String]): Grants =
    val commands = jsonStrings(json.value, "commands")
    val hosts = jsonStrings(json.value, "hosts")
    val keys = bindings.toList.sortBy(_._1)
    val classified = json.value.get("classifiedModel").flatMap(_.strOpt)
    val webSearch = webSearchEntries(json).nonEmpty
    // Web search enters only when it is on, so that fingerprints recorded without it still match.
    val granted = ujson.Obj(
      "commands" -> ujson.Arr.from(commands),
      "hosts" -> ujson.Arr.from(hosts),
      "classifiedModel" -> classified.fold[ujson.Value](ujson.Null)(ujson.Str(_)),
      "keys" -> ujson.Obj.from(keys.map((name, value) => name -> ujson.Str(value))),
    )
    if webSearch then granted("webSearch") = ujson.True
    // Include classified-model provider overrides only when present so fingerprints
    // recorded without them remain stable.
    val definedParts = classified.map(definition(json, _))
    val defined = definedParts.map((switches, entries) => ujson.Obj.from((switches ++ entries).sortBy(_._1)))
      .filter(_.value.nonEmpty)
    defined.foreach(granted("classifiedDefinition") = _)
    // The entries of the alias, without the providers' on and off switches.
    val classifiedAs = definedParts.toList.flatMap(_._2.sortBy(_._1)).map: (name, entry) =>
      entry.objOpt.flatMap(_.get("name")).flatMap(_.strOpt).fold(name)(id => s"$name (model id $id)")
    val environment =
      json.value.get("env").flatMap(_.objOpt).toList.flatMap(_.toList.sortBy(_._1)).flatMap: (name, value) =>
        try Some(atc.perms.EnvironmentRule.parse(name, value))
        catch
          case _: IllegalArgumentException => None
    // Include env pre-approvals only when present so fingerprints recorded without them remain stable.
    if environment.nonEmpty then
      granted("env") = ujson.Obj.from(environment.map(rule => rule.name -> ujson.Arr.from(rule.values.distinct.sorted)))
    val digest = MessageDigest.getInstance("SHA-256").nn.digest(ujson.write(granted).getBytes(UTF_8))
    Grants(
      commands,
      hosts,
      classified,
      keys.map(_._1),
      webSearch,
      HexFormat.of().nn.formatHex(digest),
      classifiedAs,
      environment,
    )

  private def key(root: Path): String = PlatformPath.portable(PlatformPath.canonical(root))

  /** The recorded fingerprints; an unreadable store trusts nothing. */
  private def read(atcDir: Path): Map[String, Recorded] =
    val file = atcDir / StoreFile
    try
      if !Files.isRegularFile(file) then Map.empty
      else
        ujson.read(Files.readString(file).nn).obj.iterator.flatMap:
          case (path, ujson.Str(hash)) => Some(path -> Recorded(hash, None))
          case (path, value) =>
            for
              fields <- value.objOpt
              hash <- fields.get("fingerprint").flatMap(_.strOpt)
            yield path -> Recorded(hash, fields.get("grants").flatMap(_.objOpt).map(Snapshot.fromJson))
        .toMap
    catch
      case NonFatal(e) =>
        Debug.log(s"ignoring $file: ${Debug.message(e)}")
        Map.empty
