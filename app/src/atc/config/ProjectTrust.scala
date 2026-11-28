package atc.config

import atc.{Debug, TextFiles}
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import java.util.{HexFormat, Locale}
import scala.collection.mutable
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
      val defined = if classifiedAs.isEmpty then "" else s", which it defines as ${classifiedAs.mkString(" and ")}"
      List(
        Option.when(commands.nonEmpty)(s"pre-approves the commands ${commands.mkString(", ")}"),
        Option.when(hosts.nonEmpty)(s"allows the hosts ${hosts.mkString(", ")}"),
        Option.when(environment.nonEmpty)(
          s"pre-approves child environment overrides: ${atc.perms.EnvironmentRule.describe(environment)}"
        ),
        classifiedModel.map(model => s"sends classified data to the model $model$defined"),
        Option.when(keys.nonEmpty)(s"binds the keys ${keys.mkString(", ")} in .atc/keys.properties"),
        Option.when(webSearch)("turns on the provider's web search, which the allowed hosts do not limit"),
      ).flatten

  /** Grants of the project at `root` the user has not trusted, and whether an earlier
    * version of them was trusted. */
  final case class Pending(root: Path, grants: Grants, changed: Boolean, previous: Option[List[String]] = None):
    def diff: List[List[DiffPart]] =
      import DiffPart.*
      val next = rows(grants)
      val before = previous.getOrElse(Nil)
      val nextSet = next.toSet
      val beforeSet = before.toSet
      val config = PlatformPath.display(Config.projectPath(root))
      def grouped(label: String, prefix: String, current: List[String]): Option[List[DiffPart]] =
        val removed = before.filter(row => row.startsWith(prefix) && !nextSet(row)).map(_.stripPrefix(prefix))
        val (unchanged, added) = current.distinct.partition(value => beforeSet(prefix + value))
        val entries = List(
          Option.when(unchanged.nonEmpty)(Plain(unchanged.mkString(", "))),
          Option.when(added.nonEmpty)(Added(s"${added.mkString(", ")} (added in $config)")),
          Option.when(removed.nonEmpty)(Removed(s"${removed.mkString(", ")} (originally in $config)")),
        ).flatten
        Option.when(entries.nonEmpty)(Plain(label) :: entries.flatMap(entry => List(Plain(", "), entry)).drop(1))

      def separate(row: String): Boolean = !row.startsWith(CommandPrefix) && !row.startsWith(HostPrefix)
      def source(row: String): String =
        if row.startsWith(KeyBindingPrefix) then PlatformPath.display(Config.keysPath(root)) else config
      val removed = before.filter(row => separate(row) && !nextSet(row))
        .map(row => List(Removed(s"$row (originally in ${source(row)})")))
      val rest = next.filter(separate).map: row =>
        List(if beforeSet(row) then Plain(row) else Added(s"$row (added in ${source(row)})"))
      List(
        grouped("pre-approves the commands ", CommandPrefix, grants.commands),
        grouped("allows the hosts ", HostPrefix, grants.hosts),
      ).flatten ++ removed ++ rest

  enum DiffPart(val text: String):
    case Plain(value: String) extends DiffPart(value)
    case Added(value: String) extends DiffPart("+ " + value)
    case Removed(value: String) extends DiffPart("- " + value)

  private val CommandPrefix = "command: "
  private val HostPrefix = "host: "

  private val KeyBindingPrefix = "key binding: "

  private def rows(grants: Grants): List[String] =
    val classified = grants.classifiedModel.map: model =>
      val definition = if grants.classifiedAs.isEmpty then "" else s" → ${grants.classifiedAs.mkString(", ")}"
      s"classified model: $model$definition"
    grants.commands.distinct.map(CommandPrefix + _) ++
      grants.hosts.distinct.map(HostPrefix + _) ++
      grants.keys.map(KeyBindingPrefix + _) ++ classified.toList ++
      Option.when(grants.webSearch)("provider web search (not limited by allowed hosts)")

  private case class Recorded(fingerprint: String, rows: Option[List[String]])

  /** The untrusted grants of the project `cwd` belongs to, with the store in `atcDir`; `None`
    * when it has none or they are trusted. */
  def pending(cwd: Path, atcDir: Path): Option[Pending] =
    Config.projectRoot(cwd).flatMap(root => pending(root, readConfig(root), readKeys(root), atcDir))

  /** As [[pending]], for the project at `root` whose config reads as `config` and whose key file
    * binds `keys`. In the home directory the "project" is the global config itself, which is the
    * user's own. */
  private[config] def pending(
    root: Path,
    config: ujson.Obj,
    keys: Map[String, String],
    atcDir: Path,
  ): Option[Pending] =
    if Config.samePath(root.resolve(".atc").nn, atcDir) then None
    else
      val grants = of(config, keys)
      val recorded = read(atcDir).get(key(root))
      Option.when(!grants.isEmpty && !recorded.exists(_.fingerprint == grants.fingerprint))(
        Pending(root, grants, changed = recorded.isDefined, previous = recorded.flatMap(_.rows))
      )

  /** Trust what the project `cwd` belongs to grants now. */
  def trust(cwd: Path, atcDir: Path): Unit =
    Config.projectRoot(cwd).foreach(root => record(root, of(readConfig(root), readKeys(root)), atcDir))

  /** Trust the grants `pending` describes, and not a later version of the files. */
  def trust(pending: Pending, atcDir: Path): Unit = record(pending.root, pending.grants, atcDir)

  /** Write the starter project config in `dir` ([[Config.initProject]]) and trust it, since ATC
    * wrote what it grants. A key file that `dir` already had and the user has not trusted keeps
    * the project waiting for the prompt that shows its bindings. Returns the paths written. */
  def initProject(dir: Path, atcDir: Path): List[Path] =
    val root = dir.toAbsolutePath.nn.normalize.nn
    val waiting = pending(root, atcDir).exists(p => Config.samePath(p.root, root))
    val created = Config.initProject(root, atcDir.resolve("config.json").nn)
    if created.nonEmpty && !waiting then record(root, of(readConfig(root), readKeys(root)), atcDir)
    created

  private def record(root: Path, grants: Grants, atcDir: Path): Unit =
    val store = read(atcDir).updated(key(root), Recorded(grants.fingerprint, Some(rows(grants))))
    val entries = store.toList.sortBy(_._1).map: (path, entry) =>
      path -> entry.rows.fold[ujson.Value](ujson.Str(entry.fingerprint)): previous =>
        ujson.Obj("fingerprint" -> entry.fingerprint, "rows" -> ujson.Arr.from(previous))
    val text = ujson.write(ujson.Obj.from(entries), indent = 2)
    OwnerOnlyFiles.replace(atcDir.resolve(StoreFile).nn, TextFiles.strictUtf8(text + "\n"), keepPermissions = false)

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
    val switches = providerFields.flatMap((name, fields) => fields.get("enabled").map(s"$name.enabled" -> _))
    val entries =
      for
        (name, fields) <- providerFields
        models <- fields.get("models").flatMap(_.objOpt).toList
        (alias, entry) <- models.toList
        if names(alias) || names(s"$name/$alias")
      yield s"$name/$alias" -> entry
    (switches, entries)

  private def readConfig(root: Path): ujson.Obj =
    val config = Config.projectPath(root)
    if Files.isRegularFile(config) then ConfigLayer.parse(Files.readString(config).nn, config.toString)
    else ujson.Obj()

  private def readKeys(root: Path): Map[String, String] =
    val keyFile = Config.keysPath(root)
    if Files.isRegularFile(keyFile) then KeyBindings.read(keyFile) else Map.empty

  private def of(json: ujson.Obj, bindings: Map[String, String]): Grants =
    def strings(key: String) = json.value.get(key).flatMap(_.arrOpt).fold(Nil)(_.toList.flatMap(_.strOpt))
    val commands = strings("commands")
    val hosts = strings("hosts")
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
    val file = atcDir.resolve(StoreFile).nn
    try
      if !Files.isRegularFile(file) then Map.empty
      else
        ujson.read(Files.readString(file).nn).obj.iterator.flatMap:
          case (path, ujson.Str(hash)) => Some(path -> Recorded(hash, None))
          case (path, value) =>
            for
              fields <- value.objOpt
              hash <- fields.get("fingerprint").flatMap(_.strOpt)
            yield path -> Recorded(hash, fields.get("rows").flatMap(_.arrOpt).map(_.toList.flatMap(_.strOpt)))
        .toMap
    catch
      case NonFatal(e) =>
        Debug.log(s"ignoring $file: ${Debug.message(e)}")
        Map.empty
