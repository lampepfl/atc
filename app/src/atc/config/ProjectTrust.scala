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
  * commands and hosts its `.atc/config.json` pre-approves, the classified model it names, the
  * provider web search it turns on and the bindings of its `.atc/keys.properties`. A cloned
  * repository can ship both files, so [[Config.load]] leaves these out until the user has
  * trusted them. Trust is a fingerprint of exactly these grants, kept per project in
  * `trusted-projects.json` beside the global config, so a change to them (a `git pull`, say) is
  * put to the user again and other edits are not. */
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
      commands.isEmpty && hosts.isEmpty && classifiedModel.isEmpty && keys.isEmpty && !webSearch

    private[ProjectTrust] def approval: String =
      if environment.isEmpty then fingerprint else s"env:$fingerprint"

    def describe: List[String] =
      val defined = if classifiedAs.isEmpty then "" else s", which it defines as ${classifiedAs.mkString(" and ")}"
      List(
        Option.when(commands.nonEmpty)(s"pre-approves the commands ${commands.mkString(", ")}"),
        Option.when(hosts.nonEmpty)(s"allows the hosts ${hosts.mkString(", ")}"),
        classifiedModel.map(model => s"sends classified data to the model $model$defined"),
        Option.when(keys.nonEmpty)(s"binds the keys ${keys.mkString(", ")} in .atc/keys.properties"),
        Option.when(webSearch)("turns on the provider's web search, which the allowed hosts do not limit"),
      ).flatten ++ atc.perms.EnvironmentRule.describe(environment)

  /** Grants of the project at `root` the user has not trusted, and whether an earlier
    * version of them was trusted. */
  final case class Pending(root: Path, grants: Grants, changed: Boolean, environmentRemoved: Boolean = false)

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
      val review = !grants.isEmpty || grants.environment.nonEmpty || recorded.exists(_.startsWith("env:"))
      Option.when(review && !recorded.contains(grants.approval))(
        Pending(
          root,
          grants,
          changed = recorded.isDefined,
          environmentRemoved = grants.environment.isEmpty && recorded.exists(_.startsWith("env:"))
        )
      )

  /** Trust what the project `cwd` belongs to grants now. */
  def trust(cwd: Path, atcDir: Path): Unit =
    Config.projectRoot(cwd).foreach(root => record(root, of(readConfig(root), readKeys(root)).approval, atcDir))

  /** Trust the grants `pending` describes, and not a later version of the files. */
  def trust(pending: Pending, atcDir: Path): Unit = record(pending.root, pending.grants.approval, atcDir)

  /** Write the starter project config in `dir` ([[Config.initProject]]) and trust it, since ATC
    * wrote what it grants. A key file that `dir` already had and the user has not trusted keeps
    * the project waiting for the prompt that shows its bindings. Returns the paths written. */
  def initProject(dir: Path, atcDir: Path): List[Path] =
    val root = dir.toAbsolutePath.nn.normalize.nn
    val waiting = pending(root, atcDir).exists(p => Config.samePath(p.root, root))
    val created = Config.initProject(root, atcDir.resolve("config.json").nn)
    if created.nonEmpty && !waiting then
      record(root, of(readConfig(root), readKeys(root)).approval, atcDir)
    created

  private def record(root: Path, fingerprint: String, atcDir: Path): Unit =
    val store = read(atcDir).updated(key(root), fingerprint)
    val text = ujson.write(ujson.Obj.from(store.toList.sortBy(_._1).map((k, v) => k -> ujson.Str(v))), indent = 2)
    OwnerOnlyFiles.replace(atcDir.resolve(StoreFile).nn, TextFiles.strictUtf8(text + "\n"), keepPermissions = false)

  /** `layer` without the settings that need trust. */
  def withoutGrants(layer: ConfigLayer): ConfigLayer =
    val json = new ujson.Obj(ujson.copy(layer.json).obj)
    // A `null` stays: only `classifiedModel` may be null, which unsets the global one and so
    // sends classified data to no model.
    for key <- Removed if json.value.get(key).exists(!_.isNull) do json.value.remove(key)
    for entry <- webSearchEntries(json) do entry.remove("webSearch")
    for env <- json.value.get("env").flatMap(_.objOpt) do
      for (name, value) <- env.toList if atc.perms.EnvironmentRule.parse(name, value).values.nonEmpty
      do
        env.remove(name)
    layer.copy(json = json, config = ConfigLayer.settings(json, layer.path.fold("")(_.toString)))

  private val Removed = Set("commands", "hosts", "classifiedModel")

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
    val environment = json.value.get("env").toList.flatMap(_.obj.toList.sortBy(_._1)).map((name, value) =>
      atc.perms.EnvironmentRule.parse(name, value)
    )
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
  private def read(atcDir: Path): Map[String, String] =
    val file = atcDir.resolve(StoreFile).nn
    try
      if !Files.isRegularFile(file) then Map.empty
      else ujson.read(Files.readString(file).nn).obj.toMap.collect { case (k, ujson.Str(v)) => k -> v }
    catch
      case NonFatal(e) =>
        Debug.log(s"ignoring $file: ${Debug.message(e)}")
        Map.empty
