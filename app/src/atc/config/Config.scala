package atc.config

import atc.{Debug, Resources, TextFiles}
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import upickle.default.*

import java.io.IOException
import java.nio.file.{FileAlreadyExistsException, Files, LinkOption, Path, StandardOpenOption}
import java.util.Locale
import scala.util.control.NonFatal

/** One model of a provider: the id the provider knows it by, plus the
  * settings that apply to this model only. Everything about *where* to send
  * the request (API shape, URL, key) belongs to its [[ProviderConfig]]. */
final case class ModelConfig(
  /** The provider's model id. Defaults to the alias the model is listed under,
    * so `"models": { "gpt-5": {} }` needs no `name`. */
  name: Option[String] = None,
  /** Enable the provider's built-in web search tool (Anthropic
    * `web_search`, OpenAI Responses `web_search`, Chat Completions
    * `web_search_options`). Unset: the top-level `webSearch`. */
  webSearch: Option[Boolean] = None,
  /** Reasoning effort: well-known levels (`none|minimal|low|medium|high|xhigh|max|ultra|persistent`)
    * or any provider-advertised effort name matching [[ModelConfig.isValidEffortName]].
    * The effort a session starts with; `/effort` switches it. Unset: no effort is sent. */
  reasoning: Option[String] = None,
  /** The efforts the model accepts, offered by `/effort`. Unset: every effort
    * its provider's `api` knows. `[]`: the model takes no effort setting. */
  efforts: Option[List[String]] = None,
  /** Anthropic: adaptive thinking (default on); `false` disables it. Claude Code:
    * `false` runs the CLI with `--thinking=disabled`. Antigravity: `false` selects
    * the model's lowest thinking level. OpenAI-compatible vendors with a
    * `thinking: {"type": ...}` switch (DeepSeek, GLM, Kimi, MiniMax): sends
    * `enabled`/`disabled`; leave it unset for OpenAI itself, which rejects the parameter. */
  thinking: Option[Boolean] = None,
  /** OpenAI Responses: stream reasoning summaries (`auto|concise|detailed`);
    * OpenAI only sends them when asked. */
  reasoningSummary: Option[String] = None,
  maxTokens: Option[Int] = None,
  /** The model's context window, in tokens (`200000`, `"256k"`, `"1m"`; see
    * [[Tokens]]). The conversation is compacted as it nears the window
    * (`autoCompactThreshold`), and when a request would still exceed it, the oldest
    * exchanges are dropped from what the model sees. Unset: the window a listed model's
    * provider or the Claude Code CLI reports; without one, nothing is compacted
    * automatically or cut. */
  contextWindow: Option[Tokens] = None,
  temperature: Option[Double] = None,
  /** Anthropic web-search tool version: `20260209` (default) or `20250305`. */
  webSearchVersion: Option[String] = None,
  /** Optional human-facing name used in the banner and model list. It never
    * changes the alias used to select the model or the id sent to the provider. */
  displayName: Option[String] = None,
  /** `false` hides the model from `/models` and `/model` and keeps its settings. */
  enabled: Boolean = true,
) derives ReadWriter

object ModelConfig:
  /** Well-known reasoning efforts, ordered lowest to highest. Providers and models may
    * also advertise or configure unconventional effort names matching [[isValidEffortName]]. */
  val ReasoningEfforts: List[String] =
    List("none", "minimal", "low", "medium", "high", "xhigh", "max", "ultra", "persistent")

  /** The effort choice that sends no effort, leaving it to the provider. */
  val DefaultEffort = "default"

  private val MaxEffortLength = 64

  private def isAsciiAlnum(c: Char): Boolean = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')

  /** Whether a trimmed, lowercased effort name is syntactically valid for config, CLI flags,
    * and wire payloads: starts with an ASCII letter or digit, followed by letters, digits,
    * `.`, `_`, or `-`, up to 64 characters, and not the reserved `default` sentinel. */
  def isValidEffortName(normalized: String): Boolean =
    normalized.nonEmpty &&
      normalized.length <= MaxEffortLength &&
      normalized != DefaultEffort &&
      isAsciiAlnum(normalized.head) &&
      normalized.forall(c => isAsciiAlnum(c) || c == '.' || c == '_' || c == '-')

  /** Canonical lowercase reasoning effort if syntactically valid (known or unconventional,
    * excluding `default`), `None` otherwise. */
  def normalizeEffort(value: String): Option[String] =
    val normalized = value.trim.toLowerCase(Locale.ROOT)
    Option.when(isValidEffortName(normalized))(normalized)

  /** Valid reasoning efforts in canonical lowercase, deduplicated in input order. */
  def normalizeEfforts(values: List[String]): List[String] =
    values.flatMap(normalizeEffort).distinct

/** One LLM endpoint and the models reachable through it. `api` is the wire
  * protocol: `anthropic`, `openai` (Chat Completions; also any
  * OpenAI-compatible server such as Ollama, vLLM, LM Studio via `url`),
  * `openai-responses` (the Responses API), `chatgpt` (the models of a ChatGPT
  * plan, signed in through the browser instead of a key), `claude-code` (the
  * models of a Claude plan, through the user's signed-in Claude Code CLI),
  * `antigravity` (the models of an Antigravity plan, through the user's
  * signed-in Antigravity CLI), or `echo` (the key-less test model). */
final case class ProviderConfig(
  /** Optional only so a later layer can add models to a provider an earlier
    * one defined; every provider needs an `api` once the layers are combined. */
  api: Option[String] = None,
  /** Base URL override for this endpoint. */
  url: Option[String] = None,
  /** The key: a literal, or a `${VAR}` reference resolved from `.atc/keys.properties`
    * and then the environment (see [[KeyBindings]]). */
  key: Option[String] = None,
  /** The name of a variable holding the key, resolved the same way. */
  keyEnv: Option[String] = None,
  /** Extra HTTP headers sent with every request to this provider. A value is a
    * literal, a `${VAR}` resolved like [[key]] (a header whose variable is unset
    * is not sent), or `${ATC_SESSION}`, a random id of the current
    * conversation (renewed by `/new`), which gateways such as
    * OpenCode use for routing and prompt caching. */
  headers: Map[String, String] = Map.empty,
  /** How this Chat Completions endpoint (`api: openai`) asks for reasoning and returns
    * it, where that differs from OpenAI's `reasoning_effort`. Unset: OpenAI's way. */
  reasoningStyle: Option[ReasoningStyle] = None,
  /** The provider's models, by alias. Empty: the models the provider lists, each named
    * `provider/model-id`; the list is fetched in the background once a session starts and
    * kept between sessions ([[ModelCatalog]]). */
  models: Map[String, ModelConfig] = Map.empty,
  /** `false` turns the provider off: none of its models is offered or fetched. */
  enabled: Boolean = true,
) derives ReadWriter

/** A provider's own way to ask for reasoning and to return it. Gemini, for example, takes
  * a `thinking_config` of its own, refuses it beside `reasoning_effort`, and writes its
  * thoughts into the answer text between `<thought>` tags. */
final case class ReasoningStyle(
  /** Merged into the request body of a call that reasons, in place of `reasoning_effort`.
    * A string `{effort}` in it is the model's current effort; with no effort chosen, the
    * member holding it is left out. */
  request: Option[ujson.Value] = None,
  /** Merged into the request body of a call that should reason little or not at all
    * (next-request prediction and other small side calls). */
  requestOff: Option[ujson.Value] = None,
  /** The opening and the closing tag around reasoning written into the answer text: what
    * is between them streams as reasoning and stays out of the answer and the history. */
  tags: Option[List[String]] = None,
) derives ReadWriter

object ReasoningStyle:
  val Effort = "{effort}"

  /** `fragment` with each `{effort}` string replaced by `effort`, or left out when there is none. */
  def withEffort(fragment: ujson.Value, effort: Option[String]): ujson.Value = fragment match
    case o: ujson.Obj =>
      ujson.Obj.from(o.value.flatMap: (key, value) =>
        if value == ujson.Str(Effort) then effort.map(key -> ujson.Str(_)) else Some(key -> withEffort(value, effort)))
    case a: ujson.Arr =>
      ujson.Arr.from(a.value.flatMap(v =>
        if v == ujson.Str(Effort) then effort.map(ujson.Str(_)) else Some(withEffort(v, effort))
      ))
    case other => other

object ProviderConfig:
  /** The placeholder in a provider header for the conversation id, filled in
    * per request by `Providers.headers`. */
  val SessionRef = "${ATC_SESSION}"

  /** Every name an `api` may be written as, in lower case, mapped to its canonical `api`. */
  val Apis: Map[String, String] = Map(
    "anthropic" -> "anthropic",
    "claude" -> "anthropic",
    "openai-responses" -> "openai-responses",
    "responses" -> "openai-responses",
    "openai" -> "openai",
    "openai-chat" -> "openai",
    "chat" -> "openai",
    "chatgpt" -> "chatgpt",
    "claude-code" -> "claude-code",
    "antigravity" -> "antigravity",
    "agy" -> "antigravity",
    "echo" -> "echo",
  )

  /** The canonical `api` that `name` stands for, ignoring case and surrounding whitespace;
    * `None` for an unknown name. */
  def canonicalApi(name: String): Option[String] = Apis.get(name.trim.toLowerCase(Locale.ROOT))

  /** The canonical `api` names, sorted, for diagnostic messages. */
  def apiNames: String = Apis.values.toList.distinct.sorted.mkString(" | ")

/** A provider the first run can set up, from `atc/providers.json`; the starting
  * global config lists all of them. */
final case class ProviderPreset(
  name: String,
  label: String,
  api: String,
  url: Option[String] = None,
  key: Option[String] = None,
  /** Where to create a key, shown when the first run asks for one. */
  keyUrl: Option[String] = None,
  headers: Map[String, String] = Map.empty,
  reasoningStyle: Option[ReasoningStyle] = None,
) derives ReadWriter:
  def config: ProviderConfig =
    ProviderConfig(api = Some(api), url = url, key = key, headers = headers, reasoningStyle = reasoningStyle)
  /** The variable a `${VAR}` key is read from. */
  def keyVariable: Option[String] = key.flatMap(KeyBindings.envRefName)

object ProviderPreset:
  lazy val all: List[ProviderPreset] = read[List[ProviderPreset]](Config.resource("/atc/providers.json"))

/** One file-permission rule. See `atc.perms.Policy` for the semantics. */
final case class FileRuleConfig(
  path: String,
  access: Option[String] = None,
  classified: Option[Boolean] = None,
  locked: Boolean = false,
) derives ReadWriter

/** One memory-permission rule. See `atc.perms.MemoryPattern` and `atc.perms.Policy`. */
final case class MemoryRuleConfig(
  pattern: String,
  access: Option[String] = None,
  classified: Option[Boolean] = None,
  locked: Boolean = false,
) derives ReadWriter

final case class Config(
  /** The agent's model: a model alias, or `provider/alias` when two providers
    * use the same alias. Unset: the model last chosen with `/model` while it still
    * resolves, else the first one (`Models.initial`). */
  model: Option[String] = None,
  /** The isolated, effect-free model trusted by `classifiedChat`, named the
    * same way. Unset means classified data is never sent to a model. */
  classifiedModel: Option[String] = None,
  /** The agent model's reasoning effort at start, in place of the model's own
    * `reasoning`: one of its efforts, or `default` to send none. `/effort` saves
    * it in the project config and `/model` removes it. */
  effort: Option[String] = None,
  /** LLM endpoints by name, each with its own models. */
  providers: Map[String, ProviderConfig] = Map.empty,
  files: List[FileRuleConfig] = Nil,
  memory: List[MemoryRuleConfig] = Nil,
  /** Command-line patterns the agent may run without asking (`*` wildcard;
    * a pattern without `*` also matches by word prefix). */
  commands: List[String] = Nil,
  /** Host patterns the agent may reach without asking. */
  hosts: List[String] = Nil,
  /** Command-line patterns that are always refused (same syntax as `commands`).
    * A matching command fails, and a `requestExec` that would permit one is
    * rejected without asking the user. Deny wins over every allow rule. */
  denyCommands: List[String] = Nil,
  /** Host patterns that are always refused, like `denyCommands` for `hosts`. */
  denyHosts: List[String] = Nil,
  /** Child-process environment override patterns pre-approved across commands,
    * keyed by variable-name glob (`*` wildcard). Each value is a single value-glob
    * string or a non-empty array of value-glob strings. Matching overrides still
    * require permission for the command itself, and `denyEnv` always wins. */
  env: Map[String, ujson.Value] = Map.empty,
  /** Environment variable name patterns (`*` wildcard) whose overrides are always
    * refused, regardless of `env`, `commands`, or interactive prompts. */
  denyEnv: List[String] = Nil,
  /** Hide paths ignored by `.gitignore` (and `.git` itself) from directory
    * listings and searches; default true. Reading such a path by name still
    * works. This only keeps build output and dependencies out of the way. */
  respectGitignore: Boolean = true,
  /** Record the files the agent changes in each turn so that `/undo` can revert them
    * (interactive sessions; needs `git`). A project layer may turn it on but not off. */
  checkpoints: Boolean = true,
  /** How ATC uses the OS sandbox for commands and for the evaluator process that runs
    * the agent's code: `auto` (where the platform provides one, else unconfined with a
    * notice), `required` (refuse commands and the REPL where it cannot) or `off`. A
    * project layer may make it stricter only. */
  osSandbox: String = "auto",
  /** Compile agent code with `import language.experimental.safe`. On unless a
    * *granting* layer turns it off explicitly: it is a latch, so a narrowing
    * layer can switch it on and never back off. */
  safeMode: Boolean = true,
  /** Initial sandbox mode: `isolate` (work on a copy of the project), `readonly` (read files,
    * run read-only commands), `local` (read and write files, run commands) or `full` (also
    * network). `/mode` switches at run time. */
  mode: Option[String] = None,
  /** Reject every permission request without asking; `/auto` switches it at run time.
    * A project layer may turn it on but not off. */
  auto: Boolean = false,
  /** Wall-clock limit for one snippet, excluding time spent waiting for the user
    * or for a command (`exec` has its own `ExecOptions.timeoutMs`). `null` sets no limit. */
  executionTimeoutMs: Option[Long] = Some(300000L),
  /** Tool calls per user turn before the agent checks in: an interactive session
    * asks the user whether to continue for another `maxToolCalls`, a `-p` run stops. */
  maxToolCalls: Int = 200,
  /** Max characters of tool output returned to the model. */
  maxToolOutputChars: Int = 40000,
  /** Enable the provider's web search for every model whose entry does not set
    * `webSearch` (listed models included). Best effort, as is a model's own
    * setting: a model whose provider rejects the tool continues without it. */
  webSearch: Option[Boolean] = None,
  /** Extra text appended to the system prompt (project conventions etc.). */
  instructions: Option[String] = None,
  /** How much of the API documentation the system prompt holds: `compact` renders `@short`
    * descriptions (marking entries that also have `@full` with `…` for `help("name")`), which
    * suits smaller context windows; `full` renders complete `@full` API documentation. */
  apiReference: String = "compact",
  /** What to do with this directory's last saved session on interactive startup. */
  startup: String = "ask",
  /** After each turn, ask the agent model to guess the next request and offer
    * it as ghost text at the prompt (Tab / → accepts). One extra, small model
    * call per turn; `false` turns it off. */
  predictInput: Boolean = true,
  /** Before a model request, compact when the estimated context usage reaches this
    * fraction of the model's context window. Zero disables automatic compaction. */
  autoCompactThreshold: Double = 0.8,
  /** Fraction of the context window reserved for recent verbatim exchanges
    * during manual or automatic compaction. Zero summarizes everything. */
  compactKeepRatio: Double = 0.2,
  /** How to tell the user that a question waits or a turn ended, when for ten
    * or thirty seconds (respectively) they neither type nor have the terminal
    * focused: `auto`, `system` (a desktop notification),
    * `terminal` (the terminal's own notification sequence), `bell` or `off`. */
  notifications: String = "auto",
  /** Name the terminal tab `atc · <directory>`, marked while a turn runs or waits for the
    * user, and inside tmux also the window, unless the user named it. `false` leaves both
    * alone. `/title` gives the tab another name for the session. */
  terminalTitle: Boolean = true,
) derives ReadWriter

/** Where the configuration files are, and how they are created, loaded and edited in place.
  * [[Configuration.combine]] merges the layers and [[ConfigValidation]] checks the result. */
object Config:
  val StartupChoices = List("resume", "fresh", "ask")
  /** Valid `osSandbox` settings, ordered from least strict to strictest. */
  val OsSandboxOrder = List("off", "auto", "required")

  /** `~/.atc`: the global configuration and the state atc keeps between sessions. */
  def globalDir: Path = PlatformPath.userHome / ".atc"

  /** The global configuration, loaded before project and explicit layers. */
  def globalPath: Path = globalDir / "config.json"

  /** The global key bindings, `~/.atc/keys.properties`. */
  def globalKeysPath: Path = globalDir / KeysFile

  /** `<dir>/.atc/config.json`, the project config of `dir`. */
  def projectPath(dir: Path): Path = dir / ".atc" / "config.json"

  /** `<dir>/.atc/keys.properties`, the key bindings of `dir`. */
  def keysPath(dir: Path): Path = dir / ".atc" / KeysFile

  /** The name of the key bindings file, in `.atc` beside a `config.json`. */
  val KeysFile = "keys.properties"

  /** Whether `a` and `b` name the same file, through links or not. Neither needs to exist. */
  def samePath(a: Path, b: Path): Boolean = PlatformPath.samePath(a, b)

  /** The project a directory belongs to: the nearest ancestor of `from`
    * (itself included) whose `.atc` holds a `config.json` or a `keys.properties`. A
    * project config governs the folder its `.atc` sits in, so running atc in a
    * subdirectory still picks up (and is bound by) the project's own
    * configuration and keys. One that belongs to another user is passed over
    * ([[foreignProjects]]): in a shared directory such as `/tmp` anyone can put a config
    * above where atc runs, and its file rules and instructions need no trust. */
  def projectRoot(from: Path): Option[Path] = projectRoot(from, foreignOwner)

  /** The enclosing project root distinct from `globalDir` (so `~/.atc` is never treated
    * as a project config when running inside the home directory). */
  def nonGlobalProjectRoot(cwd: Path, globalDir: Path = globalDir): Option[Path] =
    projectRoot(cwd).filterNot(r => samePath(r / ".atc", globalDir))

  private[atc] def projectRoot(from: Path, foreign: Path => Option[String]): Option[Path] =
    projectDirs(from).find(foreign(_).isEmpty)

  /** The project directories at or above `from` that [[projectRoot]] passes over, nearest
    * first, each with the other user it belongs to. */
  def foreignProjects(from: Path): List[(Path, String)] = foreignProjects(from, foreignOwner)

  private[atc] def foreignProjects(from: Path, foreign: Path => Option[String]): List[(Path, String)] =
    projectDirs(from)
      .map(dir => dir -> foreign(dir))
      .takeWhile(_._2.isDefined)
      .collect:
        case (dir, Some(owner)) => dir -> owner
      .toList

  /** The directories at or above `from` whose `.atc` holds a project file, nearest first. */
  private def projectDirs(from: Path): Iterator[Path] =
    PlatformPath.ancestors(from.toAbsolutePath.nn.normalize.nn)
      .filter(dir => Files.isRegularFile(projectPath(dir)) || Files.isRegularFile(keysPath(dir)))

  /** The other user that the `.atc` of `dir`, a project file in it, or a symlink target
    * of either belongs to. The directory counts too: a link or hard link in it can name
    * a file of the user's own. */
  private def foreignOwner(dir: Path): Option[String] =
    val candidates =
      (dir / ".atc") :: List(projectPath(dir), keysPath(dir)).filter(Files.exists(_, LinkOption.NOFOLLOW_LINKS))
    candidates.iterator
      .flatMap: path =>
        OwnerOnlyFiles.foreignOwner(path).orElse:
          if PlatformPath.isLink(path) then
            try OwnerOnlyFiles.foreignOwner(PlatformPath.canonical(path))
            catch case _: IOException => None
          else None
      .nextOption()

  private def parentDir(path: Path): Path =
    val abs = path.toAbsolutePath.nn.normalize.nn
    Option(abs.getParent).getOrElse(throw IllegalArgumentException(s"Config path has no parent directory: $path"))

  /** Load every layer and combine them: `~/.atc/config.json` ← the project's
    * `.atc/config.json` ← `-c <file>`. See [[Configuration.combine]] for what
    * "later" means per setting. With `bundledGlobal`, the starter config stands
    * in for a missing `~/.atc/config.json` (the user declined to write it), as a
    * layer with no path. */
  def load(cwd: Path, explicit: Option[Path], bundledGlobal: Boolean, trustProject: Boolean): Configuration =
    load(cwd, explicit, globalPath, bundledGlobal, trustProject)

  /** As [[load]], with the global path given explicitly (tests). What a project config adds
    * beyond its own files ([[ProjectTrust]]) is left out unless the user trusted it or
    * `trustProject` says to take it anyway (`--approve-all`). */
  def load(
    cwd: Path,
    explicit: Option[Path],
    global: Path,
    bundledGlobal: Boolean = false,
    trustProject: Boolean = false,
  ): Configuration =
    explicit.foreach: path =>
      if !Files.exists(path) then throw IllegalArgumentException(s"Explicit config does not exist: $path")
      if !Files.isRegularFile(path) then throw IllegalArgumentException(s"Explicit config is not a regular file: $path")
    val atcDir = parentDir(global)
    val root = nonGlobalProjectRoot(cwd, atcDir)
    val candidates: List[(Origin, Path, Option[Path])] =
      List((Origin.Global, global, None)) ++
        root.map(r => (Origin.Project, projectPath(r), Some(r))) ++
        explicit.map(p => (Origin.Explicit, p, None))
    // A file named twice, through links or not, is read once, in the first role it appears in.
    // That keeps `~/.atc/config.json` a granting layer when atc runs in the home
    // directory, and keeps `-c ./.atc/config.json` a narrowing one.
    val read = candidates
      .filter((_, p, _) => Files.isRegularFile(p))
      .distinctBy((_, p, _) => PlatformPath.canonical(p))
      .map((origin, path, projectRoot) => ConfigLayer.read(origin, path, projectRoot))
    // Keys are read separately, most specific first: they are secrets, not
    // settings, so they never take part in the layer merge.
    val globalKeys = atcDir / KeysFile
    val projectKeys = root.map(keysPath).filter(p => Files.isRegularFile(p) && !samePath(p, globalKeys))
    val keys = KeyBindings.load(projectKeys.toList :+ globalKeys)
    // Trust is judged on the same reading of the project's files that its layer and keys come from.
    val untrusted = !trustProject && root.exists: r =>
      val config = read.find(_.origin == Origin.Project).fold(ujson.Obj())(_.json)
      val bindings = keys.files.collectFirst { case (p, b) if projectKeys.exists(samePath(p, _)) => b }
      ProjectTrust.pending(r, config, bindings.getOrElse(Map.empty), atcDir).isDefined
    val layers = read.map(l => if untrusted && l.origin == Origin.Project then ProjectTrust.withoutGrants(l) else l)
    val bundled = Option.when(bundledGlobal && !layers.exists(_.origin == Origin.Global))(ConfigLayer.bundled)
    val trustedKeys =
      if untrusted then keys.copy(files = keys.files.filterNot((p, _) => projectKeys.exists(samePath(p, _))))
      else keys
    Configuration.combine(bundled.toList ++ layers, trustedKeys)

  /** Create the global configuration and adjacent key bindings if they are
    * missing, ensuring that narrowing layers have a base. Key bindings are
    * readable only by the owner because they may contain API keys. Returns the
    * paths created. */
  def ensureGlobal(path: Path = globalPath, providers: List[ProviderPreset] = ProviderPreset.all): List[Path] =
    val keys = parentDir(path) / KeysFile
    List(writeGlobalConfig(path, providers), writeIfMissing(keys, keysTemplate, ownerOnly = true)).flatten

  /** Write the starting global config with `providers` unless the file exists. */
  def writeGlobalConfig(path: Path, providers: List[ProviderPreset]): Option[Path] =
    writeIfMissing(path, globalTemplateWith(providers), ownerOnly = false)

  private def writeIfMissing(target: Path, content: String, ownerOnly: Boolean): Option[Path] =
    if Files.exists(target) then None
    else
      Option(target.toAbsolutePath.nn.normalize.nn.getParent).foreach(OwnerOnlyFiles.createDirectories)
      try
        if ownerOnly then OwnerOnlyFiles.create(target, TextFiles.strictUtf8(content))
        else Files.writeString(target, content, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)
        Some(target)
      catch case _: FileAlreadyExistsException => None // another atc created it meanwhile; leave it alone

  /** Create the starter project configuration for `dir` and ensure that its
    * `.gitignore` excludes `keys.properties`. The configuration belongs in the
    * repository; `.atc/keys.properties` does not. Returns the paths created or
    * modified, or an empty list if the configuration already exists.
    *
    * Throws `IllegalArgumentException` when the file would be the global config `global`, as it
    * is in the home directory, or when `.atc` or its `.gitignore` is a symbolic link or reparse
    * point: a cloned repository can ship links that point the writes elsewhere. */
  def initProject(dir: Path, global: Path): List[Path] =
    val config = projectPath(dir)
    val atc = config.getParent.nn
    val ignore = atc / ".gitignore"
    if samePath(config, global) then
      throw IllegalArgumentException(s"$config is the global config; atc --init-global writes that one")
    if Files.exists(config, LinkOption.NOFOLLOW_LINKS) then Nil
    else
      List(atc, ignore).find(PlatformPath.isLink).foreach: link =>
        throw IllegalArgumentException(s"$link is a symbolic link; atc does not write a project config through it")
      Files.createDirectories(atc)
      Files.writeString(config, projectTemplate, StandardOpenOption.CREATE_NEW, LinkOption.NOFOLLOW_LINKS)
      val ignoreChanged = ensureIgnored(ignore, KeysFile)
      config :: Option.when(ignoreChanged)(ignore).toList

  private def ensureIgnored(path: Path, entry: String): Boolean =
    val current = Option.when(Files.exists(path))(Files.readString(path).nn)
    // Git uses the last matching rule, and any negation after the exclusion may re-include the
    // key file (`!keys.properties`, `!*.properties`): only an exclusion after every negation holds.
    // Leading spaces are significant in `.gitignore`, so strip only trailing unescaped spaces.
    val rules = current.toList.flatMap(text => TextFiles.splitLines(TextFiles.stripBom(text)).lines)
      .map(trimTrailingUnescapedSpaces).filter(line => line.nonEmpty && !line.startsWith("#"))
    if rules.lastIndexOf(entry) > rules.lastIndexWhere(_.startsWith("!")) then false
    else
      val text = TextFiles.appendLine(current.getOrElse(""), entry)
      Files.writeString(
        path,
        text,
        StandardOpenOption.CREATE,
        StandardOpenOption.TRUNCATE_EXISTING,
        LinkOption.NOFOLLOW_LINKS
      )
      true

  private def trimTrailingUnescapedSpaces(line: String): String =
    var end = line.length
    var escaped = false
    while end > 0 && !escaped && line.charAt(end - 1) == ' ' do
      var slashes = 0
      var i = end - 2
      while i >= 0 && line.charAt(i) == '\\' do
        slashes += 1
        i -= 1
      if (slashes & 1) == 1 then escaped = true
      else end -= 1
    line.substring(0, end)

  /** Set one top-level key of a config file, keeping the rest of the text as
    * it is (a config is hand-formatted: blank lines, several patterns per
    * line, and serializing it again would lose that). See [[ObjectText.withTopLevel]]. */
  def setTopLevel(path: Path, key: String, value: ujson.Value, after: List[String] = Nil): Unit =
    editFile(path)(ObjectText.withTopLevel(_, key, value, after, path.toString))

  /** Replace a config file's text with `update(text)`, unless that leaves it unchanged.
    * A symlinked config stays a symlink: its target is replaced, so a config shared that
    * way stays shared. */
  def editFile(path: Path)(update: String => String): Unit =
    val text =
      try Files.readString(path).nn
      catch case NonFatal(e) => throw IllegalArgumentException(s"Cannot read config $path: ${Debug.message(e)}")
    val updated = update(text)
    if updated != text then
      OwnerOnlyFiles.replace(path.toRealPath().nn, TextFiles.strictUtf8(updated), keepPermissions = true)

  /** The starter global config written by `--init-global`, with every preset provider. */
  def globalTemplate: String = globalTemplateWith(ProviderPreset.all)

  /** The starter global config with `providers` as its providers. */
  def globalTemplateWith(providers: List[ProviderPreset]): String =
    val template = resource("/atc/config-template.json")
    val slot = "\"providers\": {}"
    require(template.contains(slot), s"the starter config template has no $slot to fill in")
    val eol = TextFiles.lineEnding(template)
    val rendered = ujson.write(ujson.Obj.from(providers.map(p => p.name -> writeJs(p.config))), indent = 2)
    template.replace(slot, "\"providers\": " + rendered.linesIterator.mkString(eol + "  "))

  /** The starter key bindings written beside it. */
  def keysTemplate: String = resource("/atc/keys-template.properties")

  /** The starter project config written by `--init`. */
  def projectTemplate: String = resource("/atc/project-template.json")

  private[config] def resource(path: String): String =
    Resources.text(path).getOrElse(throw IllegalStateException(s"config template resource missing ($path)"))
