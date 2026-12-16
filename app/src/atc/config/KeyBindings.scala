package atc.config

import atc.{Debug, ProcessEnvironment, TextFiles}
import atc.concurrent.Locks.withLock
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.ui.Ansi

import java.io.StringReader
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermission
import java.util.{Locale, Properties}
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** API-key bindings from project and global `keys.properties` files.
  * Configuration files reference keys with `${VAR}` instead of storing them.
  * Lookup uses project bindings, global bindings, then the process environment;
  * empty values are skipped. The default policy denies access to `.atc`. */
final case class KeyBindings(files: List[(Path, Map[String, String])], warnings: List[String] = Nil):
  /** Print any recorded key-file warnings to `System.err` (for CLI callers outside TUI/JSON mode). */
  def printWarnings(): Unit = warnings.foreach(System.err.println)
  /** The value bound to `name`, from the files in order and then the
    * environment; `None` when nothing binds it to a non-empty value. */
  def get(name: String): Option[String] =
    files.iterator.flatMap((_, bindings) => bindings.get(name)).nextOption()
      // The live process-environment lookup follows the platform's name rules;
      // Windows names are case-insensitive, while a copied Scala Map is not.
      .orElse(ProcessEnvironment.get(name).filter(_.nonEmpty))

  /** The names these files bind, for `/config`. Never the values. */
  def names: List[String] = files.flatMap(_._2.keys).distinct.sorted

  def sources: List[Path] = files.map(_._1)

  override def toString: String = s"KeyBindings(${names.mkString(", ")})"

  /** A `${VAR}` reference resolved through these bindings; anything else is the
    * literal value. `None` when nothing binds the variable or the literal is
    * empty, the same as an empty value in `keys.properties`. */
  def resolve(value: String): Option[String] = KeyBindings.envRefName(value) match
    case Some(name) => get(name)
    case None => Option.when(value.nonEmpty)(value)

  /** The provider's key: `key` (a literal or `${VAR}`), else the variable
    * `keyEnv` names, else none, which leaves the SDK to resolve its own default
    * variable when `url` is unset. */
  def apiKey(p: ProviderConfig): Option[String] = p.key.flatMap(resolve).orElse(p.keyEnv.flatMap(get))

  /** The provider's extra headers with `${VAR}` values resolved; a header whose
    * variable is unset is dropped, and [[ProviderConfig.SessionRef]] is kept for
    * each request to fill in. */
  def headers(p: ProviderConfig): Map[String, String] =
    p.headers.flatMap: (name, value) =>
      (if value == ProviderConfig.SessionRef then Some(value) else resolve(value)).map(name -> _)

object KeyBindings:
  val empty: KeyBindings = KeyBindings(Nil)

  private val EnvRef = """\$\{([A-Za-z_][A-Za-z0-9_]*)\}""".r

  /** The variable a `${VAR}` value names. */
  def envRefName(value: String): Option[String] = value match
    case EnvRef(name) => Some(name.nn)
    case _ => None

  private val AnthropicSdkVars: List[String] = List("ANTHROPIC_API_KEY", "ANTHROPIC_AUTH_TOKEN")
  private val OpenAiSdkVars: List[String] = List(
    "OPENAI_API_KEY",
    "AZURE_OPENAI_KEY",
    "OPENAI_ADMIN_KEY",
    "OPENAI_WEBHOOK_SECRET",
    "OPENAI_CUSTOM_HEADERS",
  )

  /** Known provider API key and SDK default credential environment variables stripped from
    * child processes and third-party CLI transports regardless of which providers are configured. */
  val KnownSecretVariables: Set[String] =
    ProviderPreset.all.flatMap(_.keyVariable).toSet ++ AnthropicSdkVars ++ OpenAiSdkVars

  /** The environment variables a provider's credentials may come from: the `${VAR}`s of
    * its key and headers, its `keyEnv`, and, for the default endpoint, the secrets its SDK
    * reads from the environment. The adapters let the SDK read them whenever no key resolves
    * and no `url` is set (`Providers.key`), which includes a configured `key` or `keyEnv`
    * whose variable is unset. */
  def variables(p: ProviderConfig): Set[String] =
    val headerRefs = p.headers.values.filter(_ != ProviderConfig.SessionRef)
    val named = (p.key.toList ++ headerRefs).flatMap(envRefName) ++ p.keyEnv.filter(_.trim.nonEmpty)
    val sdkDefaults =
      if p.url.nonEmpty then Nil
      else
        p.api.flatMap(ProviderConfig.canonicalApi) match
          case Some("anthropic") => AnthropicSdkVars
          case Some("openai" | "openai-responses") => OpenAiSdkVars
          case _ => Nil
    (named ++ sdkDefaults).toSet

  private val BindingName = """[A-Za-z_][A-Za-z0-9_]*""".r
  private val fileLock = ReentrantLock()

  /** Allocate a fresh `NAME_API_KEY` variable name (numbered `_2`, `_3`, ... if already bound). */
  def allocateKeyVariable(name: String, keys: KeyBindings): String =
    val base = name.toUpperCase(Locale.ROOT).map(c => if c.isLetterOrDigit then c else '_') + "_API_KEY"
    (Iterator(base) ++ Iterator.from(2).map(n => s"${base}_$n"))
      .find(v => keys.get(v).isEmpty && !keys.names.contains(v)).get

  /** Bind `name` to `value` in the key file at `path`: an existing binding of
    * `name` (including any backslash-continued lines) is replaced and every other
    * line is kept. The file is replaced atomically and is readable by its owner
    * only afterwards. */
  def bind(path: Path, name: String, value: String): Unit = fileLock.withLock:
    require(BindingName.matches(name), s"invalid key variable name '$name'")
    require(!value.exists(c => c == '\n' || c == '\r'), "a key must be a single line")
    val line = s"$name=${value.replace("\\", "\\\\")}"
    if !Files.exists(path) then
      Option(path.getParent).foreach(OwnerOnlyFiles.createDirectories)
      val text = s"# API keys for the providers in config.json, one NAME=value per line.\n$line\n"
      OwnerOnlyFiles.create(path, TextFiles.strictUtf8(text))
    else
      rewrite(path, name): (kept, eol) =>
        // An unfinished continuation at EOF must not absorb the newly appended key.
        val prefix = if kept.lastOption.exists(endsWithOddBackslashes) then kept :+ "" else kept
        (prefix :+ line).mkString("", eol, eol)

  /** Remove any binding of `name` from `path` while preserving all other bindings and comments. */
  def unbind(path: Path, name: String): Unit = fileLock.withLock:
    require(BindingName.matches(name), s"invalid key variable name '$name'")
    if Files.exists(path) then
      rewrite(path, name)((kept, eol) => if kept.isEmpty then "" else kept.mkString("", eol, eol))

  private def rewrite(path: Path, name: String)(transform: (List[String], String) => String): Unit =
    val existing = TextFiles.stripBom(Files.readString(path).nn)
    val split = TextFiles.splitLines(existing)
    val kept = withoutBinding(split.lines, name)
    val text = transform(kept, split.lineEnding)
    OwnerOnlyFiles.replace(path.toRealPath().nn, TextFiles.strictUtf8(text), keepPermissions = false)

  private def withoutBinding(lines: List[String], name: String): List[String] =
    val kept = List.newBuilder[String]
    val remaining = lines.iterator
    while remaining.hasNext do
      var line = remaining.next()
      val start = line.dropWhile(c => c == ' ' || c == '\t' || c == '\f')
      if start.isEmpty || start.startsWith("#") || start.startsWith("!") then kept += line
      else
        // Parse a whole property, including escaped names and continued values, just as read() does.
        val property = List.newBuilder[String]
        property += line
        while endsWithOddBackslashes(line) && remaining.hasNext do
          line = remaining.next()
          property += line
        val raw = property.result()
        val parsed = Properties()
        parsed.load(StringReader(raw.mkString("\n")))
        if !parsed.containsKey(name) then kept ++= raw
    kept.result()

  private def endsWithOddBackslashes(line: String): Boolean =
    var count = 0
    var i = line.length - 1
    while i >= 0 && line.charAt(i) == '\\' do
      count += 1
      i -= 1
    (count & 1) == 1

  /** Read existing `keys.properties` files from most to least specific. Records sanitized
    * warnings on the returned [[KeyBindings]] when a key file is readable by other users. */
  def load(paths: List[Path]): KeyBindings =
    val present = paths.filter(Files.isRegularFile(_)).distinctBy(PlatformPath.canonical)
    val warnings = present.filter(sharedReadable).map: p =>
      Ansi.sanitize(s"atc: warning: $p can be read by other users and holds API keys; chmod 600 it")
    KeyBindings(present.map(p => p -> read(p)), warnings)

  /** Whether `p` is readable by its group or by other users. Returns `false`
    * when POSIX permissions are unavailable or cannot be read. */
  private def sharedReadable(p: Path): Boolean =
    try
      val permissions = Files.getPosixFilePermissions(p).nn
      permissions.contains(PosixFilePermission.GROUP_READ) || permissions.contains(PosixFilePermission.OTHERS_READ)
    catch case NonFatal(_) => false

  /** The bindings of one file, in the standard `.properties` format (`#` and
    * `!` comments, `=` or `:` after the name, `\` escapes and continuations;
    * `java.util.Properties` does the reading). An empty value means "not
    * bound", so the next source still applies. */
  private[config] def read(path: Path): Map[String, String] =
    val props = Properties()
    try
      val text = TextFiles.stripBom(Files.readString(path).nn)
      props.load(StringReader(text))
    catch case NonFatal(e) => throw IllegalArgumentException(s"Cannot read keys $path: ${Debug.message(e)}")
    props.stringPropertyNames().nn.asScala.iterator
      .map(name => name -> props.getProperty(name).nn.trim)
      .filter((_, value) => value.nonEmpty)
      .toMap
