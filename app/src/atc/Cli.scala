package atc

import atc.config.ConfigValidation
import atc.llm.Images
import atc.perms.Mode
import atc.platform.PlatformPath

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.annotation.tailrec

/** Command-line data, parsing, path resolution, and validation. */
private[atc] object Cli:
  enum OutputFormat:
    case Text, Json

  object OutputFormat:
    def parse(value: String): OutputFormat = value.trim.toLowerCase(Locale.ROOT) match
      case "text" => Text
      case "json" => Json
      case other => throw IllegalArgumentException(s"Unknown output format '$other' (expected text|json)")

  /** Client type for `--server`, determining how interactive commands and setup prompt the user. */
  enum Client:
    /** An editor extension with its own panels for models, providers, skills, and settings. */
    case Panels
    /** An interactive terminal client that renders server-driven menus and prompts. */
    case Menus
    /** A non-interactive or piped terminal client: no menus and no session persistence. */
    case Plain

  object Client:
    def parse(value: String): Client = values.find(_.toString.equalsIgnoreCase(value.trim)).getOrElse:
      throw IllegalArgumentException(s"Unknown client '$value' (expected panels|menus|plain)")

  final case class Args(
    config: Option[Path] = None,
    cwd: Path = LauncherEnvironment.workingDirectory(),
    model: Option[String] = None,
    mode: Option[Mode] = None,
    prompt: Option[String] = None,
    images: List[Path] = Nil,
    output: OutputFormat = OutputFormat.Text,
    server: Boolean = false,
    client: Client = Client.Panels,
    approveAll: Boolean = false,
    autoReject: Option[Int] = None,
    init: Boolean = false,
    initGlobal: Boolean = false,
    help: Boolean = false,
    version: Boolean = false,
  ):
    def outputJson: Boolean = output == OutputFormat.Json

  /** Parse first, then resolve paths once. In particular, `-c extra.json -C
    * project` and `-C project -c extra.json` have identical meaning. */
  def parse(arguments: List[String], initial: Args = Args()): Args =
    val raw = parseRaw(arguments, initial)
    val base = initial.cwd.toAbsolutePath.nn.normalize.nn
    val cwd = resolve(base, raw.cwd)
    raw.copy(cwd = cwd, config = raw.config.map(resolve(cwd, _)), images = raw.images.map(resolve(cwd, _)))

  @tailrec private def parseRaw(arguments: List[String], current: Args): Args = arguments match
    case Nil => current
    case ("-c" | "--config") :: value :: rest =>
      parseRaw(rest, current.copy(config = Some(PlatformPath.parse(value))))
    case ("-C" | "--cwd") :: value :: rest =>
      parseRaw(rest, current.copy(cwd = PlatformPath.parse(value)))
    case ("-m" | "--model") :: value :: rest => parseRaw(rest, current.copy(model = Some(value)))
    case ("-p" | "--prompt") :: value :: rest => parseRaw(rest, current.copy(prompt = Some(value)))
    case ("-i" | "--image") :: value :: rest =>
      parseRaw(rest, current.copy(images = current.images :+ PlatformPath.parse(value)))
    case "--mode" :: value :: rest => parseRaw(rest, current.copy(mode = Some(Mode.parse(value))))
    case "--output" :: value :: rest => parseRaw(rest, current.copy(output = OutputFormat.parse(value)))
    case "--client" :: value :: rest => parseRaw(rest, current.copy(client = Client.parse(value)))
    case ("--server" | "--ide") :: rest => parseRaw(rest, current.copy(server = true))
    case "--approve-all" :: rest => parseRaw(rest, current.copy(approveAll = true))
    case "--auto-reject" :: value :: rest if !value.startsWith("-") || (value.length > 1 && value.charAt(1).isDigit) =>
      parseRaw(rest, current.copy(autoReject = Some(parseAutoReject(value))))
    case "--auto-reject" :: rest => parseRaw(rest, current.copy(autoReject = Some(0)))
    case arg :: rest if arg.startsWith("--auto-reject=") =>
      parseRaw(rest, current.copy(autoReject = Some(parseAutoReject(arg.substring("--auto-reject=".length)))))
    case "--init" :: rest => parseRaw(rest, current.copy(init = true))
    case "--init-global" :: rest => parseRaw(rest, current.copy(initGlobal = true))
    case ("-h" | "--help") :: rest => parseRaw(rest, current.copy(help = true))
    case ("-v" | "--version") :: rest => parseRaw(rest, current.copy(version = true))
    case flag :: Nil if CommandLine.FlagsWithValues(flag) =>
      throw IllegalArgumentException(s"$flag requires a value (try --help)")
    case arg :: rest =>
      CommandLine.splitLongOption(arg) match
        case Some((flag, value)) => parseRaw(flag :: value :: rest, current)
        case None => throw IllegalArgumentException(s"Unknown argument: $arg (try --help)")

  private def parseAutoReject(value: String): Int =
    val range = ConfigValidation.AutoRejectSeconds
    value.trim.toIntOption match
      case Some(n) if range.contains(n) => n
      case Some(n) =>
        throw IllegalArgumentException(s"--auto-reject must be from ${range.start} to ${range.end} seconds (was $n)")
      case None =>
        throw IllegalArgumentException(
          s"--auto-reject expects an integer number of seconds (${range.start} to ${range.end}), not '$value'"
        )

  private def resolve(base: Path, value: Path): Path =
    (if value.isAbsolute then value else base.resolve(value).nn).normalize.nn

  /** Validate paths only for actions that use them, so `--help` and
    * `--version` remain available from a deleted working directory. */
  def validate(args: Args): Args =
    if !args.help && !args.version then
      args.autoReject.foreach: seconds =>
        val range = ConfigValidation.AutoRejectSeconds
        if !range.contains(seconds) then
          throw IllegalArgumentException(
            s"--auto-reject must be from ${range.start} to ${range.end} seconds (was $seconds)"
          )
      if args.autoReject.isDefined && args.approveAll then
        throw IllegalArgumentException("--auto-reject and --approve-all conflict; pick one")
      if !args.initGlobal then
        if !Files.exists(args.cwd) then
          throw IllegalArgumentException(s"Working directory does not exist: ${args.cwd}")
        if !Files.isDirectory(args.cwd) then
          throw IllegalArgumentException(s"Working directory is not a directory: ${args.cwd}")
      if args.prompt.exists(_.trim.isEmpty) then throw IllegalArgumentException("-p needs a request (try --help)")
      if args.init && args.initGlobal then
        throw IllegalArgumentException("--init and --init-global cannot be used together (try --help)")
      if (args.init || args.initGlobal) && args.prompt.isDefined then
        throw IllegalArgumentException("--init / --init-global cannot be used with -p / --prompt (try --help)")
      if args.server && args.prompt.isDefined && args.client == Client.Panels then
        throw IllegalArgumentException("--server cannot be used with -p / --prompt (try --help)")
      if args.server && args.outputJson then
        throw IllegalArgumentException("--server cannot be used with --output json (try --help)")
      if args.server && (args.init || args.initGlobal) then
        throw IllegalArgumentException("--server cannot be used with --init or --init-global (try --help)")
      if args.server && args.client == Client.Panels && args.autoReject.isDefined then
        throw IllegalArgumentException("--ide / --server (panels) cannot be used with --auto-reject (try --help)")
      if args.outputJson && args.prompt.isEmpty then
        throw IllegalArgumentException("--output json requires -p / --prompt (try --help)")
      if args.images.nonEmpty then
        if args.server && args.prompt.isEmpty then
          throw IllegalArgumentException("-i / --image cannot be used with --server (try --help)")
        if args.init || args.initGlobal then
          throw IllegalArgumentException("-i / --image cannot be used with --init or --init-global (try --help)")
        if args.images.size > Images.MaxImagesPerMessage then
          throw IllegalArgumentException(
            s"Too many images (${args.images.size}); at most ${Images.MaxImagesPerMessage} allowed"
          )
        args.images.foreach: image =>
          if !Files.exists(image) then throw IllegalArgumentException(s"Image file does not exist: $image")
          if !Files.isRegularFile(image) then
            throw IllegalArgumentException(s"Image path is not a regular file: $image")
      if !args.init && !args.initGlobal then
        args.config.foreach: config =>
          if !Files.exists(config) then throw IllegalArgumentException(s"Config file does not exist: $config")
          if !Files.isRegularFile(config) then
            throw IllegalArgumentException(s"Config path is not a regular file: $config")
    args
