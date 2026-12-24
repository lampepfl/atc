package atc.confine

import atc.{ProcessEnvironment, Threads}
import atc.perms.{Policy, ScopeId}
import atc.platform.{OwnerOnlyFiles, Platform, PlatformPath}

import java.nio.file.{Path, Paths}
import java.util.Locale
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** How the commands the agent runs are confined: under Seatbelt on macOS,
  * bubblewrap on Linux, MXC on Windows, or not at all. The `osSandbox` setting chooses
  * between confining when the platform can (`auto`), refusing commands when it
  * cannot (`required`) and not confining (`off`). */
abstract class CommandSandbox private[confine] ():
  /** Whether commands run confined. */
  def confined: Boolean

  /** One line for the banner: how commands run. */
  def describe: String

  /** What the banner should warn about, if anything. */
  def notice: Option[String] = Option.unless(confined)(describe)

  /** How to run the evaluator process confined, reading only `readable` (the JDK and ATC's
    * classes) besides the system's libraries; `None` where there is no OS sandbox. */
  def evaluator(java: Path, readable: List[Path]): Option[CommandSandbox.EvaluatorLaunch] = None

  /** Rewrite each stage of `line` to run confined, and return how to start the stages
    * and what to clean up after the process tree has exited. `scope` is the file
    * system capability's scope, `network` the scope of the `Network` a `withNetwork`
    * block lent the command (none: no network), and `writable` whether it may write
    * where the file system may, or only its temporary directory. */
  def prepare(
    stages: List[ProcessBuilder],
    policy: Policy,
    scope: ScopeId,
    network: Option[ScopeId],
    writable: Boolean,
    cwd: Path,
    line: String
  ): CommandSandbox.Launch

object CommandSandbox:
  final case class Launch(start: List[ProcessBuilder] => List[java.lang.Process], cleanup: () => Unit)

  /** The command line prefix of the evaluator process and how to start it. */
  final case class EvaluatorLaunch(prefix: List[String], start: ProcessBuilder => java.lang.Process)

  /** Starts the stages on the calling thread, as ProcessBuilder does. */
  val startHere: List[ProcessBuilder] => List[java.lang.Process] = stages =>
    if stages.lengthIs == 1 then List(stages.head.start().nn)
    else ProcessBuilder.startPipeline(stages.asJava).nn.asScala.toList

  /** Commands run as they are, with the user's authority. */
  final class Unconfined(reason: String) extends CommandSandbox:
    def confined: Boolean = false
    def describe: String = s"off ($reason): commands run with your privileges and the REPL runs inside ATC"
    def prepare(
      stages: List[ProcessBuilder],
      policy: Policy,
      scope: ScopeId,
      network: Option[ScopeId],
      writable: Boolean,
      cwd: Path,
      line: String,
    ): Launch =
      Launch(startHere, () => ())

  /** `required` without a usable sandbox: every command is refused. */
  final class Refusing(reason: String) extends CommandSandbox:
    def confined: Boolean = false
    def describe: String = s"required but $reason: commands and the REPL are refused"
    def prepare(
      stages: List[ProcessBuilder],
      policy: Policy,
      scope: ScopeId,
      network: Option[ScopeId],
      writable: Boolean,
      cwd: Path,
      line: String,
    ): Launch =
      throw SecurityException(
        s"Access denied: commands must run in the OS sandbox (\"osSandbox\": \"required\"), but $reason. Tell the user."
      )

  /** The sandbox the setting asks for, as far as this platform provides it. */
  def detect(setting: String): CommandSandbox = detect(setting, None)

  /** `mirror` (isolate mode's copy and the project it copies): commands see the copy at the
    * project's path as well, where the backend can show a directory at another path (Linux). */
  def detect(setting: String, mirror: Option[(Path, Path)]): CommandSandbox =
    lazy val backend: Either[String, CommandSandbox] =
      if Platform.isMac then Either.cond(Seatbelt.available, Seatbelt.sandbox(), "sandbox-exec cannot run here")
      else if Platform.isWindows then WindowsMxc.detect().map(WindowsMxc.sandbox)
      else
        Either.cond(
          Bubblewrap.available,
          Bubblewrap.sandbox(Bubblewrap.socat, mirror),
          "bubblewrap is missing or user namespaces are off"
        )
    Setting.parse(setting) match
      case Setting.Off => Unconfined("the osSandbox setting is off")
      case Setting.Auto => backend.fold(Unconfined(_), identity)
      case Setting.Required => backend.fold(Refusing(_), identity)

  /** The values of `osSandbox`, from least to most strict. */
  enum Setting(val label: String):
    case Off extends Setting("off")
    case Auto extends Setting("auto")
    case Required extends Setting("required")

  object Setting:
    def parse(value: String): Setting =
      values.find(_.label == value.trim.toLowerCase(Locale.ROOT)).getOrElse(
        throw IllegalArgumentException(s"Unknown osSandbox '$value' (expected auto|required|off)")
      )

  /** Variables removed from every confined command: they point at user agents/daemons or
    * inherited proxy endpoints outside the sandbox. */
  private val AgentVariables = Set(
    "SSH_AUTH_SOCK",
    "GPG_AGENT_INFO",
    "DOCKER_HOST",
    "DOCKER_CERT_PATH",
    "DOCKER_TLS_VERIFY",
    "DBUS_SESSION_BUS_ADDRESS",
    "XDG_RUNTIME_DIR",
    "KRB5CCNAME",
    "KUBECONFIG",
  )

  private val ProxyVariables = Set("HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "NO_PROXY")

  private[confine] def home: Path = PlatformPath.canonical(PlatformPath.userHome)

  /** Bounded availability probe for Unix sandbox binaries: kills the probe process on timeout. */
  private[confine] def probeCommand(command: List[String], timeoutSeconds: Long = 10L): Boolean =
    try
      val process = ProcessBuilder(command.asJava).redirectErrorStream(true).start().nn
      val drain = Threads.startVirtual("atc-sandbox-probe"): () =>
        try process.getInputStream.nn.readAllBytes()
        catch case NonFatal(_) => ()
      try
        val finished = process.waitFor(timeoutSeconds, TimeUnit.SECONDS)
        if !finished then
          process.destroyForcibly()
          false
        else process.exitValue == 0
      finally
        if process.isAlive then process.destroyForcibly()
        drain.interrupt()
    catch case NonFatal(_) => false

  /** A directory the sandbox owns, where tools keep caches between commands. In isolate mode
    * it lies beside the copy, since commands there change nothing else; a command that may
    * not write gets none. */
  private def cacheDir(isolateCopy: Option[Path], writable: Boolean): Option[Path] =
    Option.when(writable):
      val dir = isolateCopy match
        case Some(copy) => copy.resolveSibling(s"${copy.getFileName}.cache").nn
        case None =>
          val base =
            if Platform.isMac then home.resolve("Library/Caches").nn
            else if Platform.isWindows then
              ProcessEnvironment.get("LOCALAPPDATA")
                .filter(_.nonEmpty)
                .map(Paths.get(_).nn)
                .filter(_.isAbsolute)
                .getOrElse(home.resolve("AppData/Local"))
            else
              ProcessEnvironment.get("XDG_CACHE_HOME")
                .filter(_.nonEmpty)
                .map(Paths.get(_).nn)
                .filter(_.isAbsolute)
                .getOrElse(home.resolve(".cache"))
          base.resolve("atc-sandbox").nn
      OwnerOnlyFiles.createDirectories(dir)
      PlatformPath.canonical(dir)

  private[confine] def plan(
    policy: Policy,
    scope: ScopeId,
    network: Option[ScopeId],
    writable: Boolean,
    cwd: Path,
  ): SandboxPlan =
    val isolateCopy = policy.copyRoot
    val cache = cacheDir(isolateCopy, writable)
    SandboxPlan(
      policy,
      scope,
      PlatformPath.canonical(cwd),
      home,
      network.isDefined,
      writable,
      cache,
      sealedBlock = policy.sealedScope(scope),
      isolateCopy = isolateCopy,
    )

  /** Settings that keep common tools inside their temporary directory and `cache`, and send
    * their traffic to the proxy at `proxy` (`127.0.0.1:port`) when the command may use the
    * network. */
  private[atc] def configure(
    stage: ProcessBuilder,
    command: List[String],
    tmp: String,
    cache: Path,
    proxy: Option[Int],
    readOnly: Boolean,
  ): Unit =
    stage.command((command ++ stage.command().nn.asScala).asJava)
    val environment = stage.environment().nn
    val removeKeys = environment.keySet().nn.asScala.toList.filter: k =>
      val upper = k.toUpperCase(Locale.ROOT)
      AgentVariables.contains(upper) || (proxy.isEmpty && ProxyVariables.contains(upper))
    removeKeys.foreach(environment.remove)
    // A read-only command cannot read the user's git configuration; git would stop at it.
    if readOnly then environment.put("GIT_CONFIG_GLOBAL", Platform.nullDevice.toString)
    environment.put("TMPDIR", tmp)
    environment.put("TMPPREFIX", s"$tmp/zsh")
    environment.put("MPLCONFIGDIR", cache.resolve("matplotlib").toString)
    environment.put("UV_CACHE_DIR", cache.resolve("uv").toString)
    val staging = cache.resolve("sbt-staging").toString
    val stagingOpt =
      if staging.exists(_.isWhitespace) then s"\"-Dsbt.global.staging=$staging\""
      else s"-Dsbt.global.staging=$staging"
    appendOption(environment, "SBT_OPTS", s"$stagingOpt -Dsbt.server.forcestart=true")
    for port <- proxy do
      val url = s"http://127.0.0.1:$port"
      for name <- List("HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY") do
        environment.put(name, url)
        environment.put(name.toLowerCase(Locale.ROOT), url)
      environment.put("NO_PROXY", "localhost,127.0.0.1,::1")
      environment.put("no_proxy", "localhost,127.0.0.1,::1")
      // The JVM ignores the variables above; its proxy comes from system properties.
      appendOption(
        environment,
        "JAVA_TOOL_OPTIONS",
        s"-Dhttp.proxyHost=127.0.0.1 -Dhttp.proxyPort=$port -Dhttps.proxyHost=127.0.0.1 -Dhttps.proxyPort=$port " +
          "-Dhttp.nonProxyHosts=localhost|127.0.0.1",
      )

  private[confine] def appendOption(environment: java.util.Map[String, String], name: String, value: String): Unit =
    environment.put(name, Option(environment.get(name)).fold(value)(existing => s"$existing $value"))

  /** Transfer resource ownership to the launch only after all stages are ready. */
  private[confine] def prepared(
    start: List[ProcessBuilder] => List[java.lang.Process],
    cleanup: => Unit,
  )(setup: => Unit): Launch =
    try
      setup
      Launch(start, () => cleanup)
    catch
      case e: Throwable =>
        cleanup
        throw e

  private[confine] def deleteTreeQuietly(root: Path): Unit =
    try PlatformPath.deleteTree(root)
    catch case NonFatal(_) => ()
