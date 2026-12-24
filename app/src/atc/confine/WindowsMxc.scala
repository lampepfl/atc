package atc.confine

import atc.{ProcessEnvironment, Threads}
import atc.confine.SandboxPlan.{Level, Restriction, Target}
import atc.perms.{Policy, ScopeId}
import atc.platform.{Platform, PlatformPath, WindowsExecutable}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path, Paths}
import java.util.{Base64, Locale}
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Windows 11: Microsoft's native MXC executor, using the stable 1.0 request contract.
  * Each launch selects ProcessContainer explicitly and probes the exact policy. Neither
  * an AppContainer fallback nor host ACL changes are accepted. The executor owns a
  * kill-on-close job, so its lifetime also bounds the command's descendants. */
private[atc] object WindowsMxc:
  val NetworkUnavailable =
    "Access denied: Windows MXC cannot yet run withNetwork commands with ATC's strict host-loopback policy. " +
      "Use the HTTP API in full mode; isolate and read-only commands remain offline."

  private val ConfigVariable = "MXC_CONFIG_BASE64"
  // Windows limits each environment value to 32,767 UTF-16 characters.
  private val MaxConfigChars = 30_000
  private val MaxProbeBytes = 65_536
  private val BootstrapVariables = List("SystemRoot", "SystemDrive", "windir", "LOCALAPPDATA", "TEMP", "TMP")

  private def bootstrap: Map[String, String] =
    val env = BootstrapVariables.flatMap(name => ProcessEnvironment.get(name).filter(_.nonEmpty).map(name -> _)).toMap
    if Platform.isWindows then
      for name <- List("SystemRoot", "SystemDrive", "LOCALAPPDATA") do
        if !env.contains(name) then
          throw IllegalStateException(s"Windows MXC requires the host's $name environment value")
    env

  private def systemPaths: List[Path] =
    List("SystemRoot", "ProgramFiles", "ProgramFiles(x86)").flatMap(ProcessEnvironment.get)
      .map(Paths.get(_).nn).filter(Files.isDirectory(_)).map(PlatformPath.canonical).distinct

  def sandbox(executor: Path): CommandSandbox = new WindowsSandbox(executor)

  private final class WindowsSandbox(executor: Path) extends CommandSandbox:
    def confined: Boolean = true
    def describe: String = "sandboxed with Windows MXC"
    override def notice: Option[String] = Some("sandboxed with Windows MXC; networked commands are unavailable")
    override def evaluator(java: Path, readable: List[Path]): Option[CommandSandbox.EvaluatorLaunch] =
      Some(CommandSandbox.EvaluatorLaunch(
        Nil,
        stage =>
          val request = evaluatorRequest(stage, readable)
          requireSupport(executor, request)
          wrap(executor, stage, request)
          stage.start().nn,
      ))
    def prepare(
      stages: List[ProcessBuilder],
      policy: Policy,
      scope: ScopeId,
      network: Option[ScopeId],
      writable: Boolean,
      cwd: Path,
      line: String,
    ): CommandSandbox.Launch =
      // MXC's identity-less proxy mode opens host loopback in both directions. ATC
      // cannot offer that as an outbound-only Network capability.
      if network.nonEmpty then throw SecurityException(NetworkUnavailable)
      val sandboxPlan = CommandSandbox.plan(policy, scope, network, writable, cwd)
      val tmp = PlatformPath.canonical(Files.createTempDirectory("atc-command-").nn)
      var requests = List.empty[ujson.Obj]
      CommandSandbox.prepared(
        builders =>
          requests.foreach(requireSupport(executor, _))
          CommandSandbox.startHere(builders)
        ,
        CommandSandbox.deleteTreeQuietly(tmp),
      ):
        requests = stages.map: stage =>
          val cache = sandboxPlan.cache.getOrElse(tmp.resolve("cache").nn)
          CommandSandbox.configure(stage, Nil, tmp.toString, cache, None, readOnly = !writable)
          CommandSandbox.appendOption(stage.environment().nn, "JAVA_TOOL_OPTIONS", s"\"-Djava.io.tmpdir=$tmp\"")
          val req = commandRequest(stage, sandboxPlan, tmp)
          wrap(executor, stage, req)
          req

  def detect(): Either[String, Path] =
    val configured = ProcessEnvironment.get("ATC_MXC_EXEC").filter(_.nonEmpty)
    configured.foreach: value =>
      if !Paths.get(value).nn.isAbsolute then
        throw IllegalArgumentException("ATC_MXC_EXEC must be an absolute path")
    try
      val executor = configured match
        case Some(value) => Paths.get(value).nn
        case None => Paths.get(WindowsExecutable.resolve(List("wxc-exec.exe"), PlatformPath.userHome).head).nn
      if !Files.isRegularFile(executor) || !executor.toString.toLowerCase(Locale.ROOT).endsWith(".exe") then
        Left("ATC_MXC_EXEC must name Microsoft's wxc-exec.exe")
      else
        val javaHome = PlatformPath.canonical(Paths.get(System.getProperty("java.home")).nn)
        val stage = ProcessBuilder(javaHome.resolve("bin/java.exe").toString, "-version").directory(javaHome.toFile).nn
        stage.environment().nn.clear()
        probe(executor, evaluatorRequest(stage, List(javaHome))).map(_ => executor)
    catch
      case NonFatal(_) =>
        Left("Windows MXC is unavailable: install wxc-exec.exe on PATH or set ATC_MXC_EXEC to its absolute path")

  /** Keep logical restrictions while filtering grants; emit only existing paths because
    * native PSEC rejects missing entries. Like Linux, masks cover paths present at launch. */
  def filesystem(plan: SandboxPlan, tmp: Path): ujson.Obj =
    val exact = plan.restrictions.collect { case Restriction(level, Target.Exact(path)) => (level, path) }
    val restrictions = (exact ++ SandboxPlan.masks(plan)).distinct
    val hidden = restrictions.collect { case (level, path) if level != Level.ReadOnly => path }
    val readOnly = restrictions.collect { case (Level.ReadOnly, path) => path }
    def under(path: Path, roots: List[Path]) = roots.exists(PlatformPath.within(path, _))
    val requestedWrites = (plan.writable ++ plan.cache ++ plan.locks :+ tmp).distinct
    val writes = requestedWrites.filter(existing).filterNot(path => under(path, hidden ++ readOnly))
    if writes.exists(_.getParent == null) then
      throw SecurityException("Access denied: Windows MXC writable grants must name a directory below a volume root")
    val granted = (plan.readable ++ plan.toolchain ++ systemPaths ++ requestedWrites).distinct
    val reads = granted.filter(existing)
      .filterNot(path => under(path, hidden) || under(path, writes))
    val restrictedReads = readOnly.filter(path => existing(path) && under(path, granted) && !under(path, hidden))
    filePolicy((reads ++ restrictedReads).distinct, writes, hidden.filter(existing))

  private def existing(path: Path): Boolean = Files.exists(path, LinkOption.NOFOLLOW_LINKS)

  /** An explicit deny on each volume also removes implicit ALL_APPLICATION_PACKAGES
    * access. More-specific grants reopen only the roots in this request. */
  private def filePolicy(reads: List[Path], writes: List[Path], hidden: List[Path]): ujson.Obj =
    val volumes = java.nio.file.FileSystems.getDefault.nn.getRootDirectories.nn.asScala.toList
      .filterNot(root => reads.exists(path => PlatformPath.within(root, path)))
    def paths(values: List[Path]) = ujson.Arr.from(values.distinct.map(_.toString))
    ujson.Obj(
      "readonlyPaths" -> paths(reads),
      "readwritePaths" -> paths(writes),
      "deniedPaths" -> paths(volumes ++ hidden),
    )

  def commandRequest(stage: ProcessBuilder, plan: SandboxPlan, tmp: Path): ujson.Obj =
    if plan.network then throw SecurityException(NetworkUnavailable)
    val env = childEnvironment(stage)
    putEnv(env, "TEMP", tmp.toString)
    putEnv(env, "TMP", tmp.toString)
    request(stage, filesystem(plan, tmp), env)

  def evaluatorRequest(stage: ProcessBuilder, readable: List[Path]): ujson.Obj =
    request(stage, filePolicy((readable ++ systemPaths).distinct, Nil, Nil), childEnvironment(stage))

  /** Deduplicate environment keys case-insensitively while preserving original key casing
    * (so Java `System.getenv`, Go `os.Environ`, and MSYS2 tools see `Path`, `SystemRoot`, etc.). */
  private def putEnv(env: scala.collection.mutable.LinkedHashMap[String, String], name: String, value: String): Unit =
    val existing = env.keysIterator.find(_.equalsIgnoreCase(name))
    existing.foreach(env.remove)
    env(name) = value

  private def childEnvironment(stage: ProcessBuilder): scala.collection.mutable.LinkedHashMap[String, String] =
    val env = scala.collection.mutable.LinkedHashMap.empty[String, String]
    for (name, value) <- stage.environment().nn.asScala do putEnv(env, name, value)
    // These are host bootstrap values, not command-controlled paths. A nonempty explicit
    // environment also prevents MXC from substituting the user's profile environment.
    for (name, value) <- bootstrap if !name.equalsIgnoreCase("TEMP") && !name.equalsIgnoreCase("TMP") do
      putEnv(env, name, value)
    env.keysIterator.toList
      .filter(k => k.equalsIgnoreCase(ConfigVariable) || k.equalsIgnoreCase("ATC_MXC_EXEC"))
      .foreach(env.remove)
    env

  private def request(stage: ProcessBuilder, filesystem: ujson.Obj, env: collection.Map[String, String]): ujson.Obj =
    val cwd = Option(stage.directory()).getOrElse(throw IllegalArgumentException("MXC requires a working directory"))
    ujson.Obj(
      "version" -> "1.0.0",
      "containment" -> "processcontainer",
      "lifecycle" -> ujson.Obj("destroyOnExit" -> true, "preservePolicy" -> false),
      "process" -> ujson.Obj(
        "commandLine" -> commandLine(stage.command().nn.asScala.toList),
        "cwd" -> cwd.toString,
        "env" -> ujson.Arr.from(env.toList.sortBy(_._1).map((name, value) => s"$name=$value")),
        "inheritDefaultEnv" -> false,
      ),
      "filesystem" -> filesystem,
      "network" -> ujson.Obj(
        "egress" -> ujson.Obj("default" -> "deny"),
        "ingress" -> ujson.Obj("default" -> "deny", "hostLoopback" -> "deny"),
      ),
      // PowerShell and the JVM load user32. Keep Win32k available, while blocking
      // clipboard and input injection separately; programs can still open windows.
      "ui" -> ujson.Obj("disable" -> false, "clipboard" -> "none", "injection" -> false),
    )

  /** No host shell parses the payload. Native programs use CRT argument quoting; batch
    * files use cmd's separate grammar, with expansion and embedded quotes refused. */
  def commandLine(argv: List[String]): String =
    require(argv.nonEmpty && argv.forall(!_.contains('\u0000')), "invalid Windows command")
    val program = argv.head.replace('\\', '/').split('/').lastOption.getOrElse("").toLowerCase(Locale.ROOT)
    if program.endsWith(".cmd") || program.endsWith(".bat") then
      if argv.exists(_.exists(ch => "%!\r\n\"".contains(ch))) then
        throw IllegalArgumentException("Unsafe Windows batch argument: quotes, %, ! and line breaks are not supported")
      val cmd = Paths.get(ProcessEnvironment.get("SystemRoot").getOrElse("C:\\Windows"), "System32", "cmd.exe").nn
      quote(cmd.toString) + " /d /v:off /s /c \"" + argv.map(arg => "\"" + arg + "\"").mkString(" ") + "\""
    else if (program == "cmd.exe" || program == "cmd") && argv.length >= 3 &&
      Set("/c", "/k")(argv(argv.length - 2).toLowerCase(Locale.ROOT))
    then
      val flags = argv.drop(1).dropRight(2).map(_.toLowerCase(Locale.ROOT))
      val prefix =
        if flags.contains("/s") then argv.init.map(quote)
        else (argv.head :: "/s" :: argv.drop(1).init).map(quote)
      prefix.mkString(" ") + " \"" + argv.last + "\""
    else argv.map(quote).mkString(" ")

  private def quote(arg: String): String =
    if arg.nonEmpty && !arg.exists(ch => ch.isWhitespace || ch == '"') then return arg
    val out = StringBuilder("\"")
    var slashes = 0
    for ch <- arg do
      if ch == '\\' then slashes += 1
      else
        out.append("\\" * (if ch == '"' then 2 * slashes + 1 else slashes))
        out.append(ch)
        slashes = 0
    out.append("\\" * (2 * slashes)).append('"').toString

  def requireSupport(executor: Path, request: ujson.Obj): Unit =
    probe(executor, request).left.foreach(reason => throw SecurityException(s"Windows MXC refused the policy: $reason"))

  /** Preserve pipes and redirections. The child cwd is in the request; the trusted
    * executor starts beside its binary so workspace DLLs cannot enter its search path.
    * Its bootstrap environment is separate from the serialized child environment. */
  def wrap(executor: Path, stage: ProcessBuilder, request: ujson.Obj): Unit =
    val encoded = Base64.getEncoder.nn.encodeToString(ujson.write(request).getBytes(UTF_8)).nn
    if encoded.length > MaxConfigChars then
      throw SecurityException("Windows MXC policy and command exceed the environment transport limit; nothing was run")
    stage.command(List(executor.toString, "--config-env").asJava)
    stage.directory(executor.toAbsolutePath.nn.getParent.nn.toFile)
    val env = stage.environment().nn
    env.clear()
    env.putAll(bootstrap.asJava)
    env.put(ConfigVariable, encoded)

  private[atc] def probe(executor: Path, request: ujson.Obj): Either[String, Unit] =
    try
      val builder = ProcessBuilder().directory(executor.toAbsolutePath.nn.getParent.nn.toFile).nn
      wrap(executor, builder, request)
      // ProcessBuilder retains the list passed to command; a Scala List's Java view
      // cannot be appended to. Keep diagnostics out of the JSON response as well.
      builder.command((builder.command().nn.asScala.toList :+ "--probe").asJava)
      val process = builder.redirectError(ProcessBuilder.Redirect.DISCARD).start().nn
      process.getOutputStream.nn.close()
      val timedOut = AtomicBoolean(false)
      val timer = Threads.startVirtual("atc-mxc-probe"): () =>
        try
          Thread.sleep(10_000)
          timedOut.set(true)
          process.destroyForcibly()
          ()
        catch case _: InterruptedException => ()
      try
        val bytes = process.getInputStream.nn.readNBytes(MaxProbeBytes + 1).nn
        if timedOut.get() then Left("capability probe timed out")
        else if bytes.length > MaxProbeBytes then Left("capability probe output was too large")
        else if !process.waitFor(10, TimeUnit.SECONDS) then Left("capability probe timed out")
        else if timedOut.get() then Left("capability probe timed out")
        else if process.exitValue() != 0 then Left(s"capability probe exited with code ${process.exitValue()}")
        else probeRefusal(ujson.read(String(bytes, UTF_8))).toLeft(())
      finally
        timer.interrupt()
        if process.isAlive then process.destroyForcibly()
        process.getInputStream.nn.close()
    catch
      case e: SecurityException => Left(Option(e.getMessage).getOrElse(e.toString))
      case e: java.io.IOException => Left(s"could not start or read the MXC capability probe: ${e.getMessage}")
      case NonFatal(_) =>
        Left("could not obtain a valid MXC capability probe (Windows 11 with native PSEC is required)")

  private[atc] def probeRefusal(result: ujson.Value): Option[String] =
    def flag(value: ujson.Value, name: String) = value.objOpt.flatMap(_.get(name)).flatMap(_.boolOpt).contains(true)
    val error = result.objOpt.flatMap(_.get("error")).flatMap(_.strOpt).filter(_.nonEmpty)
    val tier = result.objOpt.flatMap(_.get("tier")).flatMap(_.strOpt)
    val facts = result.objOpt.flatMap(_.get("probes")).getOrElse(ujson.Null)
    val ui = facts.objOpt.flatMap(_.get("uiCapabilities")).getOrElse(ujson.Null)
    error.orElse:
      if tier != Some("base-container") then Some("native BaseContainer is unavailable")
      else if flag(result, "needsDaclAugmentation") then Some("host ACL changes would be required")
      else if !flag(facts, "baseContainerSupportsDenyPaths") then Some("denied paths are unsupported")
      else if !List("canBlockClipboardRead", "canBlockClipboardWrite", "canBlockInputInjection").forall(flag(ui, _))
      then
        Some("clipboard and input restrictions are unsupported")
      else None
