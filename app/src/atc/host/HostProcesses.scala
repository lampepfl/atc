package atc.host

import atc.{ProcessEnvironment, ScalaSource, TextFiles}
import atc.concurrent.Locks.withLock
import atc.concurrent.StateRef
import atc.confine.CommandSandbox
import atc.lib.*
import atc.perms.{GlobMatcher, ScopeId}
import atc.platform.{Platform, WindowsExecutable}

import java.lang.ProcessBuilder.Redirect
import java.nio.file.Path
import java.util.Locale
import java.util.concurrent.CountDownLatch
import java.util.concurrent.locks.ReentrantLock
import scala.collection.immutable.VectorMap
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Command execution and spawned-process lifecycle supplied by [[Host]].
  *
  * This implementation module is compiled outside capture checking, so its
  * erased override signatures use plain capability types. The agent-facing
  * [[atc.lib.Interface]] contract requires full `Exec^` and `FileSystem^` for
  * `exec`, `execOutput`, and `spawn`.
  */
private[host] trait HostProcesses:
  self: Host =>

  def requestExec[T](commands: Iterable[String])(op: Exec ?=> T)(using UserIO, Exec): T =
    requestExec(commands, "")(op)

  def requestExec[T](commands: Iterable[String], reason: String)(op: Exec ?=> T)(using user: UserIO, parent: Exec): T =
    inScope(policy.requestExec(scopeOf(parent), commands.toList, reason))(id =>
      op(using ExecImpl(id, envOf(parent), networkOf(parent)))
    )

  def requestExec[T](commands: Iterable[String], env: Map[String, String])(op: Exec ?=> T)(using
    UserIO,
    Exec
  ): T =
    requestExec(commands, "", env)(op)

  def requestExec[T](commands: Iterable[String], reason: String, env: Map[String, String])(op: Exec ?=> T)(using
    user: UserIO,
    parent: Exec
  ): T =
    validateVariables(env, "requestExec")
    val stages = commands.toList.map(_.trim).filter(_.nonEmpty).distinct.sorted
    require(
      !stages.exists(GlobMatcher.startsWithAssignment),
      "Pass environment overrides in env, not in command patterns"
    )
    val variables = withVariables(envOf(parent), env).toList.sorted
    if !policy.mode.allowsExec then
      throw SecurityException(s"Access denied: the sandbox is in ${policy.mode.label} mode; commands cannot be run")
    checkEnvDenials(variables)
    policy.refuseDeniedCommands(commandLines(stages, variables))
    val requested = variables.filterNot((name, value) => policy.envPreapproved(name, value))
    require(
      !requested.exists(_._2.contains('*')),
      "An override containing a literal '*' must be pre-approved in the `env` configuration"
    )
    val scope = policy.requestExec(
      scopeOf(parent),
      commandLines(stages, requested),
      reason,
      requested.map(CommandLine.assignment),
      stages,
    )
    inScope(scope)(id => op(using ExecImpl(id, envOf(parent), networkOf(parent))))

  /** The block's capability keeps its parent's scope: it grants nothing, since every
    * command it runs is authorized with its variables at use (`authorizeCommands`). */
  def withEnv[T](vars: Map[String, String])(using parent: Exec)(op: Exec ?=> T): T =
    validateVariables(vars, "withEnv")
    op(using ExecImpl(scopeOf(parent), withVariables(envOf(parent), vars), networkOf(parent)))

  private def validateVariables(vars: Map[String, String], caller: String): Unit =
    for (name, value) <- vars do
      if !CommandLine.isVariableName(name) then
        throw IllegalArgumentException(
          s"$caller: ${ScalaSource.stringLiteral(name)} is not a variable name (letters, digits and _, not starting with a digit)"
        )
      if value.contains('\u0000') then throw IllegalArgumentException(s"$caller: the value of $name contains NUL")
    if Platform.isWindows then
      vars.keys.groupBy(_.toUpperCase(Locale.ROOT)).values.find(_.sizeIs > 1).foreach: names =>
        throw IllegalArgumentException(s"$caller: ${names.toList.sorted.mkString(" and ")} are one variable on Windows")

  def withNetwork[T](op: Exec ?=> T)(using ex: Exec, net: Network): T =
    if !policy.mode.allowsNetwork || policy.sealedScope(scopeOf(ex)) || policy.sealedScope(scopeOf(net)) then
      throw SecurityException("Access denied: commands cannot use the network in this scope")
    op(using ExecImpl(scopeOf(ex), envOf(ex), Some(scopeOf(net))))

  private def networkOf(ex: Exec): Option[ScopeId] = ex match
    case impl: ExecImpl => impl.network
    case _ => None

  private[host] def envOf(ex: Exec): Map[String, String] = ex match
    case impl: ExecImpl => impl.env
    case _ => Map.empty

  /** `vars` over `base`, where a name replaces any spelling of itself that Windows treats as equal. */
  private def withVariables(base: Map[String, String], vars: Map[String, String]): Map[String, String] =
    val kept =
      if Platform.isWindows then base.filterNot((name, _) => vars.keys.exists(_.equalsIgnoreCase(name)))
      else base
    kept ++ vars

  def exec(command: String)(using Exec, FileSystem): ProcessResult = exec(command, Nil, ExecOptions())

  def exec(command: String, options: ExecOptions)(using Exec, FileSystem): ProcessResult =
    exec(command, Nil, options)

  def exec(command: String, args: Seq[String])(using Exec, FileSystem): ProcessResult =
    exec(command, args, ExecOptions())

  def exec(command: String, args: Seq[String], workingDir: String)(using Exec, FileSystem): ProcessResult =
    exec(command, args, ExecOptions(workingDir = workingDir))

  /** A command line ready to start: parsed, authorized, and represented as one
    * `ProcessBuilder` per pipeline stage. Shared by `exec` and `spawn`. `sealedBlock`: started
    * in a `classified` block, whose output stays classified. */
  private final case class Prepared(
    pbs: List[ProcessBuilder],
    stageLines: List[String],
    line: String,
    rawLine: String,
    launch: CommandSandbox.Launch,
    sealedBlock: Boolean,
  )

  private def withArgs(command: String, args: Seq[String]): CommandLine.Pipeline =
    val pipeline = CommandLine.parsePipeline(command)
    if args.isEmpty then pipeline
    else if pipeline.isSimple then
      val stage = pipeline.stages.head
      pipeline.copy(stages = List(stage.copy(argv = stage.argv ++ args)))
    else
      throw IllegalArgumentException(
        "exec(command, args, ...): `command` must be one program when args are given; write a pipeline or redirection in the one-line form exec(\"...\")"
      )

  /** Confined, offline read-only and isolate commands may run any non-denied program. Overrides not pre-approved by `env` config also
    * need `NAME=value stage` permission, checked one assignment at a time. `denyEnv` and
    * `denyCommands` still see every override, including ones matching `env`. */
  private def authorizeCommands(
    pipeline: CommandLine.Pipeline,
    scope: ScopeId,
    env: List[(String, String)],
    anyProgram: Boolean,
    canRequest: Boolean = true,
  ): Unit =
    val stages = pipeline.stages.map(_.line)
    checkEnvDenials(env)
    checkCommandDenials(commandLines(stages, env))
    val needsApproval = env.filterNot((name, value) => policy.envPreapproved(name, value))
    val missing = commandLines(stages, needsApproval)
      .filterNot(line => (anyProgram && stages.contains(line)) || policy.commandAllowed(scope, line)).distinct
    if missing.nonEmpty then
      val listed = missing.map(line => s"'$line'").mkString(", ")
      val target =
        if pipeline.stages.lengthIs > 1 then s"stage${if missing.lengthIs > 1 then "s" else ""} $listed of the pipeline"
        else if missing.lengthIs == 1 then s"command $listed"
        else s"commands $listed"
      val verb = if missing.lengthIs == 1 then "matches" else "match"
      val missingSet = missing.toSet
      val missingAssignments = missing.flatMap(GlobMatcher.leadingAssignment).toSet
      val missingEnv =
        needsApproval.filter((name, value) => missingAssignments.contains(CommandLine.assignment(name, value)))
      val missingStages = stages.filter: stage =>
        missingSet.contains(stage) ||
          missingEnv.exists((name, value) => missingSet.contains(s"${CommandLine.assignment(name, value)} $stage"))
      val variables =
        if missingEnv.isEmpty then ""
        else " Each environment override not pre-approved by config needs `NAME=value command` permission."
      val literalStars = missingEnv.filter(_._2.contains('*')).map(_._1)
      val guidance =
        if literalStars.nonEmpty then
          s"Overrides containing a literal '*' (${literalStars.mkString(", ")}) cannot be requested interactively; " +
            "pre-approve them in the `env` configuration."
        else if !canRequest then
          "Pre-approve these environment overrides in the `env` configuration, or request them outside read-only/classified execution."
        else
          val patterns = missingStages.distinct.map(ScalaSource.stringLiteral).mkString(", ")
          val request =
            if missingEnv.isEmpty then s"requestExec(Set($patterns), reason)"
            else
              val overrides = missingEnv.map((name, value) =>
                s"${ScalaSource.stringLiteral(name)} -> ${ScalaSource.stringLiteral(value)}"
              ).mkString(", ")
              s"requestExec(Set($patterns), reason, env = Map($overrides))"
          s"Use $request { ... } to ask the user."
      throw SecurityException(s"Access denied: $target $verb no permitted pattern.$variables $guidance")

  private def commandLines(stages: List[String], vars: List[(String, String)]): List[String] =
    val assignments = vars.map(CommandLine.assignment)
    stages.flatMap(stage => stage :: assignments.map(a => s"$a $stage"))

  private def checkEnvDenials(vars: List[(String, String)]): Unit =
    for (name, _) <- vars; pattern <- policy.envDenied(name) do
      throw SecurityException(
        s"Access denied: overriding environment variable '$name' is refused by the configuration (denyEnv pattern '$pattern'). " +
          "It cannot be granted; do not retry it or work around it, tell the user instead."
      )

  private def checkCommandDenials(lines: List[String]): Unit =
    for line <- lines; pattern <- policy.commandDenied(line) do
      throw SecurityException(
        s"Access denied: command '$line' is refused by the configuration (denyCommands pattern '$pattern'). It cannot be granted; do not retry it or work around it, tell the user instead."
      )

  private def commandDirectory(path: String, fs: FileSystem): Path =
    val dir = canonical(path)
    requireReadable(scopeOf(fs), dir, "running a command in")
    dir

  private def inputRedirect(path: String, dir: Path, fs: FileSystem): Path =
    val input = canonicalFrom(dir, path)
    requireReadable(scopeOf(fs), input, "feeding a command from")
    input

  private def outputRedirect(path: String, dir: Path, fs: FileSystem): Path =
    val target = canonicalFrom(dir, path)
    requireWritable(scopeOf(fs), target, "redirecting a command's output to")
    ensureParent(target)
    target

  private def processBuilders(
    pipeline: CommandLine.Pipeline,
    dir: Path,
    env: Map[String, String]
  ): List[ProcessBuilder] =
    val keys = keyVariables()
    pipeline.stages.map: stage =>
      val builder = ProcessBuilder(Nil.asJava).directory(dir.toFile).nn
      val environment = builder.environment().nn
      ProcessEnvironment.configureChild(environment, keys, env)
      HostProcesses.refuseImplicitBareRepositories(environment)
      val argv = WindowsExecutable.resolve(stage.argv, dir, environment.asScala)
      builder.command(argv.asJava)
      if stage.mergeErr then builder.redirectErrorStream(true)
      builder

  private def prepare(
    command: String,
    args: Seq[String],
    options: ExecOptions,
    caller: String,
    writable: Boolean = true
  )(using
    ex: Exec,
    fs: FileSystem
  ): Prepared =
    if options.timeoutMs <= 0 && caller != "spawn" then
      throw IllegalArgumentException(s"$caller: timeoutMs must be positive (got ${options.timeoutMs})")
    if policy.mode == atc.perms.Mode.Isolate && (!commandSandbox.confined || policy.copyRoot.isEmpty) then
      throw SecurityException("Access denied: isolate mode requires a confined project copy")
    val pipeline = withArgs(command, args)
    // A command in a classified block may read classified files, so it runs sealed: it writes
    // only its temporary directory and reaches nothing, whatever `fs` could write.
    val sealedBlock = policy.sealedScope(scopeOf(ex)) || policy.sealedScope(scopeOf(fs))
    if ClassifiedImpl.running && !sealedBlock then
      throw SecurityException(
        "Access denied: commands inside a classified computation must use the classified { ... } block's capabilities"
      )
    if sealedBlock then
      if !commandSandbox.confined then
        throw SecurityException(
          s"Access denied: a command in a classified block needs the OS sandbox to keep it sealed, and commands here are ${commandSandbox.describe}"
        )
      if pipeline.stdoutFile.isDefined then
        throw IllegalArgumentException(
          "a command in a classified block cannot redirect to a file; write its output from Scala instead"
        )
    else if writable && !policy.mode.allowsWrite then
      throw SecurityException(
        s"Access denied: the sandbox is in ${policy.mode.label} mode; run commands with execReadOnly"
      )
    if !writable then
      if !commandSandbox.confined then
        throw SecurityException(
          s"Access denied: execReadOnly needs the OS sandbox to keep the command read-only, and commands here are ${commandSandbox.describe}"
        )
      if pipeline.stdoutFile.isDefined then
        throw IllegalArgumentException(
          "execReadOnly: a `>`/`>>` redirection writes a file; use exec, or print and write the output from Scala"
        )
    if options.stdin.nonEmpty && pipeline.stdinFile.isDefined then
      throw IllegalArgumentException(
        s"$caller: both ExecOptions(stdin = ...) and '< file' would feed the command; use one of them"
      )
    validateVariables(options.env, caller)
    val env = withVariables(envOf(ex), options.env)
    val variables = env.toList.sorted
    val assignments = variables.map(CommandLine.assignment)
    val network = if sealedBlock then None else networkOf(ex)
    network.foreach(policy.requireScopeOpen)
    policy.requireScopeOpen(scopeOf(ex))
    val contained =
      commandSandbox.confined &&
        (!writable || sealedBlock || (policy.mode == atc.perms.Mode.Isolate && policy.copyRoot.isDefined))
    authorizeCommands(
      pipeline,
      scopeOf(ex),
      variables,
      anyProgram = contained && network.isEmpty,
      canRequest = policy.mode.allowsExec && !sealedBlock,
    )

    val dir = commandDirectory(options.workingDir, fs)
    val stdinFile = pipeline.stdinFile.map(inputRedirect(_, dir, fs))
    val stdoutFile = pipeline.stdoutFile.map(outputRedirect(_, dir, fs))
    val pbs = processBuilders(pipeline, dir, env)
    stdinFile.foreach(path => pbs.head.redirectInput(path.toFile))
    stdoutFile.foreach: path =>
      val file = path.toFile
      pbs.last.redirectOutput(if pipeline.append then Redirect.appendTo(file) else Redirect.to(file))
    // The user sees the variables once, in front; they apply to every stage.
    val line = (assignments :+ pipeline.line).mkString(" ")
    val launch = commandSandbox.prepare(pbs, policy, scopeOf(fs), network, writable && !sealedBlock, dir, line)
    if writable && !sealedBlock then noteCommand()
    Prepared(pbs, pipeline.stages.map(_.line), line, pipeline.line, launch, sealedBlock)

  def exec(command: String, args: Seq[String], options: ExecOptions)(using ex: Exec, fs: FileSystem): ProcessResult =
    execPrepared(prepare(command, args, options, "exec"), options)

  def execReadOnly(command: String)(using Exec, FileSystem): ProcessResult =
    execReadOnly(command, Nil, ExecOptions())

  def execReadOnly(command: String, options: ExecOptions)(using Exec, FileSystem): ProcessResult =
    execReadOnly(command, Nil, options)

  def execReadOnly(command: String, args: Seq[String])(using Exec, FileSystem): ProcessResult =
    execReadOnly(command, args, ExecOptions())

  def execReadOnly(command: String, args: Seq[String], options: ExecOptions)(using Exec, FileSystem): ProcessResult =
    execPrepared(prepare(command, args, options, "execReadOnly", writable = false), options)

  // macOS exposes other processes' arguments. A sealed command must run alone.
  private val alone = java.util.concurrent.locks.ReentrantReadWriteLock(true)

  private def execPrepared(prepared: Prepared, options: ExecOptions): ProcessResult =
    val exclusive = Platform.isMac && (prepared.sealedBlock || policy.mode == atc.perms.Mode.ReadOnly)
    val lock = if exclusive then alone.writeLock() else alone.readLock()
    val port = output
    val live = new Processes.LiveOutput:
      def begin(): Unit = port.commandRunning(prepared.line)
      def output(text: String): Unit = port.commandOutput(text)
    try
      lock.lockInterruptibly()
      try
        if exclusive && hasRunningProcesses then
          throw SecurityException("Access denied: stop spawned processes before running a sealed command on macOS")
        output.whileCommandRuns(
          Processes.run(
            prepared.pbs,
            prepared.stageLines,
            prepared.line,
            options.timeoutMs,
            Option.unless(prepared.sealedBlock)(live),
            options.stdin,
            prepared.launch.start,
          )
        )
      finally lock.unlock()
    finally prepared.launch.cleanup()

  // The registry is per host; ids are never reused within a session.
  // `spawnLock` serializes process startup against scope closure and `/kill` so a newly
  // started process can never escape teardown; reads and reaping run lock-free on `registry`.
  private val spawnLock = ReentrantLock()
  private val registry = StateRef(HostProcesses.Registry())

  private def reapRegistry(): HostProcesses.Registry =
    registry.updateAndGet(_.reaped)

  private def checkProcessRoom(): Unit =
    val current = reapRegistry()
    if current.processes.size >= Host.MaxProcesses then
      throw IllegalStateException(
        s"spawn: ${Host.MaxProcesses} processes are already running (${current.processes.keys.map(id => s"p$id").mkString(", ")}); kill() one first"
      )

  def spawn(command: String)(using Exec, FileSystem): Process = spawn(command, ExecOptions())

  def spawn(command: String, options: ExecOptions)(using ex: Exec, fs: FileSystem): Process =
    if policy.sealedScope(scopeOf(ex)) || policy.sealedScope(scopeOf(fs)) then
      throw SecurityException("spawn is not available in a classified block: a process may not outlive it")
    checkProcessRoom()
    val prepared = prepare(command, Nil, options, "spawn")
    val lock = alone.readLock()
    var cleanupOwned = false
    try
      lock.lockInterruptibly()
      try
        val started = spawnPrepared(prepared, options, () => cleanupOwned = true)
        started
      finally lock.unlock()
    catch
      case e: Throwable =>
        if !cleanupOwned then prepared.launch.cleanup()
        throw e

  private def spawnPrepared(
    prepared: Prepared,
    options: ExecOptions,
    claimCleanup: () => Unit,
  )(using ex: Exec, fs: FileSystem): Process =
    val announced = CountDownLatch(1)
    val port = output
    val started = spawnLock.withLock:
      policy.requireScopeOpen(scopeOf(ex))
      policy.requireScopeOpen(scopeOf(fs))
      networkOf(ex).foreach(policy.requireScopeOpen)
      checkProcessRoom() // a parallel task may have spawned one while `prepare` ran
      val id = registry.get.nextId + 1
      val managed = Processes.ManagedProcess.start(
        prepared.pbs,
        prepared.stageLines,
        prepared.line,
        options.stdin,
        closeStdinAfter = false,
        live = None,
        keepHead = false,
        starter = prepared.launch.start,
        onExit = code =>
          noteCommand()
          prepared.launch.cleanup()
          try announced.await()
          catch case _: InterruptedException => Thread.currentThread().interrupt()
          port.processExited(id, code)
          reportBackground(),
      )
      claimCleanup()
      val handle = ProcessImpl(id, managed, port, scopeOf(ex), scopeOf(fs), networkOf(ex), policy)
      registry.update(r => r.copy(processes = r.processes.updated(id, handle), nextId = id))
      handle
    try port.processStarted(started.id, prepared.line)
    finally announced.countDown()
    reportBackground()
    started

  /** Whether a process the agent spawned is still running. */
  private[atc] def hasRunningProcesses: Boolean = processCount > 0

  /** Return the live processes visible from the caller's scope. */
  def runningProcesses(using ex: Exec): List[Process] =
    val caller = scopeOf(ex)
    if policy.sealedScope(caller) then Nil
    else
      reapRegistry().processes.values.toList.filter(process =>
        process.scopesOpen && policy.scopeVisibleFrom(caller, process.scope)
      )

  private def killQuietly(processes: List[ProcessImpl]): Unit =
    if processes.nonEmpty then
      try Processes.ManagedProcess.killAll(processes.map(_.managed))
      catch case NonFatal(_) => ()

  /** Include processes from nested scopes invalidated when their parent closed. */
  private[host] def killClosedScopeProcesses(): Unit =
    val owned = spawnLock.withLock:
      registry.modify: r =>
        val (matching, kept) = r.processes.partition((_, p) => !p.scopesOpen)
        (r.copy(processes = kept), matching.values.toList)
    if owned.nonEmpty then
      killQuietly(owned)
      reportBackground()

  /** Kill every spawned process at session end or for `/kill all`. */
  private[atc] def killProcesses(): Unit =
    val all = takeAllSpawned()
    killQuietly(all)
    if all.nonEmpty then reportBackground()

  private def takeAllSpawned(): List[ProcessImpl] = spawnLock.withLock:
    registry.modify(r => (r.copy(processes = VectorMap.empty), r.processes.values.toList))

  private[host] def processCount: Int = reapRegistry().processes.size

  /** `/kill`: `p3`, `3`, or `all`. A user-facing report: `Right` when processes were killed,
    * `Left` when there was none to kill. */
  private[atc] def killProcess(ref: String): Either[String, String] =
    val result = killProcessByUser(ref)
    if result.isRight then reportBackground()
    result

  private def killProcessByUser(ref: String): Either[String, String] =
    ref.trim.toLowerCase(Locale.ROOT) match
      // Stopping everything takes the word: a bare `/kill`, which the command list also
      // fills in for `/k`, must not end a server the user meant to keep.
      case "" => Left("/kill p<number> stops one process (see /ps); /kill all stops every one")
      case "all" =>
        val all = spawnLock.withLock:
          registry.modify: r =>
            val live = r.reaped
            (live.copy(processes = VectorMap.empty), live.processes.values.toList)
        if all.isEmpty then Left("no process is running")
        else
          killQuietly(all)
          Right(s"killed ${all.size} process${if all.size == 1 then "" else "es"}")
      case value =>
        val target = spawnLock.withLock:
          registry.modify: r =>
            val live = r.reaped
            value.stripPrefix("p").toIntOption.flatMap(id => live.processes.get(id).map(id -> _)) match
              case Some((id, process)) => (live.copy(processes = live.processes.removed(id)), Some(process))
              case None => (live, None)
        target match
          case Some(process) =>
            killQuietly(List(process))
            Right(s"killed p${process.id} (${process.commandLine})")
          case None => Left(s"no running process '$ref' (see /ps)")

  /** `/ps`: one line per live process. */
  private[atc] def processSummary: String =
    val live = reapRegistry().processes
    if live.isEmpty then "no process is running"
    else live.values.map(process => s"p${process.id}  ${process.commandLine}").mkString("\n")

  /** Live process IDs (`p1`, `p2`, ...), for `/kill` Tab completion. */
  private[atc] def runningProcessIds: List[String] =
    reapRegistry().processes.keys.map(id => s"p$id").toList

  /** Live processes as `(id, commandLine)` pairs for structured UI inspection. */
  private[atc] def runningProcessDetails: List[(Int, String)] =
    reapRegistry().processes.values.map(p => p.id -> p.commandLine).toList

  def execOutput(command: String)(using Exec, FileSystem): String = execOutput(command, Nil, ExecOptions())

  def execOutput(command: String, options: ExecOptions)(using Exec, FileSystem): String =
    execOutput(command, Nil, options)

  def execOutput(command: String, args: Seq[String])(using Exec, FileSystem): String =
    execOutput(command, args, ExecOptions())

  def execOutput(command: String, args: Seq[String], options: ExecOptions)(using Exec, FileSystem): String =
    val prepared = prepare(command, args, options, "execOutput")
    val result = execPrepared(prepared, options)
    if result.exitCode != 0 then
      val error = result.stderr.trim
      val tail = if error.isEmpty then "" else s"; stderr: ${TextFiles.takeRightChars(error, Host.ExecErrorTailChars)}"
      throw RuntimeException(
        s"'${prepared.rawLine}' exited with ${result.exitCode}$tail (use exec(...) to inspect a failure)"
      )
    result.stdout

private[host] object HostProcesses:
  private final case class Registry(
    processes: VectorMap[Int, ProcessImpl] = VectorMap.empty,
    nextId: Int = 0,
  ):
    def reaped: Registry =
      val live = processes.filter((_, p) => p.managed.isAlive)
      if live.size == processes.size then this else copy(processes = live)

  private def hasBalancedGitQuotes(s: String): Boolean =
    var inSingle = false
    var inDouble = false
    var escaped = false
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      if escaped then escaped = false
      else if inSingle then
        if c == '\'' then inSingle = false
      else if inDouble then
        if c == '\\' then escaped = true
        else if c == '"' then inDouble = false
      else
        if c == '\\' then escaped = true
        else if c == '\'' then inSingle = true
        else if c == '"' then inDouble = true
      i += 1
    !inSingle && !inDouble && !escaped

  /** Git takes a directory laid out as a bare repository (`HEAD`, `objects`, `refs`) for one
    * and runs the programs its `config` names (`textconv`, `diff.external`), and the agent may
    * write such a directory wherever its rules let it write. `safe.bareRepository=explicit`
    * (git 2.38+) refuses a bare repository found that way. It is appended after the numbered
    * configuration parameters the command inherits or the agent sets. Git reads
    * `GIT_CONFIG_PARAMETERS` after those, and the last value wins, so the setting goes at the
    * end of that variable too when it is set. A `-c` on git's own command line still comes
    * later; the command pattern has to permit it. */
  def refuseImplicitBareRepositories(environment: java.util.Map[String, String]): Unit =
    val count = Option(environment.get("GIT_CONFIG_COUNT"))
      .flatMap(_.trim.toIntOption)
      .filter(c => c >= 0 && c < Int.MaxValue)
      .getOrElse(0)
    environment.put(s"GIT_CONFIG_KEY_$count", "safe.bareRepository")
    environment.put(s"GIT_CONFIG_VALUE_$count", "explicit")
    environment.put("GIT_CONFIG_COUNT", (count + 1).toString)
    Option(environment.get("GIT_CONFIG_PARAMETERS")).filter(_.trim.nonEmpty).foreach: parameters =>
      val updated =
        if hasBalancedGitQuotes(parameters) then parameters + " 'safe.bareRepository=explicit'"
        else "'safe.bareRepository=explicit'"
      environment.put("GIT_CONFIG_PARAMETERS", updated)
