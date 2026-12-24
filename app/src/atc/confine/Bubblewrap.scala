package atc.confine

import atc.{ProcessEnvironment, Threads}
import atc.confine.SandboxPlan.Level
import atc.perms.{Policy, ScopeId}
import atc.platform.{Platform, PlatformPath}

import java.nio.file.{Files, LinkOption, Path, Paths}
import java.util.concurrent.{Callable, ExecutionException, Executors, Future}
import scala.util.control.NonFatal

/** Linux: commands run under bubblewrap with new user, PID and IPC namespaces, and a network
  * namespace. Only the system directories are mounted, read-only, so other
  * users' homes, `/srv`, `/mnt`, `/var` and the service sockets under `/run` stay out of
  * reach; `/tmp` and the home directory are empty file systems, and the plan's roots are
  * mounted over them, read-only or writable. Restrictions are mounted last: an empty read-only
  * file system over a hidden directory, `/dev/null` over a hidden file, and a read-only
  * mount over a read-only path. Mounts need existing paths, so a glob restriction is
  * applied to the matches that exist when the command starts, and a restricted path
  * created later is not covered. */
private[atc] object Bubblewrap:
  /** Whether `bwrap` runs here: missing, or refused where unprivileged user namespaces are off. */
  def available: Boolean =
    CommandSandbox.probeCommand(
      List(
        "bwrap",
        "--ro-bind",
        "/",
        "/",
        "--unshare-user",
        "--unshare-pid",
        "--unshare-net",
        "--die-with-parent",
        "--",
        "true",
      )
    )

  /** The loopback port inside the sandbox that `socat` forwards to the host's proxy. */
  val ProxyPort: Int = 3128

  /** Where the host's proxy socket appears inside the sandbox. */
  private val ProxyDir = "/tmp/.atc-proxy"

  /** `socat` on the `PATH`, which the network bridge needs. */
  def socat: Option[Path] =
    ProcessEnvironment.get("PATH").toList.flatMap(_.split(Platform.pathListSeparator).toList)
      .filter(_.nonEmpty).map(dir => Paths.get(dir, "socat").nn).find(Files.isExecutable(_))

  def sandbox(socat: Option[Path], mirror: Option[(Path, Path)]): CommandSandbox =
    new BubblewrapSandbox(socat, mirror)

  /** `socat`, when present, forwards the sandbox's loopback proxy port to the host's proxy. */
  private final class BubblewrapSandbox(socat: Option[Path], mirror: Option[(Path, Path)]) extends CommandSandbox:
    def confined: Boolean = true
    def describe: String = "sandboxed with bubblewrap"
    override def evaluator(java: Path, readable: List[Path]): Option[CommandSandbox.EvaluatorLaunch] =
      Some(
        CommandSandbox.EvaluatorLaunch(
          evaluatorPrefix(CommandSandbox.home, readable),
          stage => Launcher.start(List(stage)).head,
        )
      )
    override def notice: Option[String] =
      Option.when(socat.isEmpty)(
        "sandboxed with bubblewrap; withNetwork requires socat to reach the host proxy"
      )
    def prepare(
      stages: List[ProcessBuilder],
      policy: Policy,
      scope: ScopeId,
      network: Option[ScopeId],
      writable: Boolean,
      cwd: Path,
      line: String,
    ): CommandSandbox.Launch =
      val sandboxPlan = CommandSandbox.plan(policy, scope, network, writable, cwd)
      if network.nonEmpty && socat.isEmpty then
        throw SecurityException("Access denied: withNetwork requires socat to enforce the host policy")
      // A grant for one subdirectory must not mount the rest of the copy at the original path.
      val mounted =
        mirror.filter((copy, _) => (sandboxPlan.readable ++ sandboxPlan.writable).exists(PlatformPath.within(copy, _)))
      val start =
        mounted.collect {
          case (copy, project) if PlatformPath.within(cwd, copy) =>
            val rel = PlatformPath.relativeTo(copy, cwd).getOrElse(".")
            if rel == "." then project else project.resolve(rel).nn
        }
      val bridge = for path <- socat; id <- network yield (path, id, Files.createTempDirectory("atc-proxy").nn)
      var proxy = Option.empty[CommandProxy]
      CommandSandbox.prepared(
        Launcher.start,
        try proxy.foreach(_.close())
        finally bridge.foreach((_, _, dir) => CommandSandbox.deleteTreeQuietly(dir))
      ):
        proxy = bridge.map((_, id, dir) => CommandProxy.unix(dir.resolve("proxy.sock").nn, policy, id, line))
        val pfx = prefix(sandboxPlan, bridge.map((path, _, dir) => (path, dir)), mounted, start)
        stages.foreach: stage =>
          val cache = sandboxPlan.cache.getOrElse(Paths.get("/tmp/cache").nn)
          CommandSandbox.configure(stage, pfx, "/tmp", cache, bridge.map(_ => ProxyPort), !writable)
          start.foreach(dir => stage.environment().nn.put("PWD", dir.toString))

  /** Starts processes on one long-lived platform thread. `--die-with-parent` kills the sandbox
    * when the thread that started it ends, not the JVM, and agent code runs on short-lived threads. */
  private object Launcher:
    private val executor =
      Executors.newSingleThreadExecutor(runnable => Threads.daemon("atc-command-launcher")(runnable))

    def start(stages: List[ProcessBuilder]): List[java.lang.Process] =
      val future: Future[List[java.lang.Process]] =
        executor.submit((() => CommandSandbox.startHere(stages)): Callable[List[java.lang.Process]])
      // Starting takes milliseconds; waiting through an interrupt keeps a started process from being lost.
      var interrupted = false
      var result: Option[List[java.lang.Process]] = None
      while result.isEmpty do
        try result = Some(future.get())
        catch
          case _: InterruptedException => interrupted = true
          case e: ExecutionException => throw Option(e.getCause).getOrElse(e)
      if interrupted then Thread.currentThread().interrupt()
      result.get

  /** The command line prefix that runs a command under `plan`. The command's temporary
    * directory is the sandbox's own `/tmp`. With `bridge` (`socat` and the directory
    * holding the host's proxy socket), a command that may use the network keeps its own
    * network namespace and reaches only the proxy, through `socat` listening on
    * [[ProxyPort]]. Without the bridge the command stays offline. */
  def prefix(plan: SandboxPlan, bridge: Option[(Path, Path)]): List[String] = prefix(plan, bridge, None, None)

  /** With `mirror` (a copy and the path it stands for), the copy is mounted at that path too
    * and the command starts in `start`. bubblewrap takes a mount's source from the file system
    * outside the sandbox, so that mount shows the copy unrestricted: the copy's restrictions
    * are mounted again at the path it stands for. */
  def prefix(
    plan: SandboxPlan,
    bridge: Option[(Path, Path)],
    mirror: Option[(Path, Path)],
    start: Option[Path]
  ): List[String] =
    val args = List.newBuilder[String]
    args += "bwrap"
    args ++= systemMounts
    args ++= List("--dev", "/dev", "--proc", "/proc", "--tmpfs", "/tmp")
    for (socat, dir) <- bridge do
      // The forwarding binary may live outside the system mounts. Use a fixed path in
      // the script so shell syntax in a PATH entry is never interpreted.
      args ++= List("--ro-bind", dir.toString, ProxyDir, "--ro-bind", socat.toString, "/tmp/atc-socat")
    if Files.isDirectory(plan.home) then args ++= List("--tmpfs", plan.home.toString)
    val writable = plan.writable ++ plan.cache ++ plan.locks
    // Omit toolchain entries inside a writable root so `.venv/bin` or `node_modules/.bin`
    // inside a writable project does not become read-only due to deeper mount precedence.
    val readOnlyRoots =
      plan.readable ++ plan.toolchain.filterNot(t => writable.exists(w => PlatformPath.within(t, w)))
    val binds = readOnlyRoots.filter(Files.exists(_)).map(p => ("--ro-bind", p)) ++
      writable.filter(Files.exists(_)).map(p => ("--bind", p))
    for (flag, path) <- binds.sortBy(_._2.getNameCount) do args ++= List(flag, path.toString, path.toString)
    // A path under nothing mounted is absent already; masking it would only create it.
    val mounted = systemPaths ++ readOnlyRoots ++ writable
    def visible(path: Path) = mounted.exists(path.startsWith(_))
    val masked = masks(plan).sortBy(_._2.getNameCount).filter((_, path) => visible(path))
    for (level, path) <- masked do args ++= mask(level, path, path)
    val sockets = agentSockets
    for socket <- sockets if visible(socket) do args ++= mask(Level.Hidden, socket, socket)
    for (copy, original) <- mirror do
      val flag = if writable.exists(copy.startsWith(_)) then "--bind" else "--ro-bind"
      args ++= List(flag, copy.toString, original.toString)
      // Mount any writable subdirectories inside a read-only mirrored copy.
      if flag == "--ro-bind" then
        for w <- writable.filter(w => w != copy && w.startsWith(copy)).sortBy(_.getNameCount) if Files.exists(w) do
          val dest = original.resolve(copy.relativize(w)).nn
          args ++= List("--bind", w.toString, dest.toString)
      for (level, path) <- masked if path.startsWith(copy) do
        args ++= mask(level, path, original.resolve(copy.relativize(path)).nn)
      for socket <- sockets if socket.startsWith(original) do args ++= mask(Level.Hidden, socket, socket)
    for dir <- start do args ++= List("--chdir", dir.toString)
    args ++= List("--unshare-user", "--unshare-pid", "--unshare-ipc")
    args += "--unshare-net"
    args ++= List("--die-with-parent", "--new-session", "--cap-drop", "ALL", "--")
    if bridge.isDefined then
      // Wait for the forwarder before starting the command, keeping its arguments intact.
      val script =
        s"""/tmp/atc-socat TCP-LISTEN:$ProxyPort,bind=127.0.0.1,reuseaddr,fork UNIX-CONNECT:$ProxyDir/proxy.sock >/dev/null 2>&1 &
           |i=0
           |until /tmp/atc-socat -u OPEN:/dev/null TCP:127.0.0.1:$ProxyPort >/dev/null 2>&1; do
           |  i=$$((i+1))
           |  [ "$$i" -lt 100 ] || { echo 'ATC could not start the sandbox proxy' >&2; exit 1; }
           |  sleep 0.02
           |done
           |exec "$$@"
           |""".stripMargin
      args ++= List("/bin/sh", "-c", script, "atc-proxy")
    args.result()

  /** The prefix that runs the evaluator process: the system directories read-only, the home
    * directory and `/tmp` empty except for what `readable` names (the JDK, ATC's classes),
    * and every namespace unshared, so it has no network and sees no other process. */
  def evaluatorPrefix(home: Path, readable: List[Path]): List[String] =
    val args = List.newBuilder[String]
    args += "bwrap"
    args ++= systemMounts
    args ++= List("--dev", "/dev", "--proc", "/proc", "--tmpfs", "/tmp")
    if Files.isDirectory(home) then args ++= List("--tmpfs", home.toString)
    for path <- readable.filter(Files.exists(_)).sortBy(_.getNameCount) do
      args ++= List("--ro-bind", path.toString, path.toString)
    for socket <- agentSockets if (systemPaths ++ readable).exists(socket.startsWith(_)) do
      args ++= mask(Level.Hidden, socket, socket)
    args ++= List("--chdir", "/tmp", "--unshare-all", "--die-with-parent", "--new-session", "--cap-drop", "ALL", "--")
    args.result()

  /** System directories every sandboxed process may read. */
  private val SystemRoots = List("/usr", "/etc", "/opt", "/sys", "/nix", "/gnu", "/snap")

  /** Top-level directories that a merged `/usr` replaces with links into it. */
  private val UsrLinks = List("/bin", "/sbin", "/lib", "/lib32", "/lib64", "/libx32")

  /** The system directories and top-level links present here. */
  private def systemPaths: List[Path] = (SystemRoots ++ UsrLinks).map(Paths.get(_).nn).filter(p =>
    Files.isDirectory(p) || Files.isSymbolicLink(p)
  )

  /** Read-only mounts of the system directories present here, with the links of a merged `/usr`. */
  private def systemMounts: List[String] =
    SystemRoots.map(Paths.get(_).nn).filter(Files.isDirectory(_)).flatMap(dir =>
      List("--ro-bind", dir.toString, dir.toString)
    ) ++
      UsrLinks.map(Paths.get(_).nn).flatMap: path =>
        if Files.isSymbolicLink(path) then List("--symlink", Files.readSymbolicLink(path).toString, path.toString)
        else if Files.isDirectory(path) then List("--ro-bind", path.toString, path.toString)
        else Nil

  /** Where agents and daemons that act for the user listen, as the existing real paths:
    * bubblewrap cannot mount over a path reached through a link such as `/var/run`. */
  private def agentSockets: List[Path] =
    (ProcessEnvironment.get("XDG_RUNTIME_DIR").filter(_.nonEmpty).map(Paths.get(_).nn).toList ++
      List(Paths.get("/run/docker.sock").nn, Paths.get("/var/run/docker.sock").nn)).flatMap: path =>
      try Some(path.toRealPath().nn)
      catch case NonFatal(_) => None
    .distinct

  /** Restrict `target`, which shows `source`: a read-only mount takes its content from there.
    * Handles symlinks safely: skips dangling symlinks (no readable target, and `bwrap` would
    * fail on mount), masks symlinks to directories with `--tmpfs --remount-ro` (avoiding
    * `ENOTDIR`), and binds `/dev/null` only for existing non-directory targets. */
  def mask(level: Level, source: Path, target: Path): List[String] =
    val shown = target.toString
    if Files.isSymbolicLink(source) then
      if !Files.exists(source) then Nil // dangling symlink has no target to expose or mount onto
      else
        level match
          case Level.ReadOnly => List("--ro-bind", source.toString, shown)
          case _ if Files.isDirectory(source) => List("--tmpfs", shown, "--remount-ro", shown)
          case _ => List("--ro-bind", "/dev/null", shown)
    else
      level match
        case Level.ReadOnly => List("--ro-bind", source.toString, shown)
        case _ if Files.isDirectory(source, LinkOption.NOFOLLOW_LINKS) => List("--tmpfs", shown, "--remount-ro", shown)
        case _ => List("--ro-bind", "/dev/null", shown)

  def masks(plan: SandboxPlan): List[(Level, Path)] = SandboxPlan.masks(plan)
