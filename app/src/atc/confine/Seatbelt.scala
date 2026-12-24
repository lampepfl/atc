package atc.confine

import atc.confine.SandboxPlan.{Level, Restriction, Target}
import atc.perms.{Policy, ScopeId}
import atc.platform.{Platform, PlatformPath}

import java.nio.file.{Files, Path, Paths}

/** macOS: commands run under `/usr/bin/sandbox-exec` with a profile generated from a
  * [[SandboxPlan]]. The profile denies by default. Rules match the real path on disk,
  * so symbolic links and differently cased spellings resolve before a rule applies;
  * glob rules become case-insensitive regular expressions, because the policy
  * matches names case-insensitively where the file system does. In a profile the
  * last matching rule wins: allows come first, then glob restrictions, then exact
  * restrictions and parent-rename guards. */
private[atc] object Seatbelt:
  val Executable: Path = Paths.get("/usr/bin/sandbox-exec").nn

  /** Whether `sandbox-exec` runs here. It fails inside another Seatbelt sandbox. */
  def available: Boolean =
    Files.isExecutable(Executable) &&
      CommandSandbox.probeCommand(List(Executable.toString, "-p", "(version 1)(allow default)", "/usr/bin/true"))

  def sandbox(): CommandSandbox = new SeatbeltSandbox

  private final class SeatbeltSandbox extends CommandSandbox:
    def confined: Boolean = true
    def describe: String = "sandboxed with Seatbelt"
    override def evaluator(java: Path, readable: List[Path]): Option[CommandSandbox.EvaluatorLaunch] =
      Some(CommandSandbox.EvaluatorLaunch(evaluatorPrefix(java, readable), _.start().nn))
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
      // Keep the path short enough for build tools that create Unix sockets inside it.
      val tmp = PlatformPath.canonical(Files.createTempDirectory(Paths.get("/private/tmp").nn, "atc-").nn)
      var proxy = Option.empty[CommandProxy]
      CommandSandbox.prepared(
        CommandSandbox.startHere,
        try proxy.foreach(_.close())
        finally CommandSandbox.deleteTreeQuietly(tmp)
      ):
        proxy = network.map(CommandProxy.tcp(policy, _, line))
        val pfx = prefix(sandboxPlan, tmp, proxy.map(_.port))
        stages.foreach: stage =>
          val cache = sandboxPlan.cache.getOrElse(tmp.resolve("cache").nn)
          CommandSandbox.configure(stage, pfx, tmp.toString, cache, proxy.map(_.port), readOnly = !writable)
          // The JVM on macOS ignores TMPDIR and would write into the user's shared temporary directory.
          CommandSandbox.appendOption(stage.environment().nn, "JAVA_TOOL_OPTIONS", s"-Djava.io.tmpdir=$tmp")

  /** The command line prefix that runs a command under `plan`, with `tmp` as its private
    * temporary directory and, when the plan allows the network, the proxy on `proxyPort`
    * as its only way out. */
  def prefix(plan: SandboxPlan, tmp: Path, proxyPort: Option[Int]): List[String] =
    List(Executable.toString, "-p", profile(plan, tmp, proxyPort), "/bin/sh", "-c", Reaper, "sh")

  /** Runs the command in its own process group and kills what is left of the group when it
    * exits or receives SIGTERM/SIGINT, as the end of a PID namespace does on Linux: a child
    * left running in the background would otherwise outlive the call. */
  private val Reaper =
    "set -m; exec 3>&2 2>/dev/null; pid=''; trap 'if [ -n \"$pid\" ]; then kill -KILL -$pid; fi; exit 143' TERM INT; " +
      "\"$@\" 2>&3 3>&- & pid=$!; wait $pid; code=$?; kill -KILL -$pid; exit $code"

  /** The prefix that runs the evaluator process: it may read `readable` (the JDK, ATC's
    * classes, its working directory) and the system's libraries, run nothing but `java`,
    * write nothing, and use no network. The JVM needs to stat every directory above what it
    * reads, so those directories get metadata access and nothing more. */
  def evaluatorPrefix(java: Path, readable: List[Path]): List[String] =
    val ancestors = readable.flatMap(p =>
      Iterator.iterate(p.getParent)(q => if q == null then null else q.getParent)
        .takeWhile(_ != null).map(_.nn)
    ).distinct.sortBy(_.toString)
    val metadataRule =
      if ancestors.isEmpty then Nil
      else List(s"(allow file-read-metadata ${ancestors.map(literal).mkString(" ")})")
    val profile =
      (List(
        "(version 1)",
        "(deny default)",
        "(import \"system.sb\")",
        s"(allow process-exec ${literal(java)})",
        s"(allow file-read* ${readable.map(subpath).mkString(" ")} " +
          "(literal \"/dev/urandom\") (literal \"/dev/random\") (literal \"/dev/null\"))",
      ) ++ metadataRule ++ List(
        "(allow file-write-data (literal \"/dev/null\"))",
      )).mkString("\n")
    List(Executable.toString, "-p", profile)

  /** System directories every command may read. */
  private val SystemRoots = List(
    "/usr",
    "/bin",
    "/sbin",
    "/System",
    "/Library/Java",
    "/Library/Preferences",
    "/Library/Developer/CommandLineTools",
    "/Applications/Xcode.app",
    "/opt/homebrew",
    "/private/etc",
    "/private/var/select",
    "/private/var/db/timezone",
  )

  /** Directories whose code may be mapped executable, besides the system's. */
  private val ExecutableRoots = List("/opt/homebrew", "/Library/Developer/CommandLineTools", "/Applications/Xcode.app")

  def profile(plan: SandboxPlan, tmp: Path, proxyPort: Option[Int]): String =
    val policyRoots = plan.readable ++ plan.writable
    val readRoots = policyRoots ++ plan.toolchain ++ (tmp :: plan.cache.toList)
    val writeRoots = plan.writable ++ (tmp :: plan.cache.toList)
    val (globs, exact) = plan.restrictions.partition(_.target match
      case Target.Exact(_) => false
      case _ => true)
    val lines = List.newBuilder[String]
    lines += "(version 1)"
    lines += "(deny default)"
    lines += "(import \"system.sb\")"
    lines += "(allow process-fork process-exec)"
    lines += "(allow signal (target same-sandbox))"
    lines += "(allow process-info* (target same-sandbox))"
    lines += "(allow sysctl-read system-info pseudo-tty)"
    // Named POSIX semaphores and shared memory outlive the command: not for one that must leave nothing behind.
    if plan.cache.isDefined then lines += "(allow ipc-posix-sem ipc-posix-shm)"
    // stat() everywhere: getcwd, realpath and canonicalization need it; content stays restricted.
    lines += "(allow file-read-metadata file-test-existence)"
    lines += "(allow file-read* file-write-data file-ioctl (literal \"/dev/ptmx\") (literal \"/dev/null\") " +
      "(literal \"/dev/zero\") (literal \"/dev/random\") (literal \"/dev/urandom\"))"
    // Terminals the command opens itself carry this extension. The user's terminals do not:
    // reading one captures what they type there, writing one bypasses ATC's display.
    lines += "(allow file-read* file-write* file-ioctl " +
      "(require-all (regex #\"^/dev/ttys[0-9]+$\") (extension \"com.apple.sandbox.pty\")))"
    lines += s"(allow file-read* ${SystemRoots.map(r => subpath(Paths.get(r).nn)).mkString(" ")})"
    lines += s"(allow file-read* ${readRoots.map(subpath).mkString(" ")})"
    lines +=
      s"(allow file-map-executable ${(plan.readable ++ plan.toolchain ++ writeRoots ++ ExecutableRoots.map(Paths.get(_).nn)).map(subpath).mkString(" ")})"
    // configd: JVM network interface queries; FSEvents: file watchers. Launch Services, the
    // pasteboard and the keychain stay denied: `open` would start programs outside the sandbox.
    val mach = List("com.apple.SystemConfiguration.configd", "com.apple.FSEvents")
    lines += s"(allow mach-lookup ${mach.map(name => s"(global-name ${string(name)})").mkString(" ")})"
    lines += s"(allow file-write* ${(writeRoots.map(subpath) ++ plan.locks.map(literal)).mkString(" ")} " +
      "(literal \"/dev/null\") (literal \"/dev/zero\") (literal \"/dev/ptmx\") (literal \"/dev/dtracehelper\") " +
      "(subpath \"/dev/fd\"))"
    globs.foreach(r => lines += deny(r.level, filter(r.target, policyRoots)))
    exact.foreach(r => lines += deny(r.level, filter(r.target, policyRoots)))
    // A restricted path inside a writable parent could be swapped out or exposed by renaming
    // an ancestor directory; block unlinking/renaming every ancestor between a writable root
    // and any exact or anchored restriction (all levels: Hidden, Secret, and ReadOnly).
    val guardedAncestors = plan.restrictions.flatMap: r =>
      r.target match
        case Target.Exact(path) => protectedParents(path, plan)
        case Target.Anchored(root, glob) =>
          val literalPrefix = glob.takeWhile(c => !"*?[{".contains(c)).split('/').dropRight(1).filter(_.nonEmpty)
          val deepest = literalPrefix.foldLeft(root)((acc, part) => acc.resolve(part).nn)
          (if plan.writable.exists(w => PlatformPath.within(deepest, w) && deepest != w) then List(deepest) else Nil) ++
            protectedParents(deepest, plan)
        case Target.Component(_) => Nil
    for parent <- guardedAncestors.distinct do
      lines += s"(deny file-write-unlink ${literal(parent)})"
    // No Unix sockets and no other loopback port: a daemon outside the sandbox (a build
    // server, an IDE, a credential agent) acts with the user's full authority. Names are
    // resolved by the proxy, so the command needs no resolver either.
    lines += "(deny network*)"
    for port <- proxyPort if plan.network do lines += s"(allow network-outbound (remote ip \"localhost:$port\"))"
    lines.result().mkString("\n")

  private def deny(level: Level, filter: String): String = level match
    case Level.Hidden => s"(deny file-read* file-write* $filter)"
    case Level.Secret => s"(deny file-read-data file-write* $filter)"
    case Level.ReadOnly => s"(deny file-write* $filter)"

  /** The paths a restriction covers; a name glob applies below the policy's `roots` only. */
  private def filter(target: Target, roots: List[Path]): String = target match
    case Target.Exact(path) => subpath(path)
    case Target.Anchored(root, glob) =>
      val prefix = rootPrefix(root)
      regex(s"^$prefix${globRegex(glob)}(/.*)?$$")
    case Target.Component(glob) =>
      val names = s"(.*/)?${globRegex(glob)}(/.*)?$$"
      if roots.isEmpty then "(literal \"/nonexistent\")"
      else roots.map(root => regex(s"^${rootPrefix(root)}$names")).mkString(" ")

  private def rootPrefix(root: Path): String =
    val s = root.toString
    if s == "/" then "/" else s"${escapeRegex(s)}/"

  /** Directories between a writable root and `path` that a rename could swap out. */
  private def protectedParents(path: Path, plan: SandboxPlan): List[Path] =
    plan.writable.filter(root => PlatformPath.within(path, root) && !PlatformPath.samePath(path, root)).flatMap: root =>
      Iterator.iterate(path.getParent)(p => if p == null then null else p.getParent)
        .takeWhile(p => p != null && !PlatformPath.samePath(p, root) && PlatformPath.within(p, root)).map(_.nn).toList

  /** A glob as a POSIX extended regular expression for one or more names. */
  def globRegex(glob: String): String =
    val out = StringBuilder()
    var i = 0
    var inClass = false
    var classStart = false
    var braces = 0
    while i < glob.length do
      val c = glob.charAt(i)
      if inClass then
        if c == ']' && !classStart then
          inClass = false
          out.append(']')
        else
          out.append(c)
          classStart = false
        i += 1
      else if glob.startsWith("**/", i) && (i == 0 || "/{,".contains(glob.charAt(i - 1))) then
        out.append("(.*/)?")
        i += 3
      else if glob.startsWith("**", i) then
        out.append(".*")
        i += 2
      else
        c match
          case '*' => out.append("[^/]*")
          case '?' => out.append("[^/]")
          case '[' =>
            inClass = true
            classStart = true
            out.append('[')
            if glob.startsWith("[!", i) then
              out.append("^/")
              i += 1
          case '{' =>
            braces += 1
            out.append('(')
          case '}' if braces > 0 =>
            braces -= 1
            out.append(')')
          case ',' if braces > 0 => out.append('|')
          case other => out.append(caseless(other))
        i += 1
    out.toString

  /** An ASCII letter matched regardless of case where file names are; non-ASCII stays literal
    * so byte-oriented POSIX ERE never splits multi-byte UTF-8 sequences inside `[...]`. */
  private def caseless(c: Char): String =
    if Platform.caseInsensitivePaths && ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')) then
      s"[${c.toLower}${c.toUpper}]"
    else escapeRegex(c.toString)

  private def escapeRegex(text: String): String =
    text.flatMap(c => if "\\^$.|?*+()[]{}".contains(c) then s"\\$c" else c.toString)

  private def subpath(path: Path): String = s"(subpath ${string(path.toString)})"
  private def literal(path: Path): String = s"(literal ${string(path.toString)})"
  private def regex(pattern: String): String = s"(regex ${string(pattern)})"
  private def string(text: String): String =
    if text.exists(c => c == '\u0000' || c == '\r' || c == '\n') then
      throw IllegalArgumentException("Seatbelt profile string contains control characters")
    "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
