package atc.confine

import atc.ProcessEnvironment
import atc.perms.{Access, PathPattern, Policy, ScopeId}
import atc.platform.{PathGlob, Platform, PlatformPath}

import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitResult, Files, InvalidPathException, LinkOption, Path, Paths, SimpleFileVisitor}

/** What a command may reach, as concrete paths: the input a sandbox backend renders.
  *
  * `readable` and `writable` are the roots the policy grants and `toolchain` the
  * toolchain directories (a root covers its subtree); `restrictions` narrow them and
  * are applied after them. Glob restrictions come from the user's file rules and
  * apply within the policy's roots only, not to system or toolchain directories,
  * which hold certificate bundles that `*.pem` would otherwise hide. System
  * directories are the backend's concern. A plan never grants more than the policy: roots
  * come from rules and grants that give access, every glob rule that takes access away
  * becomes a restriction, an exact one takes its level in the scope, and isolate mode drops
  * unlocked read limits inside the copy. */
final case class SandboxPlan(
  project: Path,
  home: Path,
  readable: List[Path],
  writable: List[Path],
  toolchain: List[Path],
  restrictions: List[SandboxPlan.Restriction],
  network: Boolean,
  /** Where tools keep caches between commands; none for a command that must leave nothing
    * behind (read-only and sealed ones), whose caches go into its temporary directory. */
  cache: Option[Path],
  /** Files outside the roots that tools write as they start (sbt's locks); only for a
    * command that may write beyond isolate mode's copy. */
  locks: List[Path],
)

object SandboxPlan:
  /** How much a restriction takes away. */
  enum Level:
    /** Neither read nor written. */
    case Hidden
    /** Content neither read nor written; the path may be seen (classified data). */
    case Secret
    /** Not written. */
    case ReadOnly

  /** The paths a restriction covers: a path and its subtree, a glob below a real
    * path, or a glob on any single name. */
  enum Target:
    case Exact(path: Path)
    case Anchored(root: Path, glob: String)
    case Component(glob: String)

  final case class Restriction(level: Level, target: Target)

  /** Build the plan for a command started with capabilities of `scope`. `project`
    * and `home` are canonical; `network` is whether the command may use it, and
    * `mayWrite` whether it may write where the policy lets the agent write (otherwise
    * those roots are only readable). */
  def apply(
    policy: Policy,
    scope: ScopeId,
    project: Path,
    home: Path,
    network: Boolean,
    mayWrite: Boolean,
    cache: Option[Path],
    sealedBlock: Boolean = false,
    isolateCopy: Option[Path] = None,
  ): SandboxPlan =
    val isSealed = sealedBlock || policy.sealedScope(scope)
    val copy = isolateCopy.orElse(policy.copyRoot)
    val granted =
      policy.rules.flatMap: rule =>
        rule.pattern.form match
          case PathPattern.Form.Exact(path) if rule.access.exists(_ != Access.None) && rule.grants(path) => Some(path)
          case _ => None
      ++ policy.fileGrants(scope).collect { case (path, access) if access != Access.None => path }
    val roots = granted.distinct.map(path => path -> policy.effective(scope, path))
    val writableRoots = roots.collect { case (path, perm) if perm.canWrite && !perm.classified => path }
    val writable = if mayWrite then writableRoots else Nil
    val readable = roots.collect:
      case (path, perm) if perm.canRead && (!perm.classified || isSealed) && !writable.contains(path) => path
    val fromRules = policy.rules.flatMap: rule =>
      val level =
        if rule.access.contains(Access.None) then Some(Level.Hidden)
        else if rule.classified.contains(true) && !isSealed then Some(Level.Secret)
        // In isolate mode the copy, the one writable root, has no read-only limits but locked ones.
        else if rule.access.contains(Access.Read) && (rule.locked || copy.isEmpty) then Some(Level.ReadOnly)
        else None
      level.flatMap: ruleLevel =>
        rule.pattern.form match
          case PathPattern.Form.Exact(path) =>
            exactLevel(policy, scope, path).filter(l => !(isSealed && l == Level.Secret))
              .map(Restriction(_, Target.Exact(path)))
          case PathPattern.Form.Anchored(root, glob) => Some(Restriction(ruleLevel, Target.Anchored(root, glob)))
          case PathPattern.Form.Component(glob) => Some(Restriction(ruleLevel, Target.Component(glob)))
    val protectedPaths = (project :: writable).distinct.flatMap(protectedIn(policy, scope, _))
    val serviceData =
      ServiceData.map(Paths.get(_).nn).filterNot(data => (readable ++ writable).exists(PlatformPath.within(_, data)))
        .map(data => Restriction(Level.Hidden, Target.Exact(data)))
    val homeRules =
      HomeSecrets.map(name => Restriction(Level.Hidden, Target.Exact(home.resolve(name).nn))) ++
        Option.when(!mayWrite)(GitConfig.map(name => Restriction(Level.Hidden, Target.Exact(home.resolve(name).nn))))
          .toList.flatten ++
        HomeStartup.map(name => home.resolve(name).nn)
          .filter(p => writable.exists(w => PlatformPath.within(p, w) || PlatformPath.within(w, p)))
          .map(p => Restriction(Level.ReadOnly, Target.Exact(p)))
    SandboxPlan(
      project,
      home,
      readable.distinct,
      writable,
      toolchain(home, readOnly = !mayWrite, ProcessEnvironment.get("PATH").getOrElse("")),
      (fromRules ++ protectedPaths ++ homeRules ++ serviceData).distinct,
      network,
      cache,
      if mayWrite && copy.isEmpty then ToolLocks.map(home.resolve(_).nn) else Nil
    )

  /** The restriction an exact rule path has in `scope`, if any: a grant may have widened it. */
  private def exactLevel(policy: Policy, scope: ScopeId, path: Path): Option[Level] =
    val perm = policy.effective(scope, path)
    if !perm.canRead then Some(Level.Hidden)
    else if perm.classified then Some(Level.Secret)
    else if !perm.canWrite then Some(Level.ReadOnly)
    else None

  /** Paths in a writable root that other programs execute later, so no command may
    * change them: VCS metadata, editor settings, environment loaders and ATC's own.
    * When the policy lets commands write `.git`, only its hooks and configuration
    * stay read-only, so that commits work. */
  private def protectedIn(policy: Policy, scope: ScopeId, root: Path): List[Restriction] =
    val git = root.resolve(".git").nn
    val gitParts =
      // A worktree/submodule `.git` file (`gitdir: ...`) must stay read-only so a command
      // cannot repoint gitdir at attacker-controlled hooks/config.
      if policy.effective(scope, git).canWrite && !Files.isRegularFile(git, LinkOption.NOFOLLOW_LINKS) then
        GitExecutables.map(name => Restriction(Level.ReadOnly, Target.Exact(git.resolve(name).nn))) ++
          List(Restriction(Level.ReadOnly, Target.Anchored(git, "modules/**/{config,hooks}")))
      else List(Restriction(Level.ReadOnly, Target.Exact(git)))
    gitParts ++ ProjectProtected.map(name => Restriction(Level.ReadOnly, Target.Exact(root.resolve(name).nn)))

  /** Files in `.git` that make git run programs. */
  val GitExecutables: List[String] = List("hooks", "config", "config.worktree", "info/attributes")

  /** Project entries that editors, shells and ATC read and act on. */
  val ProjectProtected: List[String] = List(".atc", ".vscode", ".idea", ".envrc")

  /** Where package managers keep the data of the services they run (databases, logs), inside
    * system directories commands may read; hidden unless a policy root lies inside one. */
  val ServiceData: List[String] = if Platform.isWindows then Nil else List("/opt/homebrew/var", "/usr/local/var")

  /** Credentials and agent sockets in the home directory, hidden even when a root covers them. */
  val HomeSecrets: List[String] = List(
    ".ssh",
    ".aws",
    ".azure",
    ".gnupg",
    ".atc",
    ".config/gh",
    ".config/gcloud",
    ".docker",
    ".kube",
    ".netrc",
    ".npmrc",
    ".pypirc",
    ".git-credentials",
    ".password-store",
    ".config/git/credentials",
    ".cargo/credentials",
    ".cargo/credentials.toml",
    ".ivy2/.credentials",
    ".sbt/.credentials",
    ".sbt/1.0/server",
    ".gradle/gradle.properties",
    ".m2/settings.xml",
    ".m2/settings-security.xml",
    "Library/Keychains",
    ".local/share/keyrings",
  )

  /** Shell and session start-up files, read-only when a writable root covers the home directory. */
  val HomeStartup: List[String] = List(
    ".bashrc",
    ".bash_profile",
    ".bash_login",
    ".profile",
    ".zshrc",
    ".zprofile",
    ".zshenv",
    ".zlogin",
    ".config/fish",
    ".gitconfig",
    ".config/git",
    "Library/LaunchAgents",
    ".config/autostart",
    ".config/systemd",
  )

  /** Lock files the sbt launcher writes into its otherwise read-only home directories. */
  val ToolLocks: List[String] = List(
    ".sbt/boot/sbt.boot.lock",
    ".ivy2/.sbt.ivy.lock",
    ".ivy2/exclude_classifiers",
    ".ivy2/exclude_classifiers.lock"
  )

  /** Git's user configuration. Commands that may write read it (a commit needs the identity);
    * read-only commands do not, since it can hold tokens, and git gets an empty one instead. */
  val GitConfig: List[String] = List(".gitconfig", ".config/git/config")

  /** Toolchains and dependency caches under the home directory that commands may read:
    * JDKs and build tools, their dependency caches, language version managers, and the
    * directories on the `PATH` (`pathVariable`). For a read-only command (`readOnly`), a
    * `PATH` directory under the home directory counts only inside one of the named roots:
    * others hold personal scripts and other programs' files. Only existing directories are
    * listed. */
  def toolchain(home: Path, readOnly: Boolean, pathVariable: String): List[Path] =
    val named = List(
      ".sdkman/candidates",
      ".jdks",
      "Library/Java",
      ".cache/mill",
      ".cache/coursier",
      "Library/Caches/Coursier",
      ".ivy2",
      ".sbt",
      ".m2/repository",
      ".gradle/caches",
      ".gradle/wrapper",
      ".npm/_cacache",
      ".nvm/versions",
      ".cargo",
      ".rustup",
      ".pyenv",
      ".local/share/uv",
      ".local/bin",
      ".local/lib",
      "go/pkg/mod",
      "go/bin",
      ".deno",
      ".bun",
      ".elan",
      ".ghcup",
      ".opam",
      ".juliaup",
      ".volta",
      ".asdf",
      ".rbenv",
      ".local/share/mise",
      ".local/share/coursier",
      "Library/Application Support/Coursier",
      ".conda",
      "micromamba",
      "miniconda3",
      "anaconda3",
      "miniforge3",
    ).map(home.resolve(_).nn)
    val git = if readOnly then Nil else List(".config/git", ".gitconfig").map(home.resolve(_).nn)
    val javaHomes = (Option(System.getProperty("java.home")) ++ ProcessEnvironment.get("JAVA_HOME")).flatMap(safePath)
    def existing(paths: List[Path]) =
      paths.filter(p => p.isAbsolute && Files.exists(p)).map(PlatformPath.canonical)
    val roots = existing(named)
    val pathEntries =
      pathVariable.split(Platform.pathListSeparator).toList.flatMap: raw =>
        val trimmed =
          val s = raw.trim
          if Platform.isWindows && s.length >= 2 && s.startsWith("\"") && s.endsWith("\"") then s.drop(1).dropRight(1)
          else s
        safePath(trimmed)
    val path = existing(pathEntries)
      .filter(dir =>
        !readOnly || !PlatformPath.within(dir, home) || roots.exists(PlatformPath.within(dir, _))
      )
    (roots ++ existing(git ++ javaHomes) ++ path)
      // Never the home directory, a directory above it, or a file system root.
      .filter(p => !PlatformPath.within(home, p) && p.getParent != null)
      .distinct

  private def safePath(raw: String): Option[Path] =
    val trimmed = raw.trim
    if trimmed.isEmpty then None
    else
      try Some(Paths.get(trimmed).nn)
      catch case _: InvalidPathException => None

  /** Expand globs over all granted roots, including dependencies and read-only trees.
    * Missing a match would make that path visible to a command. */
  def masks(plan: SandboxPlan): List[(Level, Path)] =
    val exact = plan.restrictions.collect:
      case Restriction(level, Target.Exact(path)) if Files.exists(path, LinkOption.NOFOLLOW_LINKS) => (level, path)
    val componentPatterns = plan.restrictions.collect:
      case Restriction(level, Target.Component(glob)) =>
        val pattern = PathGlob.pattern(glob)
        (level, (p: Path) => Option(p.getFileName).exists(name => pattern.matcher(name.toString).matches()))
    val anchoredPatterns = plan.restrictions.collect:
      case Restriction(level, Target.Anchored(root, glob)) =>
        val pattern = PathGlob.pattern(glob)
        (
          level,
          root,
          (p: Path) =>
            PlatformPath.relativeTo(root, p).exists(rel => rel != "." && pattern.matcher(rel).matches()),
        )
    val policyRoots = (plan.writable ++ plan.readable).distinct
    val found = List.newBuilder[(Level, Path)]
    def scan(roots: List[Path], patterns: List[(Level, Path => Boolean)]): Unit =
      if patterns.nonEmpty then
        for
          root <- roots if !roots.exists(other => other != root && PlatformPath.within(root, other)) &&
            Files.exists(root)
        do
          Files.walkFileTree(
            root,
            new SimpleFileVisitor[Path]:
              private def check(path: Path): FileVisitResult =
                val level =
                  patterns.iterator.collect { case (level, matches) if matches(path) => level }.minByOption(_.ordinal)
                level.foreach(l => found += ((l, path)))
                if level.exists(_ != Level.ReadOnly) then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
              override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult = check(dir)
              override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
                check(file)
                FileVisitResult.CONTINUE
              override def visitFileFailed(file: Path, error: java.io.IOException): FileVisitResult =
                error match
                  case _: java.nio.file.NoSuchFileException => FileVisitResult.CONTINUE
                  case _ => throw error
          )
    scan(policyRoots, componentPatterns ++ anchoredPatterns.map((l, _, fn) => (l, fn)))
    // Also honor explicit anchored restrictions targeting paths inside the toolchain bundle.
    val toolchainAnchored = anchoredPatterns.filter((_, root, _) =>
      plan.toolchain.exists(t => PlatformPath.within(root, t) || PlatformPath.within(t, root)) &&
        !policyRoots.exists(p => PlatformPath.within(root, p))
    )
    if toolchainAnchored.nonEmpty then
      val tcRoots = toolchainAnchored.map(_._2).distinct
      scan(tcRoots, toolchainAnchored.map((l, _, fn) => (l, fn)))
    // A later read-only bind must never bring a hidden file or subtree back into view.
    val levels = (exact ++ found.result()).groupMapReduce(_._2)(_._1)((a, b) => if a.ordinal < b.ordinal then a else b)
    def covered(path: Path): Boolean =
      val parent = path.getParent
      parent != null && (levels.get(parent).exists(_ != Level.ReadOnly) || covered(parent))
    levels.iterator.collect { case (path, level) if !covered(path) => (level, path) }.toList
