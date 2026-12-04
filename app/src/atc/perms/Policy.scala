package atc.perms

import atc.platform.PlatformPath

import java.nio.file.{Files, LinkOption, Path}
import java.util.LinkedHashMap
import java.util.Map as JMap
import java.util.concurrent.atomic.AtomicLong
import scala.collection.concurrent.TrieMap
import scala.collection.mutable

/** The identity of a permission scope. [[ScopeId.Base]] is the session-wide
  * base scope; every `request*` block opens a child of the scope its capability
  * came from. Capabilities carry their scope id, so a leaked capability is
  * refused once its block has closed. */
opaque type ScopeId = Long
object ScopeId:
  /** The base scope: the configured rules plus the grants the user made "for the session". */
  val Base: ScopeId = 0L
  private[perms] def apply(id: Long): ScopeId = id

/** One configured file rule. Missing fields mean "no constraint from this rule".
  *
  * `grantsWithin` marks a rule from a project config and names the folder its
  * `.atc` sits in: such a rule grants only inside that folder (the project
  * you opened) while its ceiling applies wherever it matches. A rule without
  * it comes from a granting layer and grants wherever it matches. */
final case class FileRule(
  pattern: PathPattern,
  access: Option[Access],
  classified: Option[Boolean],
  locked: Boolean = false,
  grantsWithin: Option[Path] = None,
):
  /** Whether this rule may grant `p` access, or only restrict it. */
  def grants(p: Path): Boolean = grantsWithin.forall(PlatformPath.within(p, _))

  /** A rule that only marks paths classified; the summary folds these. */
  def classifiedOnly: Boolean = classified.contains(true) && access.isEmpty && !locked

  def describe: String =
    val parts = List(
      access.map(a => s"access=${a.label}"),
      classified.filter(identity).map(_ => "classified"),
      Option.when(locked)("locked"),
    ).flatten
    val note = grantsWithin.filter(_ => access.exists(_ != Access.None))
      .map(root => s"from the project config, granting only inside ${PlatformPath.portable(root)}")
    s"$pattern: ${if parts.isEmpty then "(no constraint)" else parts.mkString(", ")}${note.fold("")(n => s" ($n)")}"

/** A grant the user made for the session, as `/perms` lists it and `/perms revoke` removes it. */
enum SessionGrant:
  case File(path: Path, access: Access)
  case Memory(namespace: String, access: Access)
  case Command(pattern: String)
  case Host(pattern: String)

  def describe: String = this match
    case File(path, access) => s"${access.label} on ${PlatformPath.portable(path)}"
    case Memory(namespace, access) => s"memory ${access.label} on $namespace"
    case Command(pattern) => s"commands: $pattern"
    case Host(pattern) => s"hosts: $pattern"

/** A permission scope opened by a `request*` call. Its grants add to those
  * of its ancestors; the base scope holds the session grants. */
private[perms] final class Scope(val id: ScopeId, val parent: Option[Scope]):
  @volatile var fileGrants: List[(Path, Access)] = Nil
  @volatile var memoryGrants: List[(String, Access)] = Nil
  @volatile var commands: List[String] = Nil
  @volatile var hosts: List[String] = Nil
  def chain: List[Scope] = this :: parent.toList.flatMap(_.chain)

/** The permission policy: configured rules + session grants + open scopes.
  *
  * Effective file permission of a path `p` in scope `s`:
  *
  *  - configuration: a path's access is what some rule grants it, clamped by
  *    every rule that matches. A rule matching `p` or an ancestor of `p` grants
  *    `p` its `access` (except a project rule outside its own project, which
  *    only clamps) and the minimum over all matching rules is the ceiling
  *    (unmatched: no grant at all, and no ceiling). So a subfolder inherits
  *    its parent's permission and can only be made stricter by a more specific
  *    rule; a project config can open its own tree but never reach outside it,
  *    and never past a limit a granting layer set. `classified` and `locked`
  *    hold if any matching rule says so, from any layer.
  *  - grants (from `request*`, once or for the session) can only widen
  *    access, never remove classification, and are ignored for locked paths.
  *
  * `denyCommands` / `denyHosts` are the other direction: patterns that are
  * refused outright. They are checked at the point of use, so no grant, open
  * scope or "allow for the session" can reach past them, and a `request*` that
  * would permit a denied command or host fails at once instead of prompting.
  */
final class Policy(
  val rules: List[FileRule],
  baseCommands: List[String],
  baseHosts: List[String],
  prompter: PermissionPrompter,
  denyCommands: List[String] = Nil,
  denyHosts: List[String] = Nil,
  private[atc] val environmentRules: List[EnvironmentRule] = Nil,
  denyEnv: List[String] = Nil,
  val memoryRules: List[MemoryRule] = Nil,
):
  private val base = Scope(ScopeId.Base, None)
  private val scopes = TrieMap[ScopeId, Scope](ScopeId.Base -> base)
  private val nextId = AtomicLong(1L)
  /** The sandbox mode. The type system already denies what the mode forbids
    * (the preamble hands out only the mode's capabilities); the checks below
    * make the host refuse it too, so nothing depends on the REPL alone. */
  @volatile var mode: Mode = Mode.Full

  private def scope(id: ScopeId): Scope =
    scopes.getOrElse(
      id,
      throw SecurityException(s"Permission scope $id is not open (the capability escaped its block?)")
    )

  /** Refuse an operation on a handle, such as a spawned `Process`, after its
    * scope closes. This is the same check applied to an escaped capability. */
  def requireScopeOpen(id: ScopeId): Unit =
    val _ = scope(id)

  /** Whether a capability in `caller` may reach a handle created in `owned`.
    * Both scopes must remain open and belong to the same chain, meaning one is
    * the other or its ancestor. Closing a `request*` scope therefore makes its
    * handles unreachable from the base scope. */
  def scopeVisibleFrom(caller: ScopeId, owned: ScopeId): Boolean =
    (scopes.get(caller), scopes.get(owned)) match
      case (Some(c), Some(o)) =>
        c.chain.exists(_.id == owned) || o.chain.exists(_.id == caller)
      case _ => false

  // ── files ─────────────────────────────────────────────────────────

  private val matchingRulesCache =
    new LinkedHashMap[Path, List[FileRule]](256, 0.75f, true):
      override def removeEldestEntry(eldest: JMap.Entry[Path, List[FileRule]]): Boolean =
        size > Policy.MatchingRulesCacheSize

  /** The configured rules matching a canonical path (itself or an ancestor).
    *
    * A rule that matches a directory matches every path below it too: a
    * component glob matches a component still present in descendants, an
    * anchored glob always adds a `**`-suffixed descendant variant, and an exact path
    * covers its whole subtree. A child's matching set is therefore exactly its
    * parent's set plus the rules that newly match the child, which memoizes
    * the scan per directory instead of per entry. [[configPerm]]'s aggregation
    * is order-independent, so the parent-first ordering changes nothing.
    */
  private def matchingRules(p: Path): List[FileRule] = matchingRulesCache.synchronized:
    matchingRulesCache.get(p) match
      case null =>
        val computed = Option(p.getParent) match
          case Some(parent) =>
            val inherited = matchingRules(parent)
            if inherited.isEmpty then rules.filter(_.pattern.matchesChild(p))
            else
              val inheritedSet = inherited.toSet
              inherited ::: rules.filter(r => !inheritedSet.contains(r) && r.pattern.matchesChild(p))
          case None => rules.filter(_.pattern.matches(p))
        matchingRulesCache.put(p, computed)
        computed
      case found => found

  /** The lowest access any configured rule matching `p` allows: no rule saved for `p` can
    * grant more. `p` must be canonical. */
  def ceiling(p: Path): Access = matchingRules(p).flatMap(_.access).minOption.getOrElse(Access.Write)

  /** Permission from the configuration only. `p` must be canonical. */
  def configPerm(p: Path): Perm =
    val matching = matchingRules(p)
    // Nothing grants by default; every matching rule is a ceiling, so the most
    // restrictive one wins however many layers wrote it.
    val granted = matching.filter(_.grants(p)).flatMap(_.access).maxOption.getOrElse(Access.None)
    val ceiling = matching.flatMap(_.access).minOption.getOrElse(Access.Write)
    Perm(
      granted.min(ceiling),
      classified = matching.exists(_.classified.contains(true)),
      locked = matching.exists(_.locked)
    )

  private def grantedAccess(s: Scope, p: Path): Access =
    s.chain.flatMap(_.fileGrants).collect { case (granted, access) if PlatformPath.within(p, granted) => access }
      .maxOption.getOrElse(Access.None)

  /** Effective permission in `scopeId`. `p` must be canonical. */
  def effective(scopeId: ScopeId, p: Path): Perm =
    val currentScope = scope(scopeId)
    val configured = configPerm(p)
    val perm =
      if configured.locked then configured
      else configured.copy(access = configured.access.max(grantedAccess(currentScope, p)))
    if mode.allowsWrite then perm else perm.copy(access = perm.access.min(Access.Read))

  def requestFile(parentId: ScopeId, p: Path, access: Access, reason: String): ScopeId =
    val parent = scope(parentId)
    val shown = PlatformPath.portable(p)
    if access == Access.Write && !mode.allowsWrite then
      throw SecurityException(
        s"Access denied: the sandbox is in ${mode.label} mode; writing '$shown' cannot be granted"
      )
    val current = effective(parentId, p)
    // A grant on `p` would also raise every stricter unlocked rule below it, so
    // a request that needs no approval opens its scope without one.
    if current.access >= access then openScope(parent)
    else
      if current.locked then
        throw SecurityException(s"Access denied: '$shown' is locked to ${current.access.label} by the configuration")
      val alsoChanges = widenedSubpaths(parentId, p, access)
      decide(FileRequest(p, access, current, reason, alsoChanges, ceiling(p)), s"${access.label} on '$shown'") {
        base.synchronized:
          if !base.fileGrants.contains(p -> access) then base.fileGrants ::= (p -> access)
      }
      openScope(parent, fileGrants = List(p -> access))

  /** Configured unlocked rules strictly beneath `p` whose effective access would be raised to
    * `access` if a grant on `p` is approved, formatted as `label (from -> to)`. */
  private def widenedSubpaths(parentId: ScopeId, p: Path, access: Access): List[String] =
    if Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS) then Nil
    else
      val isDir = Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)
      val exactTargets = mutable.LinkedHashSet[Path]()
      val patternEntries = mutable.LinkedHashSet[String]()
      val entries = mutable.LinkedHashSet[String]()
      def strictestAccess(raw: String, fallback: Access): Access =
        rules.filter(_.pattern.raw == raw).flatMap(_.access).minOption.getOrElse(fallback)
      rules.foreach: rule =>
        rule.access.filter(_ < access).foreach: ruleAccess =>
          if !rule.locked then
            rule.pattern.descendantUnder(p, isDir).foreach:
              case PathPattern.Descendant.Exact(target) =>
                if exactTargets.add(target) then
                  val sub = effective(parentId, target)
                  if !sub.locked && sub.access < access then
                    val label = PlatformPath.portable(p.relativize(target).nn)
                    entries += s"$label (${sub.access.label} -> ${access.label})"
              case PathPattern.Descendant.Anchored(root, raw) =>
                if patternEntries.add(raw) && !effective(parentId, root).locked &&
                  !rules.exists(r => r.locked && r.pattern.raw == raw)
                then
                  val from = strictestAccess(raw, ruleAccess)
                  entries += s"$raw (${from.label} -> ${access.label})"
              case PathPattern.Descendant.Component(_, Some(literal)) =>
                val sample = p.resolve(literal).nn
                val sub = effective(parentId, sample)
                if !sub.locked && sub.access < access then
                  entries += s"$literal (${sub.access.label} -> ${access.label})"
              case PathPattern.Descendant.Component(raw, None) =>
                if patternEntries.add(raw) && !rules.exists(r => r.locked && r.pattern.raw == raw) then
                  val from = strictestAccess(raw, ruleAccess)
                  entries += s"$raw (${from.label} -> ${access.label})"
      entries.toList

  // ── memory ────────────────────────────────────────────────────────

  /** The lowest access any configured memory rule matching `key` allows: no saved rule can grant more. */
  def memoryCeiling(key: String): Access =
    memoryRules.filter(_.pattern.matches(key)).flatMap(_.access).minOption.getOrElse(Access.Write)

  /** Configured memory permission for canonical `key` (or namespace). */
  def configMemoryPerm(key: String): Perm =
    val matching = memoryRules.filter(_.pattern.matches(key))
    val granted = matching.filter(_.grants(key)).flatMap(_.access).maxOption.getOrElse(Access.None)
    val ceiling = matching.flatMap(_.access).minOption.getOrElse(Access.Write)
    Perm(
      granted.min(ceiling),
      classified = matching.exists(_.classified.contains(true)),
      locked = matching.exists(_.locked),
    )

  private def grantedMemoryAccess(s: Scope, key: String): Access =
    s.chain.flatMap(_.memoryGrants).collect { case (ns, access) if MemoryKey.within(key, ns) => access }
      .maxOption.getOrElse(Access.None)

  /** Effective memory permission in `scopeId` for canonical `key` (or namespace). */
  def effectiveMemory(scopeId: ScopeId, key: String): Perm =
    val currentScope = scope(scopeId)
    val configured = configMemoryPerm(key)
    val perm =
      if configured.locked then configured
      else configured.copy(access = configured.access.max(grantedMemoryAccess(currentScope, key)))
    if mode.allowsWrite then perm else perm.copy(access = perm.access.min(Access.Read))

  /** Whether `scopeId` holds read access to any memory namespace (root or sub-namespace). */
  def hasAnyMemoryRead(scopeId: ScopeId): Boolean =
    val currentScope = scope(scopeId)
    effectiveMemory(scopeId, MemoryScope.Project.label).canRead ||
    effectiveMemory(scopeId, MemoryScope.Global.label).canRead ||
    currentScope.chain.exists(_.memoryGrants.exists((ns, acc) =>
      acc >= Access.Read && effectiveMemory(scopeId, ns).canRead
    )) ||
    memoryRules.exists(r =>
      r.access.exists(_ >= Access.Read) &&
        !r.pattern.matches(MemoryScope.Project.label) &&
        !r.pattern.matches(MemoryScope.Global.label)
    )

  def requestMemory(parentId: ScopeId, rawNamespace: String, access: Access, reason: String): ScopeId =
    val namespace = MemoryKey.normalizeNamespace(rawNamespace)
    val parent = scope(parentId)
    if access == Access.Write && !mode.allowsWrite then
      throw SecurityException(
        s"Access denied: the sandbox is in ${mode.label} mode; writing memory '$namespace' cannot be granted"
      )
    val current = effectiveMemory(parentId, namespace)
    if current.access >= access then openScope(parent)
    else
      if current.locked then
        throw SecurityException(
          s"Access denied: memory '$namespace' is locked to ${current.access.label} by the configuration"
        )
      val alsoChanges = widenedMemorySubpaths(parentId, namespace, access)
      decide(
        MemoryRequest(namespace, access, current, reason, alsoChanges, memoryCeiling(namespace)),
        s"memory ${access.label} on '$namespace'",
      ) {
        base.synchronized:
          if !base.memoryGrants.contains(namespace -> access) then base.memoryGrants ::= (namespace -> access)
      }
      openScope(parent, memoryGrants = List(namespace -> access))

  /** Configured unlocked memory rules strictly beneath `namespace` whose effective access
    * would be raised to `access` if a grant on `namespace` is approved. */
  private def widenedMemorySubpaths(parentId: ScopeId, namespace: String, access: Access): List[String] =
    val exactTargets = mutable.LinkedHashSet[String]()
    val patternEntries = mutable.LinkedHashSet[String]()
    val entries = mutable.LinkedHashSet[String]()
    def strictestAccess(raw: String, fallback: Access): Access =
      memoryRules.filter(_.pattern.raw == raw).flatMap(_.access).minOption.getOrElse(fallback)
    memoryRules.foreach: rule =>
      rule.access.filter(_ < access).foreach: ruleAccess =>
        if !rule.locked then
          rule.pattern.descendantUnder(namespace).foreach:
            case MemoryPattern.Descendant.Exact(target) =>
              if exactTargets.add(target) then
                val sub = effectiveMemory(parentId, target)
                if !sub.locked && sub.access < access then
                  entries += s"$target (${sub.access.label} -> ${access.label})"
            case MemoryPattern.Descendant.Anchored(raw) =>
              if patternEntries.add(raw) && !memoryRules.exists(r => r.locked && r.pattern.raw == raw) then
                val from = strictestAccess(raw, ruleAccess)
                entries += s"$raw (${from.label} -> ${access.label})"
            case MemoryPattern.Descendant.Component(raw, Some(literal)) =>
              val sample = s"$namespace/$literal"
              val sub = effectiveMemory(parentId, sample)
              if !sub.locked && sub.access < access then
                entries += s"$literal (${sub.access.label} -> ${access.label})"
            case MemoryPattern.Descendant.Component(raw, None) =>
              if patternEntries.add(raw) && !memoryRules.exists(r => r.locked && r.pattern.raw == raw) then
                val from = strictestAccess(raw, ruleAccess)
                entries += s"$raw (${from.label} -> ${access.label})"
    entries.toList

  // ── commands ──────────────────────────────────────────────────────

  /** What may run without asking in `s`: the configured patterns plus what the
    * user granted in this scope or one enclosing it. */
  private def commandPatterns(s: Scope): List[String] = baseCommands ++ s.chain.flatMap(_.commands)

  /** The `denyCommands` pattern refusing `commandLine`, if any. */
  def commandDenied(commandLine: String): Option[String] =
    denyCommands.find(GlobMatcher.matchesCommand(commandLine, _))

  def commandAllowed(scopeId: ScopeId, commandLine: String): Boolean =
    mode.allowsExec && commandDenied(commandLine).isEmpty && permits(commandPatterns(scope(scopeId)), commandLine)

  /** A line that sets a variable (`NAME=value command`) is permitted only by a pattern that
    * names one too (and an assignment pattern never authorizes a bare command): `*` or `*.sh`
    * permits commands, and `*LOG=*` permits matching assignments on already-permitted commands.
    * Deny patterns match without this restriction. */
  private def permits(patterns: List[String], commandLine: String): Boolean =
    val assigning = GlobMatcher.startsWithAssignment(commandLine)
    patterns.exists(p =>
      (assigning == GlobMatcher.startsWithAssignment(p)) && GlobMatcher.permitsCommand(commandLine, p)
    )

  /** The `denyEnv` pattern refusing overrides of `variable`, if any. */
  def envDenied(variable: String): Option[String] =
    denyEnv.find(EnvironmentRule.matchesName(variable, _))

  /** Whether `variable=value` is pre-approved by configured `env` rules (and not refused by `denyEnv`). */
  def envPreapproved(variable: String, value: String): Boolean =
    envDenied(variable).isEmpty && environmentRules.exists(rule => rule.matches(variable) && rule.allows(value))

  /** Refuse any pattern in `requested` that collides with `denyCommands` (in either direction). */
  private[atc] def refuseDeniedCommands(requested: List[String]): Unit =
    refuseDenied("command", normalized(requested), denyCommands, GlobMatcher.matchesCommand)

  def requestExec(
    parentId: ScopeId,
    requested: List[String],
    reason: String,
    environment: List[String] = Nil,
    stages: List[String] = Nil
  ): ScopeId =
    val commands = normalized(requested)
    val parent = scope(parentId)
    if !mode.allowsExec then
      throw SecurityException(s"Access denied: the sandbox is in ${mode.label} mode; commands cannot be run")
    refuseDeniedEnv(commands)
    val checkedCommands = commands.flatMap: cmd =>
      val bare = GlobMatcher.stripLeadingAssignments(cmd)
      if bare.nonEmpty && bare != cmd then List(cmd, bare) else List(cmd)
    refuseDenied("command", checkedCommands.distinct, denyCommands, GlobMatcher.matchesCommand)
    // A pattern counts as held when its own spelling is permitted, which does not make
    // it a subset: `./run.sh` is held under `*.sh` yet would also permit `./run.sh -x`.
    // The scope therefore holds only the patterns the user approved.
    val missing = commands.filterNot(permits(commandPatterns(parent), _))
    if missing.nonEmpty then
      val shownEnv =
        if environment.isEmpty then Nil
        else
          val missingAssignments = missing.flatMap(GlobMatcher.leadingAssignment).toSet
          environment.filter(missingAssignments.contains)
      val shownStages =
        if stages.isEmpty then Nil
        else
          val missingSet = missing.toSet
          stages.filter: stage =>
            missingSet.contains(stage) || shownEnv.exists(assignment => missingSet.contains(s"$assignment $stage"))
      decide(ExecRequest(missing, reason, shownEnv, shownStages), s"commands ${missing.mkString(", ")}") {
        base.synchronized:
          base.commands = (base.commands ++ missing).distinct
      }
    openScope(parent, commands = missing)

  /** Refuse a `requestExec` whose leading `NAME=` pattern collides with `denyEnv`. */
  private def refuseDeniedEnv(requested: List[String]): Unit =
    val hits =
      for
        pattern <- requested
        name <- GlobMatcher.leadingAssignmentName(pattern).toList
        denied <- denyEnv
        if EnvironmentRule.matchesName(name, denied) || EnvironmentRule.matchesName(denied, name)
      yield s"'$pattern' (denyEnv pattern '$denied')"
    if hits.nonEmpty then
      throw SecurityException(
        s"Access denied by the configuration: the command ${if hits.size == 1 then "pattern" else "patterns"} " +
          s"${hits.distinct.mkString(", ")} may not be granted, so the user is not asked. " +
          "Do not retry: report this to the user instead."
      )

  // ── network ───────────────────────────────────────────────────────

  private def hostPatterns(s: Scope): List[String] = baseHosts ++ s.chain.flatMap(_.hosts)

  /** The `denyHosts` pattern refusing `host`, if any. */
  def hostDenied(host: String): Option[String] = denyHosts.find(GlobMatcher.matchesHost(host, _))

  def hostAllowed(scopeId: ScopeId, host: String): Boolean =
    mode.allowsNetwork && hostDenied(host).isEmpty &&
      hostPatterns(scope(scopeId)).exists(GlobMatcher.matchesHost(host, _))

  def requestNet(parentId: ScopeId, requested: List[String], reason: String): ScopeId =
    val hosts = normalized(requested)
    val parent = scope(parentId)
    if !mode.allowsNetwork then
      throw SecurityException(s"Access denied: the sandbox is in ${mode.label} mode; the network is not reachable")
    refuseDenied("host", hosts, denyHosts, GlobMatcher.matchesHost)
    // Coverage is by glob/canonical-host matching, not textual equality. In
    // particular, a standing `*` grant needs no prompt for a concrete host and
    // an exact `::1` grant covers the equivalent expanded IPv6 spelling.
    val missing = hosts.filterNot(host => hostPatterns(parent).exists(GlobMatcher.matchesHost(host, _)))
    if missing.nonEmpty then
      decide(NetRequest(missing, reason), s"hosts ${missing.mkString(", ")}") {
        base.synchronized:
          base.hosts = (base.hosts ++ missing).distinct
      }
    openScope(parent, hosts = missing)

  /** Requested patterns trimmed, without blanks or duplicates, and sorted, so that the
    * prompt and the decision notes list them in the same order. */
  private def normalized(patterns: List[String]): List[String] = patterns.map(_.trim).filter(_.nonEmpty).distinct.sorted

  /** Refuse a `request*` whose patterns collide with the deny list, before the
    * user is asked: a request is a widening, and the deny list is exactly what
    * may not be widened into. Two patterns collide when either one, read as a
    * concrete command line or host name, matches the other. With
    * `denyCommands: ["rm *"]` that refuses `requestExec(Set("rm -rf build"))`,
    * which the deny pattern covers, and `requestExec(Set("rm*"))`, which would
    * cover the deny pattern. */
  private def refuseDenied(
    what: String,
    requested: List[String],
    denied: List[String],
    matches: (String, String) => Boolean
  ): Unit =
    val hits =
      for
        requestedPattern <- requested
        deniedPattern <- denied
        if matches(requestedPattern, deniedPattern) || matches(deniedPattern, requestedPattern)
      yield s"'$requestedPattern' (deny pattern '$deniedPattern')"
    if hits.nonEmpty then
      throw SecurityException(
        s"Access denied by the configuration: the $what ${if hits.size == 1 then "pattern" else "patterns"} " +
          s"${hits.distinct.mkString(", ")} may not be granted, so the user is not asked. " +
          "Do not retry: report this to the user instead."
      )

  // ── scopes ────────────────────────────────────────────────────────

  /** Put `request` to the user. Denial throws (`what` names what was refused);
    * "allow for the session" also runs `remember`, which records the grant on
    * the base scope. Returns normally when the caller may open its scope. */
  private def decide(request: PermissionRequest, what: String)(remember: => Unit): Unit =
    val decision = prompter.ask(request)
    recordDecision(decision, what)
    decision match
      case Decision.Deny => throw SecurityException(s"Access denied by the user: $what")
      case Decision.Revise(_) =>
        throw SecurityException(s"Permission request not approved: $what. The user supplied instructions to revise it.")
      case Decision.AllowOnce => ()
      case Decision.AllowSession | Decision.AllowAlways => remember

  /** Record a user approval/denial/revision decision made by a host-mediated prompt
    * (such as skill creation) so the model receives the same fenced decision summary
    * and replanning signal as `request*` permission prompts. */
  private[atc] def recordDecision(decision: Decision, what: String): Unit =
    decisionLog.synchronized:
      decisionLog += (decision -> what)

  /** Every decision the user made at a prompt, in order, with what it was
    * about as a phrase (`write on '/tmp/x'`, `commands npm *`). The agent
    * reads what was added during a tool call and tells the model in that
    * call's result, since the model cannot see the pop-ups: it would otherwise
    * take an "allow once" for a standing grant, or a later "no" for a
    * revocation. The system prompt never changes with a decision, so every
    * request keeps its cached prefix. */
  private val decisionLog = mutable.ListBuffer[(Decision, String)]()
  def decisionCount: Int = decisionLog.synchronized:
    decisionLog.length

  def decisionsSince(count: Int): List[(Decision, String)] = decisionLog.synchronized:
    decisionLog.drop(count).toList

  private def openScope(
    parent: Scope,
    fileGrants: List[(Path, Access)] = Nil,
    memoryGrants: List[(String, Access)] = Nil,
    commands: List[String] = Nil,
    hosts: List[String] = Nil
  ): ScopeId =
    val s = Scope(ScopeId(nextId.getAndIncrement()), Some(parent))
    s.fileGrants = fileGrants
    s.memoryGrants = memoryGrants
    s.commands = commands
    s.hosts = hosts
    scopes.put(s.id, s)
    s.id

  def closeScope(id: ScopeId): Unit = if id != ScopeId.Base then scopes.remove(id)

  /** Forget everything decided during the session: the "allow for the session"
    * grants and every scope still open (a `request*` block whose capability
    * outlived it). The configured rules, the deny lists, and the mode stay. */
  def resetSession(): Unit =
    scopes.filterInPlace((id, _) => id == ScopeId.Base)
    base.synchronized:
      base.fileGrants = Nil
      base.memoryGrants = Nil
      base.commands = Nil
      base.hosts = Nil
    decisionLog.synchronized:
      decisionLog.clear()
    matchingRulesCache.synchronized:
      matchingRulesCache.clear()

  def openScopeCount: Int = scopes.size - 1

  /** Structured, read-only view of the configured policy rules for IDE clients. */
  private[atc] def snapshot: Policy.Snapshot =
    val (classifiedOnly, explicit) = rules.partition(_.classifiedOnly)
    val (classifiedMemOnly, explicitMem) = memoryRules.partition(_.classifiedOnly)
    val envDesc =
      if environmentRules.isEmpty then None
      else Some(PermissionRequest.visible(EnvironmentRule.describe(environmentRules)))
    Policy.Snapshot(
      fileRules = explicit,
      classifiedPatterns = classifiedOnly.map(_.pattern.toString),
      commands = baseCommands,
      denyCommands = denyCommands,
      hosts = baseHosts,
      denyHosts = denyHosts,
      environment = envDesc,
      denyEnvironment = denyEnv.map(PermissionRequest.visible),
      openScopes = openScopeCount,
      memoryRules = explicitMem,
      classifiedMemoryPatterns = classifiedMemOnly.map(_.pattern.toString),
    )

  /** Current session grants, in display order. Configuration rules are separate. */
  def sessionGrants: List[SessionGrant] =
    base.fileGrants.reverse.distinct.map((path, access) => SessionGrant.File(path, access)) ++
      base.memoryGrants.reverse.distinct.map((ns, access) => SessionGrant.Memory(ns, access)) ++
      base.commands.distinct.map(SessionGrant.Command(_)) ++ base.hosts.distinct.map(SessionGrant.Host(_))

  /** The session file grants. Every change replaces the list, so a caller can
    * tell by reference whether they changed. */
  private[perms] def sessionFileGrants: List[(Path, Access)] = base.fileGrants

  /** Remove a session grant from future permission checks. Existing processes are managed by /kill. */
  def revoke(grant: SessionGrant): Unit = base.synchronized:
    grant match
      case SessionGrant.File(path, access) => base.fileGrants = base.fileGrants.filterNot(_ == (path -> access))
      case SessionGrant.Memory(ns, access) => base.memoryGrants = base.memoryGrants.filterNot(_ == (ns -> access))
      case SessionGrant.Command(pattern) => base.commands = base.commands.filterNot(_ == pattern)
      case SessionGrant.Host(pattern) => base.hosts = base.hosts.filterNot(_ == pattern)

  /** Number of canonical paths currently memoized (tests and diagnostics). */
  private[atc] def matchingRulesCacheSize: Int = matchingRulesCache.synchronized(matchingRulesCache.size)

  /** Human-readable summary for the UI (`/perms`): the configuration, the mode
    * and what the user granted for the session. */
  def summary: String = render(withSession = true)

  /** The same without the session grants: what the system prompt states.
    * Grants reach the model through the tool results instead, so the prompt
    * prefix does not change after a grant (a mode switch rebuilds it; see
    * `decisionsSince`). */
  def configSummary: String = render(withSession = false)

  private def render(withSession: Boolean): String =
    // Rules that only mark paths classified are folded into one line; there are
    // a dozen of them in a normal config and each says the same thing.
    val (classifiedOnly, explicit) = rules.partition(_.classifiedOnly)
    def listOf(patterns: List[String]) = if patterns.isEmpty then "(none)" else patterns.mkString(", ")
    def session(patterns: List[String]) =
      val unique = patterns.distinct
      if !withSession || unique.isEmpty then "" else s"  + session: ${unique.mkString(", ")}"
    val lines = List.newBuilder[String]
    lines += s"Mode: ${mode.label} (${mode.description})"
    lines += "File rules (strictest matching rule wins; unmatched paths are inaccessible):"
    lines ++= explicit.map(r => s"  ${r.describe}")
    if classifiedOnly.nonEmpty then
      lines += s"  classified patterns: ${classifiedOnly.map(_.pattern).mkString(", ")}"
    if withSession && base.fileGrants.nonEmpty then
      lines += "Session file grants:"
      lines ++= base.fileGrants.reverse.distinct.map((p, a) => s"  ${PlatformPath.portable(p)}: ${a.label}")
    val (classifiedMemOnly, explicitMem) = memoryRules.partition(_.classifiedOnly)
    if explicitMem.nonEmpty || classifiedMemOnly.nonEmpty || (withSession && base.memoryGrants.nonEmpty) then
      lines += "Memory rules (strictest matching rule wins; unmatched namespaces are inaccessible):"
      lines ++= explicitMem.map(r => s"  ${r.describe}")
      if classifiedMemOnly.nonEmpty then
        lines += s"  classified patterns: ${classifiedMemOnly.map(_.pattern).mkString(", ")}"
      if withSession && base.memoryGrants.nonEmpty then
        lines += "Session memory grants:"
        lines ++= base.memoryGrants.reverse.distinct.map((ns, a) => s"  $ns: ${a.label}")
    lines += s"Commands: ${listOf(baseCommands)}${session(base.commands)}"
    if denyCommands.nonEmpty then lines += s"  always refused: ${denyCommands.mkString(", ")}"
    lines += s"Hosts:    ${listOf(baseHosts)}${session(base.hosts)}"
    if denyHosts.nonEmpty then lines += s"  always refused: ${denyHosts.mkString(", ")}"
    if environmentRules.nonEmpty || denyEnv.nonEmpty then
      val envText =
        if environmentRules.isEmpty then "(none)"
        else PermissionRequest.visible(EnvironmentRule.describe(environmentRules))
      lines += s"Env:      $envText"
      if denyEnv.nonEmpty then lines += s"  always refused: ${denyEnv.map(PermissionRequest.visible).mkString(", ")}"
    lines.result().mkString("\n")

object Policy:
  /** Read-only structured snapshot of configured policy rules (never includes raw env values). */
  private[atc] final case class Snapshot(
    fileRules: List[FileRule],
    classifiedPatterns: List[String],
    commands: List[String],
    denyCommands: List[String],
    hosts: List[String],
    denyHosts: List[String],
    environment: Option[String],
    denyEnvironment: List[String],
    openScopes: Int,
    memoryRules: List[MemoryRule] = Nil,
    classifiedMemoryPatterns: List[String] = Nil,
  )

  /** `matchingRules`' memo is bounded so a huge walk cannot keep an unbounded
    * number of entries alive; eviction only costs recomputation, never a
    * wrong answer, because the rules themselves are immutable. */
  private val MatchingRulesCacheSize = 16384
