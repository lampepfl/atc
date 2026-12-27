package atc.perms

import atc.concurrent.StateRef
import atc.platform.PlatformPath

import java.net.URI
import java.nio.file.{Files, LinkOption, Path}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong
import scala.collection.concurrent.TrieMap
import scala.collection.mutable
import scala.concurrent.duration.*

/** The identity of a permission scope. [[ScopeId.Base]] is the session-wide
  * base scope; every `request*` block opens a child of the scope its capability
  * came from. Capabilities carry their scope id, so a leaked capability is
  * refused once its block has closed. */
opaque type ScopeId = Long
object ScopeId:
  /** The base scope: the configured rules plus the grants the user made "for the session". */
  val Base: ScopeId = 0L
  private[perms] def apply(id: Long): ScopeId = id

/** How a pattern can match targets strictly beneath a requested path or memory namespace. */
private[perms] enum Descendant[+K]:
  case Exact(target: K, label: String)
  case Anchored(checkRoot: K, raw: String)
  case LiteralComponent(sample: K, literal: String)
  case GlobComponent(raw: String)

/** Shared contract for hierarchical permission rules ([[FileRule]] and [[MemoryRule]]). */
private[perms] trait RuleLike[-K]:
  def access: Option[Access]
  def classified: Option[Boolean]
  def locked: Boolean
  private[perms] def rawPattern: String
  def grants(key: K): Boolean
  protected def grantNote: Option[String]

  /** A rule that only marks targets classified; summaries fold these. */
  def classifiedOnly: Boolean = classified.contains(true) && access.isEmpty && !locked

  def describe: String =
    val parts = List(
      access.map(a => s"access=${a.label}"),
      classified.filter(identity).map(_ => "classified"),
      Option.when(locked)("locked"),
    ).flatten
    val constraint = if parts.isEmpty then "(no constraint)" else parts.mkString(", ")
    s"$rawPattern: $constraint${grantNote.fold("")(n => s" ($n)")}"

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
) extends RuleLike[Path]:
  private[perms] def rawPattern: String = pattern.raw

  /** Whether this rule may grant `p` access, or only restrict it. */
  def grants(p: Path): Boolean = grantsWithin.forall(PlatformPath.within(p, _))

  protected def grantNote: Option[String] =
    grantsWithin
      .filter(_ => access.exists(_ != Access.None))
      .map(root => s"from the project config, granting only inside ${PlatformPath.portable(root)}")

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
    case Host(pattern) =>
      if NetworkPattern.isUrlPattern(pattern) then s"url: $pattern" else s"hosts: $pattern"

/** Immutable bundle of grants attached to a [[Scope]]. Replacing the whole bundle
  * atomically avoids torn reads across grant categories while preserving reference
  * equality on unchanged lists (such as `files`, checked by `GitIgnore`). */
private[perms] final case class ScopeGrants(
  files: List[(Path, Access)] = Nil,
  memory: List[(String, Access)] = Nil,
  commands: List[String] = Nil,
  hosts: List[NetworkPattern] = Nil,
)

/** A permission scope opened by a `request*` call. Its grants add to those
  * of its ancestors; the base scope holds the session grants. */
private[perms] final class Scope(val id: ScopeId, val parent: Option[Scope], initial: ScopeGrants = ScopeGrants()):
  private val state = StateRef(initial)
  def grants: ScopeGrants = state.get
  def updateGrants(f: ScopeGrants => ScopeGrants): Unit = state.update(f)
  def clearGrants(): Unit = state.set(ScopeGrants())
  lazy val chain: List[Scope] = this :: parent.fold(Nil)(_.chain)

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
  /** Auto-reject delay in seconds: `None` waits indefinitely, `Some(0)` rejects every
    * permission request immediately without asking, and `Some(n)` (`n > 0`) rejects
    * unanswered prompts after `n` seconds. Rejected requests are kept so the user can
    * grant them after the turn with `/perms grant`. */
  @volatile var autoReject: Option[Int] = None

  /** Positive auto-reject countdown duration, if timed auto-reject is active. */
  def autoRejectTimeout: Option[FiniteDuration] = autoReject.filter(_ > 0).map(_.seconds)

  /** A child retains references to its ancestors. If an outer block ends first, its
    * grants and all capabilities borrowed through it must expire together. */
  private def liveScope(id: ScopeId): Option[Scope] =
    scopes.get(id).filter(s => s == base || s.chain.forall(parent => scopes.contains(parent.id)))

  private[atc] def isScopeOpen(id: ScopeId): Boolean = liveScope(id).isDefined

  private def scope(id: ScopeId): Scope =
    liveScope(id).getOrElse:
      throw SecurityException(s"Permission scope $id is not open (the capability escaped its block?)")

  /** Refuse an operation on a handle, such as a spawned `Process`, after its
    * scope closes. This is the same check applied to an escaped capability. */
  def requireScopeOpen(id: ScopeId): Unit =
    val _ = scope(id)

  /** Whether a capability in `caller` may reach a handle created in `owned`.
    * Both scopes must remain open and belong to the same chain, meaning one is
    * the other or its ancestor. Closing a `request*` scope therefore makes its
    * handles unreachable from the base scope. */
  def scopeVisibleFrom(caller: ScopeId, owned: ScopeId): Boolean =
    (liveScope(caller), liveScope(owned)) match
      case (Some(c), Some(o)) =>
        c.chain.exists(_.id == owned) || o.chain.exists(_.id == caller)
      case _ => false

  private val compiledBaseCommands: List[GlobMatcher.CompiledCommandPattern] =
    baseCommands.map(GlobMatcher.compileCommandPattern)
  private val compiledDenyCommands: List[GlobMatcher.CompiledCommandPattern] =
    denyCommands.map(GlobMatcher.compileCommandPattern)
  private val compiledBaseHosts: List[NetworkPattern] =
    baseHosts.map(NetworkPattern.parse)
  private val compiledDenyHosts: List[NetworkPattern] =
    denyHosts.map(NetworkPattern.parse)

  // ── shared hierarchical evaluation (files & memory) ───────────────

  private final class HierarchicalDomain[K, R <: RuleLike[K]](
    domainRules: List[R],
    matchingFor: K => List[R],
    within: (K, K) => Boolean,
    scopeGrants: Scope => List[(K, Access)],
  ):
    def ceiling(key: K): Access =
      var ceil = Access.Write
      var rest = matchingFor(key)
      while rest.nonEmpty do
        rest.head.access.foreach(acc => if acc < ceil then ceil = acc)
        rest = rest.tail
      ceil

    def configPerm(key: K): Perm =
      var granted = Access.None
      var ceil = Access.Write
      var classified = false
      var locked = false
      var rest = matchingFor(key)
      while rest.nonEmpty do
        val r = rest.head
        r.access.foreach: acc =>
          if acc < ceil then ceil = acc
          if r.grants(key) && granted < acc then granted = acc
        if r.classified.contains(true) then classified = true
        if r.locked then locked = true
        rest = rest.tail
      Perm(granted.min(ceil), classified = classified, locked = locked)

    def grantedAccess(s: Scope, key: K): Access =
      var best = Access.None
      var chain = s.chain
      while chain.nonEmpty do
        var gs = scopeGrants(chain.head)
        while gs.nonEmpty do
          val (grantedKey, acc) = gs.head
          if best < acc && within(key, grantedKey) then best = acc
          gs = gs.tail
        chain = chain.tail
      best

    def effective(scopeId: ScopeId, key: K): Perm =
      val currentScope = scope(scopeId)
      val configured = configPerm(key)
      val perm =
        if configured.locked then configured
        else configured.copy(access = configured.access.max(grantedAccess(currentScope, key)))
      if mode.allowsWrite then perm else perm.copy(access = perm.access.min(Access.Read))

    def widenedSubpaths(parentId: ScopeId, access: Access)(descendant: R => Option[Descendant[K]]): List[String] =
      val exactTargets = mutable.LinkedHashSet[K]()
      val patternEntries = mutable.LinkedHashSet[String]()
      val entries = mutable.LinkedHashSet[String]()
      def strictestAccess(raw: String, fallback: Access): Access =
        domainRules.filter(_.rawPattern == raw).flatMap(_.access).minOption.getOrElse(fallback)
      def hasLockedSameRaw(raw: String): Boolean =
        domainRules.exists(r => r.locked && r.rawPattern == raw)
      domainRules.foreach: rule =>
        rule.access.filter(_ < access).foreach: ruleAccessVal =>
          if !rule.locked then
            descendant(rule).foreach:
              case Descendant.Exact(target, label) =>
                if exactTargets.add(target) then
                  val sub = effective(parentId, target)
                  if !sub.locked && sub.access < access then
                    entries += s"$label (${sub.access.label} -> ${access.label})"
              case Descendant.Anchored(checkRoot, raw) =>
                if patternEntries.add(raw) && !effective(parentId, checkRoot).locked && !hasLockedSameRaw(raw) then
                  val from = strictestAccess(raw, ruleAccessVal)
                  entries += s"$raw (${from.label} -> ${access.label})"
              case Descendant.LiteralComponent(sample, literal) =>
                val sub = effective(parentId, sample)
                if !sub.locked && sub.access < access then
                  entries += s"$literal (${sub.access.label} -> ${access.label})"
              case Descendant.GlobComponent(raw) =>
                if patternEntries.add(raw) && !hasLockedSameRaw(raw) then
                  val from = strictestAccess(raw, ruleAccessVal)
                  entries += s"$raw (${from.label} -> ${access.label})"
      entries.toList

  // ── files ─────────────────────────────────────────────────────────

  private val matchingRulesCache =
    ConcurrentHashMap[Path, (List[FileRule], List[FileRule])](256)

  /** The configured rules matching a canonical path (itself or an ancestor), along with the
    * remaining rules that did not yet match so children only test unmatched rules.
    *
    * A rule that matches a directory matches every path below it too: a
    * component glob matches a component still present in descendants, an
    * anchored glob always adds a `**`-suffixed descendant variant, and an exact path
    * covers its whole subtree. A child's matching set is therefore exactly its
    * parent's set plus the rules that newly match the child, which memoizes
    * the scan per directory instead of per entry. [[configPerm]]'s aggregation
    * is order-independent, so the parent-first ordering changes nothing.
    */
  private def matchingRulesPartition(p: Path): (List[FileRule], List[FileRule]) =
    val cached = matchingRulesCache.get(p)
    if cached != null then cached
    else
      val computed = Option(p.getParent) match
        case Some(parent) =>
          val (inherited, parentRemaining) = matchingRulesPartition(parent)
          if parentRemaining.isEmpty then (inherited, Nil)
          else
            val (newlyMatched, stillRemaining) = parentRemaining.partition(_.pattern.matchesChild(p))
            if newlyMatched.isEmpty then (inherited, parentRemaining)
            else (inherited ::: newlyMatched, stillRemaining)
        case None => rules.partition(_.pattern.matches(p))
      if matchingRulesCache.size >= Policy.MatchingRulesCacheSize then matchingRulesCache.clear()
      matchingRulesCache.put(p, computed)
      computed

  private val fileDomain: HierarchicalDomain[Path, FileRule] = HierarchicalDomain(
    domainRules = rules,
    matchingFor = p => matchingRulesPartition(p)._1,
    within = PlatformPath.within,
    scopeGrants = _.grants.files,
  )

  /** The lowest access any configured rule matching `p` allows: no rule saved for `p` can
    * grant more. `p` must be canonical. */
  def ceiling(p: Path): Access = fileDomain.ceiling(p)

  /** Permission from the configuration only. `p` must be canonical. */
  def configPerm(p: Path): Perm = fileDomain.configPerm(p)

  /** Effective permission in `scopeId`. `p` must be canonical. */
  def effective(scopeId: ScopeId, p: Path): Perm = fileDomain.effective(scopeId, p)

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
      val alsoChanges =
        if Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS) then Nil
        else
          val isDir = Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)
          fileDomain.widenedSubpaths(parentId, access)(_.pattern.descendantUnder(p, isDir))
      decide(FileRequest(p, access, current, reason, alsoChanges, ceiling(p)), s"${access.label} on '$shown'")
      openScope(parent, fileGrants = List(p -> access))

  // ── memory ────────────────────────────────────────────────────────

  private val memoryDomain: HierarchicalDomain[String, MemoryRule] = HierarchicalDomain(
    domainRules = memoryRules,
    matchingFor = key => memoryRules.filter(_.pattern.matches(key)),
    within = MemoryKey.within,
    scopeGrants = _.grants.memory,
  )

  /** The lowest access any configured memory rule matching `key` allows: no saved rule can grant more. */
  def memoryCeiling(key: String): Access = memoryDomain.ceiling(key)

  /** Configured memory permission for canonical `key` (or namespace). */
  def configMemoryPerm(key: String): Perm = memoryDomain.configPerm(key)

  /** Effective memory permission in `scopeId` for canonical `key` (or namespace). */
  def effectiveMemory(scopeId: ScopeId, key: String): Perm = memoryDomain.effective(scopeId, key)

  /** Whether `scopeId` holds read access to any memory namespace (root or sub-namespace). */
  def hasAnyMemoryRead(scopeId: ScopeId): Boolean =
    val currentScope = scope(scopeId)
    effectiveMemory(scopeId, MemoryScope.Project.label).canRead ||
    effectiveMemory(scopeId, MemoryScope.Global.label).canRead ||
    currentScope.chain.exists(_.grants.memory.exists((ns, acc) =>
      acc >= Access.Read && effectiveMemory(scopeId, ns).canRead
    )) ||
    memoryRules.exists(r =>
      r.access.exists(_ >= Access.Read) &&
        (!r.projectOnly || r.pattern.canMatchUnder(MemoryScope.Project)) &&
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
      val alsoChanges = memoryDomain.widenedSubpaths(parentId, access)(_.pattern.descendantUnder(namespace))
      decide(
        MemoryRequest(namespace, access, current, reason, alsoChanges, memoryCeiling(namespace)),
        s"memory ${access.label} on '$namespace'",
      )
      openScope(parent, memoryGrants = List(namespace -> access))

  // ── commands ──────────────────────────────────────────────────────

  /** The `denyCommands` pattern refusing `commandLine`, if any. */
  def commandDenied(commandLine: String): Option[String] =
    commandDenied(GlobMatcher.normalizeCommandLine(commandLine))

  private def commandDenied(cmd: GlobMatcher.NormalizedCommand): Option[String] =
    compiledDenyCommands.find(GlobMatcher.matchesCompiledCommand(cmd, _)).map(_.raw)

  def commandAllowed(scopeId: ScopeId, commandLine: String): Boolean =
    if !mode.allowsExec then false
    else
      val cmd = GlobMatcher.normalizeCommandLine(commandLine)
      commandDenied(cmd).isEmpty && permits(scope(scopeId), cmd)

  /** A line that sets a variable (`NAME=value command`) is permitted only by a pattern that
    * names one too (and an assignment pattern never authorizes a bare command): `*` or `*.sh`
    * permits commands, and `*LOG=*` permits matching assignments on already-permitted commands.
    * Deny patterns match without this restriction. */
  private def permits(s: Scope, cmd: GlobMatcher.NormalizedCommand): Boolean =
    compiledBaseCommands.exists(GlobMatcher.permitsCompiledCommand(cmd, _)) ||
      s.chain.exists(_.grants.commands.exists(p =>
        GlobMatcher.permitsCompiledCommand(cmd, GlobMatcher.compileCommandPattern(p))
      ))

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
    val missing = commands.filterNot(c => permits(parent, GlobMatcher.normalizeCommandLine(c)))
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
      decide(ExecRequest(missing, reason, shownEnv, shownStages), s"commands ${missing.mkString(", ")}")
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

  /** The `denyHosts` pattern refusing `target`, if any. */
  def urlDenied(target: NetworkTarget): Option[String] =
    compiledDenyHosts.find(_.matchesDeny(target)).map(_.raw)

  /** The `denyHosts` pattern refusing `url`, if any. */
  def urlDenied(url: String): Option[String] =
    urlDenied(NetworkPattern.parseTarget(URI(url), url))

  /** Whether `scopeId` may reach `target` (respecting mode, `denyHosts`, configured rules, and grants). */
  def urlAllowed(scopeId: ScopeId, target: NetworkTarget): Boolean =
    if !mode.allowsNetwork then false
    else urlDenied(target).isEmpty && urlPermitted(scope(scopeId), target)

  /** Whether `scopeId` may reach `url`. */
  def urlAllowed(scopeId: ScopeId, url: String): Boolean =
    urlAllowed(scopeId, NetworkPattern.parseTarget(URI(url), url))

  private def urlPermitted(s: Scope, target: NetworkTarget): Boolean =
    compiledBaseHosts.exists(_.matchesAllow(target)) ||
      s.chain.exists(_.grants.hosts.exists(_.matchesAllow(target)))

  /** The bare-host `denyHosts` pattern refusing `host`, if any. */
  def hostDenied(host: String): Option[String] =
    val normHost = GlobMatcher.normalizeHost(host)
    compiledDenyHosts.find(_.matchesBareHost(host, normHost)).map(_.raw)

  /** Whether `scopeId` holds a bare-host grant covering `host` (with no bare-host deny). */
  def hostAllowed(scopeId: ScopeId, host: String): Boolean =
    if !mode.allowsNetwork then false
    else
      val normHost = GlobMatcher.normalizeHost(host)
      compiledDenyHosts.forall(!_.matchesBareHost(host, normHost)) &&
      (compiledBaseHosts.exists(_.matchesBareHost(host, normHost)) ||
        scope(scopeId).chain.exists(_.grants.hosts.exists(_.matchesBareHost(host, normHost))))

  private def patternCovered(s: Scope, requested: NetworkPattern): Boolean =
    compiledBaseHosts.exists(NetworkPattern.covers(_, requested)) ||
      s.chain.exists(_.grants.hosts.exists(NetworkPattern.covers(_, requested)))

  private def networkPhrase(patterns: List[NetworkPattern]): String =
    val shown = patterns.map(_.canonical).mkString(", ")
    if patterns.forall(_.isUrl) then s"URLs $shown"
    else if patterns.exists(_.isUrl) then s"network $shown"
    else s"hosts $shown"

  private def denyOverlapHits(requested: List[NetworkPattern]): List[String] =
    (for
      req <- requested
      denied <- compiledDenyHosts
      if NetworkPattern.overlapsDeny(req, denied)
    yield s"'${req.canonical}' (deny pattern '${denied.raw}')").distinct

  /** Parse, canonicalize, and check `rawPatterns` against `denyHosts`. Used both before saving
    * user-edited prompt grants and as defense-in-depth inside [[requestNet]]. */
  private[atc] def validateNetworkGrant(rawPatterns: List[String]): Either[String, List[NetworkPattern]] =
    val trimmed = rawPatterns.map(_.trim).filter(_.nonEmpty)
    if trimmed.isEmpty then Left("at least one host or URL pattern is required")
    else
      try
        val parsed = trimmed.map(NetworkPattern.parse).distinctBy(_.canonical).sortBy(_.canonical)
        val hits = denyOverlapHits(parsed)
        if hits.nonEmpty then
          Left(s"denied by configuration: ${hits.mkString(", ")}")
        else Right(parsed)
      catch
        case e: IllegalArgumentException => Left(Option(e.getMessage).filter(_.nonEmpty).getOrElse("invalid pattern"))

  def requestNet(parentId: ScopeId, requested: List[String], reason: String): ScopeId =
    val parent = scope(parentId)
    if !mode.allowsNetwork then
      throw SecurityException(s"Access denied: the sandbox is in ${mode.label} mode; the network is not reachable")
    val patterns = requested
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(NetworkPattern.parse)
      .distinctBy(_.canonical)
      .sortBy(_.canonical)
    refuseDeniedNetwork(patterns)
    // Coverage is directional: a standing grant covers a requested pattern only
    // when every concrete URL permitted by the request is already permitted.
    val missing = patterns.filterNot(patternCovered(parent, _))
    val granted =
      if missing.isEmpty then Nil
      else decideNet(NetRequest(missing.map(_.canonical), reason), missing)
    openScope(parent, hosts = granted)

  private def refuseDeniedNetwork(requested: List[NetworkPattern]): Unit =
    val hits = denyOverlapHits(requested)
    if hits.nonEmpty then
      throw SecurityException(
        s"Access denied by the configuration: the network ${if hits.size == 1 then "pattern" else "patterns"} " +
          s"${hits.mkString(", ")} may not be granted, so the user is not asked. " +
          "Do not retry: report this to the user instead."
      )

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

  /** Put `request` to the user, or with `autoReject = Some(0)` reject it without asking.
    * Denial (by the user or on timeout) throws (`what` names what was refused); "allow for
    * the session" also records the grant on the base scope. Returns normally when the caller
    * may open its scope. */
  private def decide(request: PermissionRequest, what: String): Unit =
    if autoReject.contains(0) then
      recordRejection(request, what)
      throw SecurityException(
        s"Access denied: auto-reject is on, so permission requests are rejected without asking the user: $what. " +
          "Do not retry it; work within the current permissions and say what you need."
      )
    val decision = prompter.ask(request, autoRejectTimeout)
    recordDecision(decision, what)
    decision match
      case Decision.Deny => throw SecurityException(s"Access denied by the user: $what")
      case Decision.TimedOut =>
        recordRejection(request, what)
        throw SecurityException(
          s"Access denied: nobody answered the permission request for $what in time, so it was auto-rejected"
        )
      case Decision.Revise(_) =>
        throw SecurityException(s"Permission request not approved: $what. The user supplied instructions to revise it.")
      case Decision.AllowOnce => ()
      case Decision.AllowSession | Decision.AllowAlways => remember(request)

  /** Network-specific variant of [[decide]] that supports user-edited (e.g. URL-narrowed)
    * patterns returned in [[PermissionAnswer.hosts]], validating them against `denyHosts` before
    * recording the decision, remembering session grants, or opening the scope. */
  private def decideNet(request: NetRequest, requestedPatterns: List[NetworkPattern]): List[NetworkPattern] =
    val initialWhat = networkPhrase(requestedPatterns)
    if autoReject.contains(0) then
      recordRejection(request, initialWhat)
      throw SecurityException(
        s"Access denied: auto-reject is on, so permission requests are rejected without asking the user: $initialWhat. " +
          "Do not retry it; work within the current permissions and say what you need."
      )
    val answer = prompter.askAnswer(request, autoRejectTimeout)
    val isAllow =
      answer.decision == Decision.AllowOnce ||
        answer.decision == Decision.AllowSession ||
        answer.decision == Decision.AllowAlways
    val (effectiveRequest, effectivePatterns, effectiveWhat) = answer.hosts match
      case Some(edited) if isAllow =>
        validateNetworkGrant(edited) match
          case Right(pats) =>
            val canon = pats.map(_.canonical)
            (NetRequest(canon, request.reason), pats, networkPhrase(pats))
          case Left(err) =>
            recordDecision(Decision.Deny, initialWhat)
            throw SecurityException(s"Access denied: edited network grant rejected ($err)")
      case _ => (request, requestedPatterns, initialWhat)
    recordDecision(answer.decision, effectiveWhat)
    answer.decision match
      case Decision.Deny => throw SecurityException(s"Access denied by the user: $effectiveWhat")
      case Decision.TimedOut =>
        recordRejection(request, initialWhat)
        throw SecurityException(
          s"Access denied: nobody answered the permission request for $initialWhat in time, so it was auto-rejected"
        )
      case Decision.Revise(_) =>
        throw SecurityException(
          s"Permission request not approved: $initialWhat. The user supplied instructions to revise it."
        )
      case Decision.AllowOnce => effectivePatterns
      case Decision.AllowSession | Decision.AllowAlways =>
        remember(effectiveRequest)
        effectivePatterns

  /** Record `request`'s grant on the base scope, for the rest of the session. */
  private def remember(request: PermissionRequest): Unit = base.updateGrants: g =>
    request match
      case r: FileRequest => g.copy(files = ((r.path -> r.access) :: g.files).distinct)
      case r: MemoryRequest => g.copy(memory = ((r.namespace -> r.access) :: g.memory).distinct)
      case r: ExecRequest => g.copy(commands = (g.commands ++ r.commands).distinct)
      case r: NetRequest =>
        g.copy(hosts = (g.hosts ++ r.hosts.map(NetworkPattern.parse)).distinctBy(_.canonical))

  private final case class RejectionLog(
    nextSeq: Int = 0,
    entries: Vector[(Int, PermissionRequest, String)] = Vector.empty,
  )
  private val rejections = StateRef(RejectionLog())
  private val MaxRejections = 256

  private def recordRejection(request: PermissionRequest, what: String): Unit =
    rejections.update: log =>
      val seq = log.nextSeq
      val filtered = log.entries.filterNot(_._3 == what)
      val next = (filtered :+ (seq, request, what)).takeRight(MaxRejections)
      RejectionLog(seq + 1, next)

  def rejectionCount: Int = rejections.get.nextSeq
  def rejectedSince(count: Int): List[(PermissionRequest, String)] =
    rejections.get.entries.collect { case (seq, req, what) if seq >= count => (req, what) }.toList
  def rejected: List[(PermissionRequest, String)] =
    rejections.get.entries.map((_, req, what) => (req, what)).toList

  /** Whether a previously rejected request is still allowed to be granted in the active mode. */
  private def grantableInMode(request: PermissionRequest): Boolean = request match
    case r: FileRequest if r.access == Access.Write => mode.allowsWrite
    case _: FileRequest => true
    case r: MemoryRequest if r.access == Access.Write => mode.allowsWrite
    case _: MemoryRequest => true
    case _: ExecRequest => mode.allowsExec
    case _: NetRequest => mode.allowsNetwork

  /** Grant only a pending request from this session that remains valid in the active mode.
    * Returns `true` when granted, `false` when not pending or no longer permitted by mode. */
  def grant(request: PermissionRequest): Boolean =
    if !grantableInMode(request) then false
    else
      val removed = rejections.modify: log =>
        val granted = log.entries.collect { case (_, r, what) if r == request => what }.toSet
        (log.copy(entries = log.entries.filterNot((_, _, what) => granted.contains(what))), granted.nonEmpty)
      if removed then remember(request)
      removed

  /** Record a user approval/denial/revision decision made by a host-mediated prompt
    * (such as skill creation) so the model receives the same fenced decision summary
    * and replanning signal as `request*` permission prompts. */
  private[atc] def recordDecision(decision: Decision, what: String): Unit =
    decisionLog.update(_ :+ (decision -> what))

  /** Every decision the user made at a prompt, in order, with what it was
    * about as a phrase (`write on '/tmp/x'`, `commands npm *`). The agent
    * reads what was added during a tool call and tells the model in that
    * call's result, since the model cannot see the pop-ups: it would otherwise
    * take an "allow once" for a standing grant, or a later "no" for a
    * revocation. The system prompt never changes with a decision, so every
    * request keeps its cached prefix. */
  private val decisionLog = StateRef(Vector.empty[(Decision, String)])
  def decisionCount: Int = decisionLog.get.size

  def decisionsSince(count: Int): List[(Decision, String)] = decisionLog.get.drop(count).toList

  private def openScope(
    parent: Scope,
    fileGrants: List[(Path, Access)] = Nil,
    memoryGrants: List[(String, Access)] = Nil,
    commands: List[String] = Nil,
    hosts: List[NetworkPattern] = Nil
  ): ScopeId =
    val s =
      Scope(ScopeId(nextId.getAndIncrement()), Some(parent), ScopeGrants(fileGrants, memoryGrants, commands, hosts))
    scopes.put(s.id, s)
    s.id

  def closeScope(id: ScopeId): Unit = if id != ScopeId.Base then scopes.remove(id)

  /** Forget everything decided during the session: the "allow for the session"
    * grants and every scope still open (a `request*` block whose capability
    * outlived it). The configured rules, the deny lists, and the mode stay. */
  def resetSession(): Unit =
    scopes.filterInPlace((id, _) => id == ScopeId.Base)
    base.clearGrants()
    rejections.set(RejectionLog())
    decisionLog.set(Vector.empty)
    matchingRulesCache.clear()

  def openScopeCount: Int = scopes.keysIterator.count(id => id != ScopeId.Base && isScopeOpen(id))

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
    val g = base.grants
    g.files.reverse.distinct.map((path, access) => SessionGrant.File(path, access)) ++
      g.memory.reverse.distinct.map((ns, access) => SessionGrant.Memory(ns, access)) ++
      g.commands.distinct.map(SessionGrant.Command(_)) ++
      g.hosts.map(_.canonical).distinct.map(SessionGrant.Host(_))

  /** The session file grants. Every change replaces the list, so a caller can
    * tell by reference whether they changed. */
  private[perms] def sessionFileGrants: List[(Path, Access)] = base.grants.files

  /** Remove a session grant from future permission checks. Existing processes are managed by /kill. */
  def revoke(grant: SessionGrant): Unit = base.updateGrants: g =>
    grant match
      case SessionGrant.File(path, access) => g.copy(files = g.files.filterNot(_ == (path -> access)))
      case SessionGrant.Memory(ns, access) => g.copy(memory = g.memory.filterNot(_ == (ns -> access)))
      case SessionGrant.Command(pattern) => g.copy(commands = g.commands.filterNot(_ == pattern))
      case SessionGrant.Host(pattern) =>
        g.copy(hosts = g.hosts.filterNot(p => p.raw == pattern || p.canonical == pattern))

  /** Number of canonical paths currently memoized (tests and diagnostics). */
  private[atc] def matchingRulesCacheSize: Int = matchingRulesCache.size

  /** Human-readable summary for the UI (`/perms`): the configuration, the mode
    * and what the user granted for the session. */
  def summary: String = renderSummary(withSession = true)

  /** The same without the session grants: what the system prompt states.
    * Grants reach the model through the tool results instead, so the prompt
    * prefix does not change after a grant (a mode switch rebuilds it; see
    * `decisionsSince`). */
  def configSummary: String = renderSummary(withSession = false)

  private def renderSummary(withSession: Boolean): String =
    val g = base.grants
    // Rules that only mark paths classified are folded into one line; there are
    // a dozen of them in a normal config and each says the same thing.
    val (classifiedOnly, explicit) = rules.partition(_.classifiedOnly)
    def listOf(patterns: List[String]) = if patterns.isEmpty then "(none)" else patterns.mkString(", ")
    def session(patterns: List[String]) =
      val unique = patterns.distinct
      if !withSession || unique.isEmpty then "" else s"  + session: ${unique.mkString(", ")}"
    val lines = List.newBuilder[String]
    lines += s"Mode: ${mode.label} (${mode.description})"
    if withSession then
      autoReject.foreach:
        case 0 => lines += "Auto-reject: permission requests are rejected without asking"
        case n => lines += s"Auto-reject: unanswered permission requests are rejected after ${n}s"
    lines += "File rules (strictest matching rule wins; unmatched paths are inaccessible):"
    lines ++= explicit.map(r => s"  ${r.describe}")
    if classifiedOnly.nonEmpty then
      lines += s"  classified patterns: ${classifiedOnly.map(_.pattern).mkString(", ")}"
    if withSession && g.files.nonEmpty then
      lines += "Session file grants:"
      lines ++= g.files.reverse.distinct.map((p, a) => s"  ${PlatformPath.portable(p)}: ${a.label}")
    val (classifiedMemOnly, explicitMem) = memoryRules.partition(_.classifiedOnly)
    if explicitMem.nonEmpty || classifiedMemOnly.nonEmpty || (withSession && g.memory.nonEmpty) then
      lines += "Memory rules (strictest matching rule wins; unmatched namespaces are inaccessible):"
      lines ++= explicitMem.map(r => s"  ${r.describe}")
      if classifiedMemOnly.nonEmpty then
        lines += s"  classified patterns: ${classifiedMemOnly.map(_.pattern).mkString(", ")}"
      if withSession && g.memory.nonEmpty then
        lines += "Session memory grants:"
        lines ++= g.memory.reverse.distinct.map((ns, a) => s"  $ns: ${a.label}")
    lines += s"Commands: ${listOf(baseCommands)}${session(g.commands)}"
    if denyCommands.nonEmpty then
      lines += s"  always refused: ${denyCommands.mkString(", ")}"
    lines += s"Hosts:    ${listOf(baseHosts)}${session(g.hosts.map(_.canonical))}"
    if denyHosts.nonEmpty then
      lines += s"  always refused: ${denyHosts.mkString(", ")}"
    if environmentRules.nonEmpty || denyEnv.nonEmpty then
      val envText =
        if environmentRules.isEmpty then "(none)"
        else PermissionRequest.visible(EnvironmentRule.describe(environmentRules))
      lines += s"Env:      $envText"
      if denyEnv.nonEmpty then
        lines += s"  always refused: ${denyEnv.map(PermissionRequest.visible).mkString(", ")}"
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
