package atc.checkpoint

import atc.Threads
import atc.concurrent.Locks.withLock
import atc.agent.ToolCallHooks
import atc.host.Host
import atc.perms.{Mode, Policy, ScopeId}
import atc.platform.{Platform, PlatformPath}

import java.io.IOException
import java.nio.file.{InvalidPathException, Path, Paths}
import java.util.UUID
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable
import scala.util.control.NonFatal

/** Records what the agent changes in the project during each turn, so that `/undo`
  * can revert it. A snapshot is taken before and after each tool call; the agent's
  * changes are the union of the differences within its calls, while changes made
  * between calls are the user's. Between calls of one turn, changes still count as
  * the agent's while a process it spawned is running. The first failure turns
  * checkpoints off for the session instead of disturbing the turn. `project` is a
  * canonical path; the store lives in `stateDir/checkpoints` (`~/.atc` in ATC). */
final class Checkpoints(project: Path, stateDir: Path, host: Host, policy: Policy) extends ToolCallHooks:
  private val lock = ReentrantLock()
  private val canonicalStateDir = PlatformPath.canonical(stateDir)
  private val store =
    CheckpointStore(
      canonicalStateDir.resolve("checkpoints").nn.resolve(CheckpointStore.digest(project)).nn,
      project,
      excluded,
    )
  private val turns = mutable.ArrayBuffer[Checkpoints.Turn]()
  private var calls = Vector.empty[(String, String)]
  private var before: Option[String] = None
  private var effectsBefore = 0L
  private var hadRunningProcesses = false
  private var lastAfter: Option[String] = None
  private var effectsAfterLast = 0L
  @volatile private var failure: Option[String] = None
  private var failureShown = false

  /** Take the first snapshot in the background, so that the first tool call finds the
    * store's index filled, and prune old turns. */
  def warm(): Unit =
    Threads.startVirtual("atc-checkpoints"): () =>
      attempt:
        store.snapshot()
        store.prune(Checkpoints.KeptTurns)
      ()

  /** Forget recorded turns of the previous conversation (called on `/new` and `/resume`). */
  def clear(): Unit = lock.withLock:
    turns.clear()
    calls = Vector.empty
    before = None
    lastAfter = None

  def beginTurn(): Unit = lock.withLock:
    calls = Vector.empty
    lastAfter = None
    effectsAfterLast = host.effects

  def beforeCall(): Unit = lock.withLock:
    before = None
    if active then
      host.takeWrittenPaths() // written before this call (by `/run`): the user's
      val processRanBetween = host.hasRunningProcesses || host.effects != effectsAfterLast
      effectsBefore = host.effects
      hadRunningProcesses = host.hasRunningProcesses
      before = lastAfter.filter(_ => processRanBetween).orElse(attempt(store.snapshot()))

  def afterCall(): Unit = lock.withLock:
    for start <- before do
      val end =
        if host.effects == effectsBefore && !hadRunningProcesses && !host.hasRunningProcesses then Some(start)
        else attempt(store.snapshot(relative(host.takeWrittenPaths())))
      for finish <- end do
        if finish != start then calls :+= (start, finish)
        lastAfter = Some(finish)
        effectsAfterLast = host.effects
    before = None
    hadRunningProcesses = false

  /** Record the turn that just ended and return what the agent changed in it. */
  def endTurn(): List[Change] = lock.withLock:
    if calls.isEmpty then Nil
    else
      val recorded = attempt:
        // Group consecutive agent segments per path. When a user edited a path between two
        // calls of the same turn (`prevAfter != change.before`), keep both segments distinct
        // so `/undo` reverts them in reverse order and preserves the user's edit via 3-way merge.
        val segments = mutable.LinkedHashMap[String, Vector[(Option[Entry], Option[Entry])]]()
        val lineCounts = mutable.Map[String, Option[(Int, Int)]]()
        for (start, finish) <- calls; change <- store.changes(start, finish) do
          val existing = segments.getOrElse(change.path, Vector.empty)
          val updated = existing.lastOption match
            case Some((segBefore, segAfter)) if segAfter == change.before =>
              existing.dropRight(1) :+ (segBefore, change.after)
            case _ =>
              existing :+ (change.before, change.after)
          segments(change.path) = updated
          lineCounts(change.path) = (lineCounts.get(change.path), change.lines) match
            case (Some(Some((a1, d1))), Some((a2, d2))) => Some((a1 + a2, d1 + d2))
            case (None, lines) => lines
            case _ => None
        val net = segments.view
          .mapValues(_.filter((b, a) => b != a))
          .filter((_, segs) => segs.nonEmpty)
          .toMap
        if net.isEmpty then Nil
        else
          val netLines = store.changes(calls.head._1, calls.last._2).map(c => c.path -> c.lines).toMap
          val name = f"${System.currentTimeMillis()}%013d-${UUID.randomUUID().toString.take(8)}"
          // Keep both `before` and `after` blobs so 3-way merge bases survive project `git gc`.
          val oids = net.values.flatten.flatMap((b, a) => b.map(_.oid) ++ a.map(_.oid))
          store.keep(name, calls.flatMap((a, b) => List(a, b)), oids)
          turns += Checkpoints.Turn(mutable.Map.from(net), calls.head._1)
          net.toList.sortBy(_._1).map: (path, segs) =>
            val first = segs.head._1
            val last = segs.last._2
            val lines = if segs.size == 1 then netLines.getOrElse(path, lineCounts.getOrElse(path, None))
            else lineCounts.getOrElse(path, None)
            Change(path, first, last, lines)
      calls = Vector.empty
      recorded.getOrElse(Nil)

  /** Revert the most recent turn whose changes have not been reverted, or only the
    * given paths of it (directories include what lies beneath). */
  def undo(requested: List[String]): Either[String, RevertReport] = lock.withLock:
    failure match
      case Some(reason) => Left(s"Checkpoints are off for this session: $reason")
      case None =>
        turns.findLast(_.pending.nonEmpty) match
          case None => Left("Nothing to undo: no recorded turn changed files.")
          case Some(turn) =>
            val wanted = requested.map(normalize)
            if wanted.exists(_.isEmpty) then
              Left(s"The last turn with changes did not change ${requested.mkString(", ")}.")
            else
              val prefixes = wanted.flatten
              val selected =
                turn.pending.filter((path, _) => prefixes.isEmpty || prefixes.exists(covers(_, path))).toMap
              if selected.isEmpty then Left(s"The last turn with changes did not change ${requested.mkString(", ")}.")
              else
                attempt(revertSegments(selected, turn.baseline)) match
                  case Some((report, remaining)) =>
                    for path <- selected.keys do
                      remaining.get(path) match
                        case Some(left) if left.nonEmpty => turn.pending(path) = left
                        case _ => turn.pending.remove(path)
                    Right(report)
                  case None => Left(s"Undo failed: ${failure.getOrElse("unknown error")}")

  /** Apply undo segments from newest to oldest per path so interleaved user edits between
    * calls are preserved via 3-way merge rather than overwritten. */
  private def revertSegments(
    selected: Map[String, Vector[(Option[Entry], Option[Entry])]],
    baseline: String,
  ): (RevertReport, Map[String, Vector[(Option[Entry], Option[Entry])]]) =
    var remaining = selected
    val restored = mutable.LinkedHashSet[String]()
    val deleted = mutable.LinkedHashSet[String]()
    val merged = mutable.LinkedHashSet[String]()
    val conflicts = mutable.LinkedHashMap[String, String]()
    while remaining.nonEmpty do
      val batch = remaining.collect { case (path, segs) if segs.nonEmpty => path -> segs.last }
      val step = store.revert(batch, baseline)
      val stepConflicts = step.conflicts.toMap
      step.restored.foreach(restored += _)
      step.deleted.foreach(deleted += _)
      step.merged.foreach(p => { restored -= p; merged += p })
      stepConflicts.foreach((p, reason) => conflicts(p) = reason)
      remaining = remaining.flatMap: (path, segs) =>
        if stepConflicts.contains(path) then None // leave failed path in caller's remaining
        else
          val next = segs.dropRight(1)
          Option.when(next.nonEmpty)(path -> next)
    val stillPending = selected.collect { case (path, segs) if conflicts.contains(path) => path -> segs }
    val report = RevertReport(
      restored.toList.sorted,
      deleted.toList.sorted,
      merged.toList.sorted,
      conflicts.toList.sortBy(_._1),
    )
    (report, stillPending)

  /** The reason checkpoints stopped, once: the caller shows it to the user. */
  def takeFailure(): Option[String] = lock.withLock:
    if failureShown then None
    else
      failureShown = failure.isDefined
      failure

  private def active: Boolean = failure.isEmpty && policy.mode != Mode.ReadOnly

  private def attempt[T](body: => T): Option[T] =
    if failure.isDefined then None
    else
      try Some(body)
      catch
        case e: IOException
            if Option(e.getMessage).exists(m =>
              m.contains("Cannot run program") || m.contains("was not found on PATH")
            ) =>
          failure = Some("git is not installed or not on the PATH")
          None
        case NonFatal(e) =>
          failure = Some(Option(e.getMessage).getOrElse(e.getClass.getSimpleName))
          None

  /** Paths never recorded: ATC's own state (the store included), classified paths and
    * paths under a locked rule that grants no access (such as `.atc`). */
  private def excluded(path: String): Boolean =
    val absolute = project.resolve(PlatformPath.native(path)).nn
    PlatformPath.within(absolute, canonicalStateDir) || {
      val permission = policy.effective(ScopeId.Base, absolute)
      permission.classified || (permission.locked && !permission.canRead)
    }

  private def relative(paths: Set[Path]): Set[String] =
    paths.flatMap(PlatformPath.relativeTo(project, _)).filter(_ != ".")

  /** A path the user typed, relative to the project with `/` separators (`None` when invalid or outside). */
  private def normalize(typed: String): Option[String] =
    try
      val raw = Paths.get(PlatformPath.native(PlatformPath.expandHome(typed.trim))).nn
      val absolute = (if raw.isAbsolute then raw else project.resolve(raw).nn).toAbsolutePath.nn.normalize.nn
      val rel = PlatformPath.relativeTo(project, absolute)
        .orElse(PlatformPath.relativeTo(project, PlatformPath.canonical(absolute)))
      rel.map(r => if r == "." then "" else r.stripSuffix("/"))
    catch case _: (InvalidPathException | IllegalArgumentException | IOException) => None

  private def covers(prefix: String, path: String): Boolean =
    prefix.isEmpty || Platform.samePathName(prefix, path) ||
      (path.length > prefix.length && path(prefix.length) == '/' &&
        Platform.samePathName(prefix, path.take(prefix.length)))

object Checkpoints:
  /** Recorded turns kept in a project's store between sessions. */
  val KeptTurns: Int = 50

  /** A turn's changes still to revert: each path's ordered `(before, after)` segments
    * (usually one, or more if the user edited the file between calls of the turn).
    * `baseline` is the first snapshot. */
  final case class Turn(pending: mutable.Map[String, Vector[(Option[Entry], Option[Entry])]], baseline: String)

  /** Forwarder to [[CheckpointStore.digest]]. */
  def digest(project: Path): String = CheckpointStore.digest(project)

  /** One line per change for the terminal: the path and what happened to it. */
  def describe(change: Change): String =
    val what = (change.before, change.after) match
      case (None, _) => "new"
      case (_, None) => "deleted"
      case (Some(a), Some(b)) if a.oid == b.oid => "mode changed"
      case _ => change.lines.fold("binary")((added, deleted) => s"+$added -$deleted")
    s"${change.path} ($what)"
