package atc.checkpoint

import atc.ProcessEnvironment
import atc.concurrent.Locks.withLock
import atc.platform.{OwnerOnlyFiles, Platform, PlatformPath}

import java.nio.channels.{FileChannel, OverlappingFileLockException}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.{BasicFileAttributes, PosixFileAttributeView}
import java.nio.file.{
  FileVisitResult,
  Files,
  LinkOption,
  NoSuchFileException,
  Path,
  Paths,
  SimpleFileVisitor,
  StandardCopyOption,
  StandardOpenOption,
}
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Isolate mode's copy of a project and the stores that track what changed in it.
  *
  * The copy lives at a fixed place per project, outside `~/.atc`, which the OS sandbox
  * hides from commands. It is kept between sessions, so build output stays warm, and it
  * starts as a copy-on-write clone where the file system offers one. Two checkpoint
  * stores record the project and the copy; `base` is the tree both sides last agreed on.
  * The copy's pending changes are its differences from `base`: [[apply]] writes them into
  * the project, merging a text file the user changed meanwhile, and adds what the project
  * then holds to `base`; [[discard]] resets the copy to `base`. The copy takes the
  * project's changes since `base`, and its git state, only while the project holds every
  * change of the copy, so that no change of the copy is lost; `base` is then the copy's
  * tree. `excluded` names project-relative paths neither store records (classified and
  * no-access paths); they are neither applied nor taken, and `.atc/config.json` and
  * `.atc/keys.properties` are refreshed from the project on each entry.
  * One process at a time uses a copy. */
final class Isolation(val project: Path, stateDir: Path, dataDir: Path, excluded: String => Boolean):
  private val name = CheckpointStore.digest(project)
  val copy: Path = dataDir.resolve(name).nn.resolve(Option(project.getFileName).fold("project")(_.toString)).nn
  private val storeDir = stateDir.resolve("isolate").nn.resolve(name).nn
  private def skip(path: String): Boolean =
    val first = path.takeWhile(_ != '/')
    Platform.samePathName(first, ".atc") || excluded(path)
  private lazy val projectStore = store("project", project, "copy")
  private lazy val copyStore = store("copy", copy, "project")
  private val baseFile = storeDir.resolve("base").nn
  private val gitStampFile = storeDir.resolve("git").nn
  private val lockFile = storeDir.resolve("lock").nn

  /** A store over `root` that reads the project repository's objects and the other store's,
    * never the copy's `.git`: the agent can write objects there, and one planted under the
    * id of a file's content would change what [[apply]] writes. Files of any size are
    * recorded, since an unrecorded change would not be applied. */
  private def store(side: String, root: Path, other: String) =
    CheckpointStore(
      storeDir.resolve(side).nn,
      root,
      skip,
      CheckpointStore.projectObjects(project).toList :+ storeDir.resolve(other).nn.resolve("objects").nn,
      Long.MaxValue,
    )

  /** Make the copy current: create it when there is none, otherwise take the project's changes
    * when the project holds all of the copy's. Returns the number of changes it does not. */
  def enter(): Int =
    val target = PlatformPath.canonical(copy)
    val canonicalProject = PlatformPath.canonical(project)
    if PlatformPath.isLink(copy) || PlatformPath.within(target, canonicalProject) ||
      PlatformPath.within(canonicalProject, target)
    then
      throw IllegalStateException("The isolated copy must be a separate directory outside the project")
    if !Isolation.hold(lockFile) then
      throw IllegalStateException(s"another ATC session is using the copy of ${PlatformPath.display(project)}")
    val waiting =
      if !Files.isDirectory(copy, LinkOption.NOFOLLOW_LINKS) then
        create()
        0
      else
        val count = unapplied.size
        if count == 0 then sync()
        count
    copyConfig()
    waiting

  /** Release the per-copy lock when leaving isolate mode so another session can enter it. */
  def release(): Unit = Isolation.release(lockFile)

  /** What the copy changed since `base`. */
  def pending: List[Change] = changesIn(copyStore.snapshot())

  // A retained copy may predate a newly locked or classified path.
  private def changesIn(tree: String): List[Change] =
    copyStore.changes(base, tree).filterNot(change => skip(change.path))

  /** The pending changes the project does not hold yet. */
  def unapplied: List[Change] = preview.changes.map(_._1)

  /** The copy's current tree, with the pending changes the project does not hold yet, each
    * with whether the project changed that path since `base` too, so that applying it means
    * a merge. */
  def preview: Isolation.Preview =
    val copyTree = copyStore.snapshot()
    val changes = changesIn(copyTree)
    if changes.isEmpty then Isolation.Preview(copyTree, Nil)
    else
      val projectTree = projectStore.snapshot()
      val differing = projectStore.changedPaths(projectTree, copyTree)
      val changedThere = projectStore.changedPaths(base, projectTree)
      Isolation.Preview(
        copyTree,
        changes.filter(c => differing.contains(c.path)).map(c => c -> changedThere.contains(c.path)),
      )

  /** Apply only the paths and versions shown to the user. Paths already equal at preview
    * time can advance the baseline, but must never overwrite a subsequent project edit. */
  def apply(shown: Isolation.Preview): RevertReport =
    val changes = changesIn(shown.tree)
    val reviewed = shown.changes.map(_._1.path).toSet
    val edits = changes.filter(c => reviewed(c.path)).map(c => c.path -> (c.after, c.before)).toMap
    val report = projectStore.revert(edits, shown.tree)
    val conflicted = report.conflicts.map(_._1).toSet
    val nextBase = copyStore.edited(base, changes.filterNot(c => conflicted(c.path)).map(c => c.path -> c.after).toMap)
    setBase(nextBase, copyStore)
    report

  /** Put the copy back to `base`, then let it take the project's changes. */
  def discard(): RevertReport =
    val report = copyStore.revert(pending.map(c => c.path -> (c.before, c.after)).toMap, base)
    if unapplied.isEmpty then sync()
    report

  private def base: String =
    if !Files.isRegularFile(baseFile) then
      throw IllegalStateException(
        s"the copy at ${PlatformPath.display(copy)} has lost the record of what it started from; " +
          "move the copy away to start a fresh one"
      )
    val id = Files.readString(baseFile, UTF_8).nn.trim
    if id.isEmpty then
      throw IllegalStateException(
        s"the copy at ${PlatformPath.display(copy)} has lost the record of what it started from; " +
          "move the copy away to start a fresh one"
      )
    id

  private def setBase(tree: String, storeToPin: CheckpointStore): Unit =
    OwnerOnlyFiles.createDirectories(storeDir)
    storeToPin.pinTree("isolate-base", tree)
    OwnerOnlyFiles.replace(baseFile, (tree + "\n").getBytes(UTF_8), keepPermissions = false)

  /** Advance the baseline only for paths the copy could take. A failed write must be
    * retried on the next sync, never offered as a deletion from the project. */
  private def sync(): Unit =
    val now = projectStore.snapshot()
    val changes = projectStore.changes(base, now).filterNot(change => skip(change.path))
    val report = copyStore.revert(changes.map(c => c.path -> (c.after, c.before)).toMap, now)
    val conflicts = report.conflicts.map(_._1).toSet
    refreshGit()
    // Derive the baseline from the project snapshot so concurrent edits in the copy stay pending.
    val nextBase = copyStore.edited(now, changes.filter(c => conflicts(c.path)).map(c => c.path -> c.before).toMap)
    setBase(nextBase, copyStore)

  private def create(): Unit =
    Option(copy.getParent).foreach(OwnerOnlyFiles.createDirectories)
    val staging = copy.resolveSibling(copy.getFileName.toString + ".partial").nn
    Isolation.deleteTree(staging)
    Isolation.cloneTree(project, staging)
    // A git worktree's `.git` file points into the host's main repo; drop it from the copy so
    // commands in isolate mode cannot reference or mutate the real worktree admin dir.
    val stagingGit = staging.resolve(".git").nn
    if Files.isRegularFile(stagingGit, LinkOption.NOFOLLOW_LINKS) then Files.deleteIfExists(stagingGit)
    // Open the staging copy store first so `storeDir/copy/objects` exists before `projectStore` reads it.
    val initialCopyStore = store("copy", staging, "project")
    val initialBase = initialCopyStore.snapshot()
    projectStore.snapshot()
    setBase(initialBase, initialCopyStore)
    val stamp = Isolation.gitStamp(project.resolve(".git").nn)
    OwnerOnlyFiles.replace(gitStampFile, stamp.getBytes(UTF_8), keepPermissions = false)
    Files.move(staging, copy)
    ()

  /** Give the copy the project's `.git` when either the project's or the copy's `.git`
    * changed. The copy's files now match the project's, and a stale index, branch, commit,
    * or stash in `copy/.git` would let git commands bring back old content on `/apply`. */
  private def refreshGit(): Unit =
    val source = project.resolve(".git").nn
    val copyGit = copy.resolve(".git").nn
    if Files.isDirectory(source, LinkOption.NOFOLLOW_LINKS) then
      val projectStamp = Isolation.gitStamp(source)
      val copyStamp =
        if Files.isDirectory(copyGit, LinkOption.NOFOLLOW_LINKS) then Isolation.gitStamp(copyGit)
        else ""
      val savedStamp = if Files.isRegularFile(gitStampFile) then Files.readString(gitStampFile, UTF_8) else ""
      if savedStamp != projectStamp || copyStamp != projectStamp then
        val staging = copy.resolveSibling(s"${copy.getFileName}.git.partial").nn
        Isolation.deleteTree(staging)
        Isolation.cloneTree(source, staging)
        Isolation.deleteTree(copyGit)
        Files.move(staging, copyGit)
        OwnerOnlyFiles.replace(gitStampFile, projectStamp.getBytes(UTF_8), keepPermissions = false)
    else if Files.exists(copyGit, LinkOption.NOFOLLOW_LINKS) then
      Isolation.deleteTree(copyGit)

  /** The project's configuration and keys, which the stores do not record: copied each time,
    * and removed from the copy when the project no longer has them. */
  private def copyConfig(): Unit =
    val target = copy.resolve(".atc").nn
    if PlatformPath.isLink(target) ||
      (Files.exists(target, LinkOption.NOFOLLOW_LINKS) &&
        !Files.isDirectory(target, LinkOption.NOFOLLOW_LINKS))
    then Files.delete(target)
    for file <- List("config.json", "keys.properties") do
      val source = project.resolve(".atc").nn.resolve(file).nn
      val dest = target.resolve(file).nn
      if Files.isRegularFile(source, LinkOption.NOFOLLOW_LINKS) then
        OwnerOnlyFiles.createDirectories(target)
        if PlatformPath.isLink(dest) then Files.delete(dest)
        Files.copy(
          source,
          dest,
          StandardCopyOption.REPLACE_EXISTING,
          StandardCopyOption.COPY_ATTRIBUTES,
          LinkOption.NOFOLLOW_LINKS,
        )
      else Files.deleteIfExists(dest)

object Isolation:
  /** A state of the copy, as a tree, and its changes the project does not hold yet. */
  final case class Preview(tree: String, changes: List[(Change, Boolean)])

  private val CloneTimeoutSeconds = 300L

  /** Where copies live: the platform's per-user application data directory. */
  def dataDir(home: Path): Path =
    if Platform.isMac then home.resolve("Library/Application Support/atc/isolate").nn
    else if Platform.isWindows then
      ProcessEnvironment.get("LOCALAPPDATA")
        .filter(_.nonEmpty)
        .map(Paths.get(_).nn)
        .filter(_.isAbsolute)
        .getOrElse(home.resolve("AppData/Local"))
        .resolve("atc/isolate").nn
    else
      ProcessEnvironment.get("XDG_DATA_HOME")
        .filter(_.nonEmpty)
        .map(Paths.get(_).nn)
        .filter(_.isAbsolute)
        .getOrElse(home.resolve(".local/share"))
        .resolve("atc/isolate").nn

  /** The locks this process holds, keyed by canonical path. */
  private val held = ConcurrentHashMap[Path, FileChannel]()

  private val lock = ReentrantLock()

  /** Hold the file lock until [[release]] or process exit. Return false if another process holds it. */
  private def hold(file: Path): Boolean = lock.withLock:
    val key = PlatformPath.canonical(file)
    held.containsKey(key) || {
      Option(file.getParent).foreach(OwnerOnlyFiles.createDirectories)
      val channel = FileChannel.open(file, StandardOpenOption.CREATE, StandardOpenOption.WRITE).nn
      val fileLock =
        try channel.tryLock()
        catch case _: OverlappingFileLockException => null
      if fileLock == null then
        channel.close()
        false
      else
        held.put(key, channel)
        true
    }

  /** Release a lock acquired by [[hold]]. */
  private[checkpoint] def release(file: Path): Unit = lock.withLock:
    val key = PlatformPath.canonical(file)
    Option(held.remove(key)).foreach: ch =>
      try ch.close()
      catch case NonFatal(_) => ()

  /** What of a repository's git state [[Isolation.refreshGit]] compares: `HEAD`, index,
    * packed-refs, `logs/HEAD`, and loose refs under `refs/`. Tolerates concurrent updates. */
  private def gitStamp(git: Path): String =
    def fileSummary(rel: String, file: Path): String =
      try
        if Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) then
          s"$rel ${Files.size(file)} ${Files.getLastModifiedTime(file, LinkOption.NOFOLLOW_LINKS).toMillis}"
        else rel
      catch case _: NoSuchFileException => rel
    val head = git.resolve("HEAD").nn
    val headText =
      try if Files.isRegularFile(head, LinkOption.NOFOLLOW_LINKS) then Files.readString(head, UTF_8).nn.trim else ""
      catch case _: NoSuchFileException => ""
    val fixed = List("index", "packed-refs", "logs/HEAD").map(name => fileSummary(name, git.resolve(name).nn))
    val refsDir = git.resolve("refs").nn
    val looseRefs =
      if Files.isDirectory(refsDir, LinkOption.NOFOLLOW_LINKS) then
        val entries = List.newBuilder[String]
        try
          Files.walkFileTree(
            refsDir,
            new SimpleFileVisitor[Path]:
              override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
                if attrs.isRegularFile then
                  val rel = PlatformPath.portable(git.relativize(file).nn)
                  val content =
                    try Files.readString(file, UTF_8).nn.trim
                    catch case NonFatal(_) => ""
                  entries += s"$rel=$content"
                FileVisitResult.CONTINUE
              override def visitFileFailed(file: Path, error: java.io.IOException): FileVisitResult =
                FileVisitResult.CONTINUE
          )
        catch case NonFatal(_) => ()
        entries.result().sorted
      else Nil
    (headText :: fixed ++ looseRefs).mkString("\n")

  /** Copy `source` to the new directory `target`, as copy-on-write clones where the file
    * system can make them (APFS, btrfs, XFS), keeping links as links. */
  def cloneTree(source: Path, target: Path): Unit =
    def run(command: List[String]): Either[String, Unit] =
      val process = ProcessBuilder(command.asJava).redirectErrorStream(true).start().nn
      val output =
        try
          val bytes = process.getInputStream.nn.readAllBytes().nn
          if !process.waitFor(CloneTimeoutSeconds, TimeUnit.SECONDS) then
            process.destroyForcibly()
            Left(s"${command.head} timed out after ${CloneTimeoutSeconds}s")
          else if process.exitValue == 0 then Right(())
          else Left(String(bytes, UTF_8).trim.take(500))
        catch
          case e: InterruptedException =>
            process.destroyForcibly()
            Thread.currentThread().interrupt()
            throw e
      output
    val outcome =
      if Platform.isMac then
        run(List("/bin/cp", "-c", "-R", "-p", source.toString, target.toString)).orElse:
          deleteTree(target)
          run(List("/bin/cp", "-R", "-p", source.toString, target.toString))
      else if Platform.isWindows then
        copyTree(source, target)
        Right(())
      else run(List("cp", "-a", "--reflink=auto", source.toString, target.toString))
    outcome.left.foreach: detail =>
      val suffix = if detail.isEmpty then "" else s": $detail"
      throw IllegalStateException(s"could not copy $source to $target$suffix")

  /** Windows has no cp/reflink equivalent in the launcher. Never follow links into the
    * original project or elsewhere, or copy an unrecognized reparse point as a directory.
    * Directories are created writable first and get their final attributes in `postVisitDirectory`
    * so `0555` read-only subdirectories can be populated cleanly. */
  private[atc] def copyTree(source: Path, target: Path): Unit =
    Files.walkFileTree(
      source,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
          if attrs.isOther then
            throw java.io.IOException(s"Cannot safely copy special file or reparse point: $dir")
          val dest = target.resolve(source.relativize(dir)).nn
          Files.createDirectory(dest)
          FileVisitResult.CONTINUE
        override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
          if attrs.isOther then
            throw java.io.IOException(s"Cannot safely copy special file or reparse point: $file")
          Files.copy(
            file,
            target.resolve(source.relativize(file)).nn,
            LinkOption.NOFOLLOW_LINKS,
            StandardCopyOption.COPY_ATTRIBUTES,
          )
          FileVisitResult.CONTINUE
        override def postVisitDirectory(dir: Path, error: java.io.IOException | Null): FileVisitResult =
          if error != null then throw error
          val dest = target.resolve(source.relativize(dir)).nn
          Files.setLastModifiedTime(dest, Files.getLastModifiedTime(dir, LinkOption.NOFOLLOW_LINKS))
          if !Platform.isWindows then
            val view = Files.getFileAttributeView(dest, classOf[PosixFileAttributeView], LinkOption.NOFOLLOW_LINKS)
            if view != null then
              try view.setPermissions(Files.getPosixFilePermissions(dir, LinkOption.NOFOLLOW_LINKS))
              catch case NonFatal(_) => ()
          FileVisitResult.CONTINUE
    )

  /** Delete `root` recursively without traversing symbolic links or Windows directory junctions. */
  def deleteTree(root: Path): Unit = PlatformPath.deleteTree(root)
