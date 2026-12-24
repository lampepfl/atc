package atc.checkpoint

import atc.Debug
import atc.concurrent.Locks.withLock
import atc.platform.{OwnerOnlyFiles, Platform, PlatformPath}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.{BasicFileAttributes, DosFileAttributeView, PosixFilePermission}
import java.nio.file.{
  AccessDeniedException,
  AtomicMoveNotSupportedException,
  Files,
  LinkOption,
  Path,
  Paths,
  StandardCopyOption,
}
import java.security.MessageDigest
import java.text.Normalizer
import java.util.{HexFormat, Locale}
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** A recorded path: git's mode (`100644`, `100755` or `120000`) and object id. */
final case class Entry(mode: String, oid: String):
  def isRegular: Boolean = mode == "100644" || mode == "100755"

/** A path that differs between two snapshots, with added and deleted line counts
  * (`None` for binary content). */
final case class Change(path: String, before: Option[Entry], after: Option[Entry], lines: Option[(Int, Int)])

/** What a revert did, per project-relative path. */
final case class RevertReport(
  restored: List[String],
  deleted: List[String],
  merged: List[String],
  conflicts: List[(String, String)],
):
  def reverted: List[String] = restored ++ deleted ++ merged

/** Snapshots of a project's files in a git object store kept outside the project.
  *
  * The store has its own index, which serves as a stat cache, and borrows the objects
  * of `alternates` (by default the project's repository, when the project is the root
  * of a git work tree). Recorded: tracked and untracked files git does not ignore,
  * except new files over `maxNewFileBytes`, nested repositories and the paths `exclude`
  * names. Git runs with the store as its directory, never with the project's
  * repository, whose configuration the agent may have written. All operations are
  * serialized across threads and processes. */
final class CheckpointStore(
  val dir: Path,
  project: Path,
  exclude: String => Boolean,
  alternates: List[Path],
  maxNewFileBytes: Long,
):
  def this(dir: Path, project: Path, exclude: String => Boolean) =
    this(dir, project, exclude, CheckpointStore.projectObjects(project).toList, CheckpointStore.MaxNewFileBytes)

  private val lock = ReentrantLock()
  private val git = Git(dir, project)
  private var headTree: Option[String] = None
  private var opened = false

  private def serialized[T](body: => T): T =
    lock.withLock(OwnerOnlyFiles.withFileLock(dir.resolve("atc").nn)(body))

  /** Record the project and return the tree id. `force` lists project-relative
    * paths written since the last snapshot: git compares timestamps in whole
    * seconds, so a same-size rewrite within one second is otherwise missed. */
  def snapshot(force: Iterable[String] = Nil): String = serialized:
    open()
    val status =
      git("status", "--porcelain=v2", "-z", "--no-renames", "--ignore-submodules=all", "--untracked-files=all")
    val (changed, deleted, untracked) = CheckpointStore.parseStatus(status)
    if untracked.size > CheckpointStore.MaxNewFiles then
      throw IllegalStateException(
        s"${untracked.size} files are new to the checkpoint store, more than ${CheckpointStore.MaxNewFiles}"
      )
    val added = untracked.filter(recordable)
    val kept = changed.filter(!exclude(_))
    val dropped = deleted ++ changed.filter(exclude) ++ caseStale(added)
    if dropped.nonEmpty then git.withInput(nul(dropped), "update-index", "-z", "--force-remove", "--stdin")
    val updates = kept ++ added
    if updates.nonEmpty then
      // A loose object costs about half a millisecond on macOS; bulk-checkin writes one pack.
      val bulk = if updates.size >= 200 then List("-c", "core.bigFileThreshold=1") else Nil
      git.withInput(nul(updates), bulk ++ List("update-index", "-z", "--add", "--remove", "--stdin")*)
    val touched = updates.toSet ++ dropped.toSet
    rehash(force.filterNot(touched.contains))
    val tree = text(git("write-tree"))
    if !headTree.contains(tree) then
      val commit = text(git("commit-tree", tree, "-m", "atc checkpoint"))
      git("update-ref", "HEAD", commit)
      headTree = Some(tree)
    tree

  /** The paths that differ between trees `a` and `b`. */
  def changes(a: String, b: String): List[Change] = serialized:
    if a == b then Nil
    else
      open()
      val raw = split(git("diff-tree", "-r", "-z", "--no-renames", "--no-commit-id", "--raw", a, b))
      val counts = CheckpointStore.parseNumstat(
        split(git(
          "diff-tree",
          "-r",
          "-z",
          "--no-renames",
          "--no-commit-id",
          "--no-ext-diff",
          "--no-textconv",
          "--numstat",
          a,
          b,
        ))
      )
      raw.grouped(2).collect {
        case List(header, path) if header.startsWith(":") =>
          val fields = header.drop(1).split(' ')
          Change(path, entry(fields(0), fields(2)), entry(fields(1), fields(3)), counts.getOrElse(path, None))
      }.toList

  /** Lightweight path-only diff between trees `a` and `b` (no blob reads or `--numstat`). */
  def changedPaths(a: String, b: String): Set[String] = serialized:
    if a == b then Set.empty
    else
      open()
      split(git("diff-tree", "-r", "-z", "--no-renames", "--no-commit-id", "--name-only", a, b)).toSet

  /** `tree` with each path of `edits` set to its entry, or removed. */
  def edited(tree: String, edits: Map[String, Option[Entry]]): String = serialized:
    if edits.isEmpty then tree
    else
      open()
      val index = dir.resolve(s"edit-${java.util.UUID.randomUUID()}.index").nn
      try
        val scratch = Git(dir, project, Some(index))
        scratch("read-tree", tree)
        // Deletions first, then additions in deterministic path order (handles file <-> dir swaps).
        val lines = edits.toList.sortBy((path, entry) => (entry.isDefined, path)).map: (path, entry) =>
          entry.fold(s"0 ${"0" * tree.length}\t$path")(e => s"${e.mode} ${e.oid}\t$path")
        scratch.withInput(nul(lines), "update-index", "-z", "--index-info")
        text(scratch("write-tree"))
      finally Files.deleteIfExists(index)

  /** Keep the objects of `trees` and `blobsToPack` alive under `name`, and copy those
    * blobs into the store's own objects, so that a revert or isolate apply does not
    * depend on the project's repository keeping them. */
  def keep(name: String, trees: Seq[String], blobsToPack: Iterable[String]): Unit = serialized:
    open()
    val listing = trees.distinct.zipWithIndex.map((tree, i) => s"040000 tree $tree\t$i\n").mkString
    val holder = text(git.withInput(listing.getBytes(UTF_8), "mktree"))
    git("update-ref", s"refs/atc/turns/$name", holder)
    val blobs = blobsToPack.toList.distinct
    if blobs.nonEmpty then
      git.withInput(
        (blobs.mkString("\n") + "\n").getBytes(UTF_8),
        "pack-objects",
        "-q",
        dir.resolve("objects/pack/pack").toString,
      )
    ()

  /** Pin `tree` and pack its blobs into the store so upstream `git gc` cannot drop them. */
  def pinTree(name: String, tree: String): Unit = serialized:
    open()
    val listing = s"040000 tree $tree\t0\n"
    val holder = text(git.withInput(listing.getBytes(UTF_8), "mktree"))
    git("update-ref", s"refs/atc/$name", holder)
    val oids = split(git("ls-tree", "-r", "-z", "--full-tree", tree)).flatMap: line =>
      line.split("\t", 2).headOption.map(_.split(' ')).collect { case Array(_, "blob", oid) => oid }
    if oids.nonEmpty then
      git.withInput(
        (oids.distinct.mkString("\n") + "\n").getBytes(UTF_8),
        "pack-objects",
        "-q",
        dir.resolve("objects/pack/pack").toString,
      )
    ()

  /** Keep the newest `count` recorded turns, consolidate accumulated packs, and prune old unreachable objects. */
  def prune(count: Int): Unit = serialized:
    open()
    val refs = text(git("for-each-ref", "--format=%(refname)", "refs/atc/turns/")).linesIterator.toList.sorted
    refs.dropRight(count).foreach(ref => git("update-ref", "-d", ref))
    val packDir = dir.resolve("objects/pack").nn
    val packCount =
      if Files.isDirectory(packDir) then
        Using.resource(Files.list(packDir).nn)(_.iterator.nn.asScala.count(_.getFileName.toString.endsWith(".pack")))
      else 0
    if packCount > CheckpointStore.RepackThreshold then
      git("repack", "-a", "-d", "-q")
    git("prune", "--expire=1.day.ago")

  /** Put each path back to `target`, its state before the agent changed it, where
    * the project still holds `expected`, the agent's last state. A text file the
    * user edited since gets a three-way merge with `expected` as the base, written
    * only when clean; every other difference is left alone and reported. `dirs` is
    * a tree whose directories are kept even when a revert empties them. */
  def revert(paths: Map[String, (Option[Entry], Option[Entry])], dirs: String): RevertReport = serialized:
    val current = entries(snapshotInternal(), paths.keys)
    var deletes = List.empty[String]
    var writes = List.empty[(String, Entry, Option[Array[Byte]])]
    var conflicts = List.empty[(String, String)]
    for (path, (target, expected)) <- paths.toList.sortBy(_._1) do
      if exclude(path) then conflicts ::= (path, "it is excluded by the current policy")
      else if symlinkedParent(path) then conflicts ::= (path, "a parent directory is a symbolic link")
      else
        val now = current.get(path).orElse(Option.when(unrecorded(path))(Entry("?", "?")))
        if now == target then ()
        else if now == expected then
          target match
            case None => deletes ::= path
            case Some(entry) => writes ::= (path, entry, None)
        else
          mergeOrConflict(path, target, expected, now) match
            case Right((entry, content)) => writes ::= (path, entry, Some(content))
            case Left(reason) => conflicts ::= (path, reason)
    val contents = blobs(writes.collect { case (_, entry, None) => entry.oid })
    var deleted = List.empty[String]
    for path <- deletes do
      if symlinkedParent(path) then conflicts ::= (path, "a parent directory is a symbolic link")
      else
        try
          deleteTarget(resolve(path))
          deleted ::= path
        catch case NonFatal(e) => conflicts ::= (path, s"could not delete it: ${Debug.message(e)}")
    removeEmptyDirectories(deleted, dirs)
    var restored = List.empty[String]
    var merged = List.empty[String]
    for (path, entry, content) <- writes do
      val bytes = content.orElse(contents.get(entry.oid))
      if symlinkedParent(path) then conflicts ::= (path, "a parent directory is a symbolic link")
      else if bytes.isEmpty then conflicts ::= (path, "its earlier content is no longer available")
      else
        try
          write(path, entry, bytes.get)
          if content.isEmpty then restored ::= path else merged ::= path
        catch case NonFatal(e) => conflicts ::= (path, s"could not write it: ${Debug.message(e)}")
    RevertReport(restored.sorted, deleted.sorted, merged.sorted, conflicts.sortBy(_._1))

  private def snapshotInternal(): String =
    open()
    val status =
      git("status", "--porcelain=v2", "-z", "--no-renames", "--ignore-submodules=all", "--untracked-files=all")
    val (changed, deleted, untracked) = CheckpointStore.parseStatus(status)
    if untracked.size > CheckpointStore.MaxNewFiles then
      throw IllegalStateException(
        s"${untracked.size} files are new to the checkpoint store, more than ${CheckpointStore.MaxNewFiles}"
      )
    val added = untracked.filter(recordable)
    val kept = changed.filter(!exclude(_))
    val dropped = deleted ++ changed.filter(exclude) ++ caseStale(added)
    if dropped.nonEmpty then git.withInput(nul(dropped), "update-index", "-z", "--force-remove", "--stdin")
    val updates = kept ++ added
    if updates.nonEmpty then
      val bulk = if updates.size >= 200 then List("-c", "core.bigFileThreshold=1") else Nil
      git.withInput(nul(updates), bulk ++ List("update-index", "-z", "--add", "--remove", "--stdin")*)
    val tree = text(git("write-tree"))
    if !headTree.contains(tree) then
      val commit = text(git("commit-tree", tree, "-m", "atc checkpoint"))
      git("update-ref", "HEAD", commit)
      headTree = Some(tree)
    tree

  /** Create the store on first use, and borrow only alternates with matching object format. */
  private def open(): Unit =
    if !opened then
      val headFile = dir.resolve("HEAD").nn
      val attrsFile = dir.resolve("info/attributes").nn
      val configFile = dir.resolve("config").nn
      if !Files.isRegularFile(headFile) then
        Option(dir.getParent).foreach(OwnerOnlyFiles.createDirectories)
        val format = alternates.view.flatMap(CheckpointStore.objectFormat).headOption.getOrElse("sha1")
        OwnerOnlyFiles.createDirectories(dir)
        Git.run(
          List("git", "init", "-q", "--bare", "--template=", s"--object-format=$format", dir.toString),
          Array.emptyByteArray,
          None,
        )
      // Write config and attributes idempotently so an interrupted init recovers cleanly.
      val existingConfig = if Files.isRegularFile(configFile) then Files.readString(configFile, UTF_8) else ""
      if !existingConfig.contains("fsmonitor = false") then
        Files.writeString(configFile, existingConfig + CheckpointStore.config, UTF_8)
      if !Files.isRegularFile(attrsFile) then
        Files.createDirectories(dir.resolve("info"))
        // The highest-precedence attributes: exact bytes, no filters and no line-ending conversion.
        Files.writeString(attrsFile, "* -text -eol -filter -ident -working-tree-encoding\n", UTF_8)
      val storeFormat = CheckpointStore.objectFormat(dir.resolve("objects").nn).getOrElse("sha1")
      val compatible = alternates.filter(alt => CheckpointStore.objectFormat(alt).getOrElse("sha1") == storeFormat)
      val file = dir.resolve("objects/info/alternates").nn
      val wanted = compatible.map(p => s"${PlatformPath.portable(p)}\n").mkString
      val present = if Files.exists(file) then Files.readString(file, UTF_8) else ""
      if present != wanted then
        Files.writeString(file, wanted, UTF_8)
        // Objects the index names may have come from a source no longer borrowed: hash every file again.
        Files.deleteIfExists(dir.resolve("index"))
      // Purge any previously-indexed paths that now match an exclude rule (newly classified/locked).
      val staleExcluded = split(git("ls-files", "-z")).filter(exclude)
      if staleExcluded.nonEmpty then
        git.withInput(nul(staleExcluded), "update-index", "-z", "--force-remove", "--stdin")
      opened = true
    if headTree.isEmpty then
      headTree = Option(text(git.check(false, "rev-parse", "-q", "--verify", "HEAD^{tree}"))).filter(_.nonEmpty)

  /** A new untracked path worth recording. */
  private def recordable(path: String): Boolean =
    !path.endsWith("/") && !exclude(path) &&
      (try
        val attributes = Files.readAttributes(resolve(path), classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
        attributes.isSymbolicLink || (attributes.isRegularFile && attributes.size <= maxNewFileBytes)
      catch case NonFatal(_) => false)

  /** On a case-insensitive file system, recorded paths whose exact spelling is gone
    * because a new path differs from them only by case (a case-only rename). */
  private def caseStale(added: List[String]): List[String] =
    if !Platform.caseInsensitivePaths || added.isEmpty then Nil
    else
      val fold = (s: String) => Normalizer.normalize(s, Normalizer.Form.NFC).nn.toLowerCase(Locale.ROOT)
      val newFolds = added.map(fold).toSet
      val addedSet = added.toSet
      split(git("ls-files", "-z")).filter(p => !addedSet.contains(p) && newFolds.contains(fold(p)) && !existsExactly(p))

  /** Hash `paths` again and record them, when they are regular files already recorded.
    * Uses explicit `-- <paths>` batches instead of `--stdin-paths` so filenames starting
    * with `"` are never C-unquoted by git. */
  private def rehash(paths: Iterable[String]): Unit =
    val candidates = paths.toList.distinct.filter: path =>
      !path.contains('\n') && !exclude(path) && Files.isRegularFile(resolve(path), LinkOption.NOFOLLOW_LINKS)
    if candidates.nonEmpty then
      val recorded = candidates.grouped(100).flatMap: batch =>
        split(git(List("ls-files", "-z", "-s", "--") ++ batch.map(":(literal)" + _)*)).flatMap: line =>
          line.split("\t", 2) match
            case Array(meta, path) => Some(path -> meta.takeWhile(_ != ' '))
            case _ => None
      .toMap
      val known =
        candidates.filter(p => recorded.contains(p) && Files.isRegularFile(resolve(p), LinkOption.NOFOLLOW_LINKS))
      for batch <- known.grouped(100) do
        val stillPresent = batch.filter(p => Files.isRegularFile(resolve(p), LinkOption.NOFOLLOW_LINKS))
        if stillPresent.nonEmpty then
          val oids = text(git(List("hash-object", "-w", "--no-filters", "--") ++ stillPresent*)).linesIterator.toList
          val info = stillPresent.zip(oids).map: (path, oid) =>
            val mode =
              if Platform.isWindows then recorded(path)
              else if isOwnerExecutable(resolve(path)) then "100755"
              else "100644"
            s"$mode $oid\t$path"
          git.withInput(nul(info), "update-index", "-z", "--index-info")

  private def isOwnerExecutable(path: Path): Boolean =
    try Files.getPosixFilePermissions(path, LinkOption.NOFOLLOW_LINKS).nn.contains(PosixFilePermission.OWNER_EXECUTE)
    catch case NonFatal(_) => false

  /** Map each of `paths` present in `tree` to its entry. */
  private def entries(tree: String, paths: Iterable[String]): Map[String, Entry] =
    val wanted = paths.toSet
    val listing =
      if wanted.size > 100 then git("ls-tree", "-r", "-z", "--full-tree", tree)
      else git(List("ls-tree", "-r", "-z", "--full-tree", tree, "--") ++ wanted.map(":(literal)" + _)*)
    split(listing).flatMap: line =>
      line.split("\t", 2) match
        case Array(meta, path) if wanted.contains(path) =>
          meta.split(' ') match
            case Array(mode, _, oid) => Some(path -> Entry(mode, oid))
            case _ => None
        case _ => None
    .toMap

  /** The content of each object id, read through one `cat-file --batch`; missing objects are left out. */
  private def blobs(oids: List[String]): Map[String, Array[Byte]] =
    if oids.isEmpty then Map.empty
    else
      val out = git.withInput((oids.distinct.mkString("\n") + "\n").getBytes(UTF_8), "cat-file", "--batch")
      var result = Map.empty[String, Array[Byte]]
      var at = 0
      var end = out.indexOf('\n'.toByte, at)
      while at < out.length && end >= 0 do
        val header = String(out, at, end - at, UTF_8).split(' ')
        at = end + 1
        if header.length == 3 && header(1) == "blob" then
          val size = header(2).toInt
          result += header(0) -> java.util.Arrays.copyOfRange(out, at, at + size).nn
          at += size + 1
        end = if at < out.length then out.indexOf('\n'.toByte, at) else -1
      result

  /** Merge the user's later edit of a text file with the undo of the agent's change. */
  private def mergeOrConflict(
    path: String,
    target: Option[Entry],
    expected: Option[Entry],
    now: Option[Entry],
  ): Either[String, (Entry, Array[Byte])] =
    (target, expected, now) match
      case (Some(t), Some(e), Some(n)) if t.isRegular && e.isRegular && n.isRegular =>
        val mode = if n.mode == e.mode then t.mode else n.mode
        val contents = blobs(List(t.oid, e.oid, n.oid))
        if List(t, e, n).exists(x => !contents.contains(x.oid)) then Left("its earlier content is no longer available")
        else if t.oid == e.oid then Right((Entry(mode, n.oid), contents(n.oid))) // agent only changed mode
        else if e.oid == n.oid then Right((Entry(mode, t.oid), contents(t.oid))) // user only changed mode
        else
          val temp = Files.createTempDirectory(dir, "merge").nn
          try
            val files = List("current" -> n, "agent" -> e, "before" -> t).map: (name, entry) =>
              val file = temp.resolve(name).nn
              Files.write(file, contents(entry.oid))
              file.toString
            val result = Git.run(
              List("git", "merge-file", "-p", "-L", "current", "-L", "agent", "-L", "before") ++ files,
              Array.emptyByteArray,
              None,
              check = false,
            )
            if result.exit == 0 then Right((Entry(mode, ""), result.out))
            else if result.exit > 0 && result.exit < 128 then Left("both versions changed the same lines")
            else Left("both versions changed it and they cannot be merged")
          finally
            try PlatformPath.deleteTree(temp)
            catch case NonFatal(_) => ()
      case (_, _, Some(Entry("?", _))) => Left("it exists but is not recorded (ignored, too large or excluded)")
      case (None, _, _) => Left("deleting it would lose a later change")
      case (_, None, _) => Left("it exists now and would be overwritten")
      case (_, _, None) => Left("it was deleted meanwhile")
      case _ => Left("it is not a regular file and was changed meanwhile")

  private def deleteTarget(target: Path): Unit =
    try Files.delete(target)
    catch
      case e: AccessDeniedException if Platform.isWindows && Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) =>
        val view = Files.getFileAttributeView(target, classOf[DosFileAttributeView], LinkOption.NOFOLLOW_LINKS)
        if view == null || !view.readAttributes().nn.isReadOnly then throw e
        view.setReadOnly(false)
        Files.delete(target)

  private def write(path: String, entry: Entry, content: Array[Byte]): Unit =
    val target = resolve(path)
    Option(target.getParent).foreach(Files.createDirectories(_))
    // A directory here was emptied by the deletions of this revert; delete fails if it is not empty.
    if Files.isDirectory(target, LinkOption.NOFOLLOW_LINKS) then Files.delete(target)
    if entry.mode == "120000" then
      if Files.exists(target, LinkOption.NOFOLLOW_LINKS) then deleteTarget(target)
      Files.createSymbolicLink(target, Paths.get(String(content, UTF_8)))
    else
      val parent = Option(target.getParent).getOrElse(project)
      val temp = Files.createTempFile(parent, ".atc-", ".tmp").nn
      try
        Files.write(temp, content)
        if !Platform.isWindows then Files.setPosixFilePermissions(temp, permissions(target, entry.mode == "100755"))
        if Platform.isWindows && Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) then
          val view = Files.getFileAttributeView(target, classOf[DosFileAttributeView], LinkOption.NOFOLLOW_LINKS)
          if view != null && view.readAttributes().nn.isReadOnly then view.setReadOnly(false)
        try Files.move(temp, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        catch case _: AtomicMoveNotSupportedException => Files.move(temp, target, StandardCopyOption.REPLACE_EXISTING)
      finally Files.deleteIfExists(temp)
    ()

  /** The permissions a rewritten file gets: those of the regular file it replaces (never a
    * symlink's `0777`), or `rw-r--r--`, with execute set where read is when `executable`,
    * and cleared otherwise. */
  private def permissions(target: Path, executable: Boolean): java.util.Set[PosixFilePermission] =
    import PosixFilePermission.*
    val default = Set(OWNER_READ, OWNER_WRITE, GROUP_READ, OTHERS_READ)
    val current =
      if Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) then
        try Files.getPosixFilePermissions(target, LinkOption.NOFOLLOW_LINKS).nn.asScala.toSet
        catch case NonFatal(_) => default
      else default
    val execute = List(OWNER_READ -> OWNER_EXECUTE, GROUP_READ -> GROUP_EXECUTE, OTHERS_READ -> OTHERS_EXECUTE)
    val kept = current -- execute.map(_._2)
    (if executable then kept ++ execute.collect { case (read, exec) if current.contains(read) => exec }
     else kept).asJava

  /** Remove the directories that deleting `deleted` left empty and that `dirs` does not hold. */
  private def removeEmptyDirectories(deleted: List[String], dirs: String): Unit =
    val parents = deleted.flatMap(path =>
      Iterator.iterate(path)(p => p.take(p.lastIndexOf('/').max(0))).drop(1).takeWhile(_.nonEmpty)
    )
    if parents.nonEmpty then
      val keep = split(git("ls-tree", "-d", "-r", "-z", "--name-only", "--full-tree", dirs)).toSet
      for directory <- parents.distinct.sortBy(-_.count(_ == '/')) if !keep.contains(directory) do
        try Files.delete(resolve(directory))
        catch case NonFatal(_) => ()

  /** A path on disk with this exact spelling that the current snapshot does not record. */
  private def unrecorded(path: String): Boolean =
    val file = resolve(path)
    Files.exists(file, LinkOption.NOFOLLOW_LINKS) && !Files.isDirectory(file, LinkOption.NOFOLLOW_LINKS) &&
    existsExactly(path)

  /** Whether each component of `path` exists with exactly this spelling (O(1) via `toRealPath`). */
  private def existsExactly(path: String): Boolean =
    val file = resolve(path)
    if !Files.exists(file, LinkOption.NOFOLLOW_LINKS) then false
    else if !Platform.caseInsensitivePaths then true
    else
      try
        val realProject = project.toRealPath(LinkOption.NOFOLLOW_LINKS).nn
        val realFile = file.toRealPath(LinkOption.NOFOLLOW_LINKS).nn
        if !realFile.startsWith(realProject) then false
        else
          val actual = PlatformPath.portable(realProject.relativize(realFile).nn)
          Normalizer.normalize(actual, Normalizer.Form.NFC) == Normalizer.normalize(path, Normalizer.Form.NFC)
      catch case NonFatal(_) => false

  /** Whether a directory on the way to `path` is a symbolic link or Windows junction,
    * which could lead outside the project. */
  private def symlinkedParent(path: String): Boolean =
    path.split('/')
      .dropRight(1)
      .scanLeft(project)((dir, name) => dir.resolve(name).nn)
      .drop(1)
      .exists(PlatformPath.isLink)

  private def resolve(path: String): Path = project.resolve(PlatformPath.native(path)).nn
  private def entry(mode: String, oid: String): Option[Entry] = Option.when(mode != "000000")(Entry(mode, oid))
  private def nul(paths: Iterable[String]): Array[Byte] = paths.mkString("", "\u0000", "\u0000").getBytes(UTF_8)
  private def split(out: Array[Byte]): List[String] = String(out, UTF_8).split('\u0000').toList.filter(_.nonEmpty)
  private def text(out: Array[Byte]): String = String(out, UTF_8).trim

private[atc] object CheckpointStore:
  /** New files larger than this are not recorded. */
  val MaxNewFileBytes: Long = 2L * 1024 * 1024
  /** A snapshot that finds more new files than this gives up: the directory is
    * probably not a project (a home directory, a disk root). */
  val MaxNewFiles: Int = 100_000
  /** Consolidate accumulated packfiles once this many exist during prune. */
  private val RepackThreshold: Int = 8

  /** Stable SHA-256 directory key per canonical project path. */
  def digest(project: Path): String =
    HexFormat.of().nn.formatHex(MessageDigest.getInstance("SHA-256").nn.digest(project.toString.getBytes(UTF_8)))

  /** Settings appended to the store's configuration. `ignorecase` is off so that
    * case-only renames are visible; `longpaths` is enabled on Windows; the file
    * system monitor could run a program so it is off. */
  val config: String =
    s"""
       |[core]
       |	bare = false
       |	autocrlf = false
       |	safecrlf = false
       |	ignorecase = false
       |	longpaths = ${Platform.isWindows}
       |	precomposeunicode = ${Platform.isMac}
       |	filemode = ${!Platform.isWindows}
       |	untrackedCache = true
       |	fsmonitor = false
       |	bigFileThreshold = 512m
       |[status]
       |	showUntrackedFiles = all
       |	renames = false
       |[index]
       |	version = 4
       |[gc]
       |	auto = 0
       |[maintenance]
       |	auto = false
       |""".stripMargin

  /** Changed, deleted and untracked paths from `status --porcelain=v2 -z`. */
  def parseStatus(out: Array[Byte]): (List[String], List[String], List[String]) =
    val records = String(out, UTF_8).split('\u0000').toList
    val tracked = records.filter(_.startsWith("1 ")).flatMap: record =>
      val fields = record.split(" ", 9)
      Option.when(fields.length == 9 && fields(1)(1) != '.')((fields(1)(1), fields(8)))
    (
      tracked.collect { case (state, path) if state != 'D' => path },
      tracked.collect { case ('D', path) => path },
      records.filter(_.startsWith("? ")).map(_.drop(2)),
    )

  /** Line counts per path from `diff-tree --numstat -z`; binary files map to `None`. */
  def parseNumstat(records: List[String]): Map[String, Option[(Int, Int)]] =
    records.flatMap: record =>
      record.split("\t", 3) match
        case Array(added, deleted, path) => Some(path -> added.toIntOption.zip(deleted.toIntOption))
        case _ => None
    .toMap

  /** The object directory of the repository whose work tree root is `project`,
    * found without running git in the project. Unreadable or malformed `.git`
    * metadata returns `None` rather than failing session startup. */
  def projectObjects(project: Path): Option[Path] =
    try
      val dotGit = project.resolve(".git").nn
      val gitDir =
        if Files.isDirectory(dotGit) then Some(dotGit)
        else if Files.isRegularFile(dotGit) then
          Files.readString(dotGit, UTF_8).linesIterator.collectFirst {
            case line if line.startsWith("gitdir:") => project.resolve(line.drop(7).trim).nn.normalize.nn
          }
        else None
      val common = gitDir.map: d =>
        val file = d.resolve("commondir").nn
        if Files.isRegularFile(file) then d.resolve(Files.readString(file, UTF_8).trim).nn.normalize.nn else d
      common.map(_.resolve("objects").nn).filter(Files.isDirectory(_))
    catch case NonFatal(_) => None

  /** `sha256` when the repository owning `objects` uses it. */
  def objectFormat(objects: Path): Option[String] =
    Option(objects.getParent).flatMap: parent =>
      val config = parent.resolve("config").nn
      try
        Option.when(Files.isRegularFile(config) &&
          Files.readString(config, UTF_8).linesIterator.exists(_.trim.matches("(?i)objectformat\\s*=\\s*sha256")))(
          "sha256"
        )
      catch case NonFatal(_) => None
