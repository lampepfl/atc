package atc.config

import atc.TextFiles
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import scala.util.control.NonFatal

/** Atomic, trust-preserving edits to configuration files, with relative path formatting
  * and layer-override notes. Shared across CLI commands and IDE configuration handlers. */
private[atc] object ConfigEdits:
  private def normalized(path: Path): Path = path.toAbsolutePath.nn.normalize.nn

  /** A path under `cwd` relative to it, others as [[PlatformPath.display]] shows them. */
  def display(cwd: Path, path: Path): String = PlatformPath.displayRelative(cwd, path)

  /** Use the enclosing project or start one in cwd. Never write a project setting to the global config. */
  def projectTargetRoot(cwd: Path, globalDir: Path): Option[Path] =
    val root = PlatformPath.canonical(Config.nonGlobalProjectRoot(cwd, globalDir).getOrElse(cwd))
    val isGlobal =
      Config.samePath(root / ".atc", globalDir) ||
        Config.samePath(Config.projectPath(root), globalDir / "config.json") ||
        PlatformPath.within(root, PlatformPath.canonical(globalDir))
    Option.when(!isGlobal)(root)

  /** The startup prompt saves only this setting, even when creating a project config.
    * Automatic resume is a grant. Carry forward trust only for the exact config and keys
    * already approved, plus the user's choice. Never approve other pending grants. */
  def saveProjectStartup(cwd: Path, globalDir: Path, startup: String)(reload: => Unit): Path =
    val root = projectTargetRoot(cwd, globalDir).getOrElse(
      throw IllegalArgumentException("This directory has no separate project config.")
    )
    checkWritableProjectConfig(root).left.foreach(reason => throw IllegalArgumentException(reason))
    val path = Config.projectPath(root)
    val original = Option.when(Files.exists(path, LinkOption.NOFOLLOW_LINKS))(ConfigLayer.readText(path))
    val text = original.getOrElse("{}\n")
    val updated = ObjectText.withTopLevel(text, "startup", ujson.Str(startup), where = path.toString)
    val before = ConfigLayer.parse(text, path.toString)
    val after = ConfigLayer.parse(updated, path.toString)
    val keys = ProjectTrust.readKeys(root, globalDir)
    val trusted = ProjectTrust.pending(root, before, keys, globalDir).isEmpty
    writeProjectConfig(
      root,
      original.isDefined,
      Files.exists(root / ".atc", LinkOption.NOFOLLOW_LINKS),
      original.map(TextFiles.strictUtf8),
      TextFiles.strictUtf8(updated),
    ):
      if trusted && startup == "resume" then
        ProjectTrust.trust(root, after, keys, globalDir)
        try reload
        catch
          case NonFatal(error) =>
            ProjectTrust.trust(root, before, keys, globalDir)
            throw error
      else reload
    path

  /** Refuse symlinked, non-regular, or foreign-owned non-global config files and their parent directory. */
  def checkWritableFile(path: Path): Either[String, Unit] =
    val abs = normalized(path)
    val parentError = Option(abs.getParent).collectFirst:
      case dir if PlatformPath.isLink(dir) =>
        s"$dir is a symbolic link; atc does not write a project config through it"
      case dir if Files.exists(dir, LinkOption.NOFOLLOW_LINKS) && !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) =>
        s"$dir is not a directory"
      case dir if OwnerOnlyFiles.foreignOwner(dir).isDefined =>
        s"$dir belongs to another user; atc does not write there"
    parentError.orElse:
      if PlatformPath.isLink(abs) then Some(s"$abs is a symbolic link; atc does not write a project config through it")
      else if Files.exists(abs, LinkOption.NOFOLLOW_LINKS) && !Files.isRegularFile(abs, LinkOption.NOFOLLOW_LINKS) then
        Some(s"$abs is not a regular file")
      else if OwnerOnlyFiles.foreignOwner(abs).isDefined then
        Some(s"$abs belongs to another user; atc does not write there")
      else None
    .toLeft(())

  /** Refuse symlinked, special, mis-typed, or foreign-owned `.atc` / `.atc/config.json` under `root`. */
  def checkWritableProjectConfig(root: Path): Either[String, Unit] =
    checkWritableFile(Config.projectPath(root))

  /** Atomically create or replace `<root>/.atc/config.json` with `updatedBytes`, run `afterWrite`,
    * and roll back the file (or newly created `.atc` / `config.json`) if anything fails. */
  def writeProjectConfig(
    root: Path,
    existed: Boolean,
    atcExisted: Boolean,
    originalBytes: Option[Array[Byte]],
    updatedBytes: Array[Byte],
  )(afterWrite: => Unit): Unit =
    val config = Config.projectPath(root)
    val atc = config.getParent.nn
    var createdAtc = false
    var createdConfig = false
    var wroteConfig = false
    try
      checkWritableProjectConfig(root).left.foreach(reason => throw IllegalArgumentException(reason))
      if !existed then
        if !atcExisted then
          Files.createDirectory(atc)
          createdAtc = true
        checkWritableProjectConfig(root).left.foreach(reason => throw IllegalArgumentException(reason))
        Files.write(
          config,
          updatedBytes,
          StandardOpenOption.CREATE_NEW,
          StandardOpenOption.WRITE,
          LinkOption.NOFOLLOW_LINKS,
        )
        createdConfig = true
      else
        OwnerOnlyFiles.replace(config, updatedBytes, keepPermissions = true)
        wroteConfig = true
      afterWrite
    catch
      case NonFatal(e) =>
        def restoring(step: => Unit): Unit =
          try step
          catch case NonFatal(failure) => e.addSuppressed(failure)
        if wroteConfig then
          originalBytes.foreach: bytes =>
            restoring:
              if !PlatformPath.isLink(atc) && !PlatformPath.isLink(config) then
                OwnerOnlyFiles.replace(config, bytes, keepPermissions = true)
        else
          if createdConfig then restoring(Files.deleteIfExists(config))
          if createdAtc then restoring(Files.deleteIfExists(atc))
        throw e

  /** The note on a value of `key` saved to `path`, naming a config file that comes after it in
    * `configuration`, sets the key too and so wins over it at the next start. */
  def saved(configuration: Configuration, cwd: Path, key: String, path: Path): String =
    val later = configuration.layers.dropWhile(!_.path.exists(Config.samePath(_, path))).drop(1)
      .filter(l => l.origin != Origin.Session && l.defines(key)).flatMap(_.path).lastOption
    s" (saved to ${display(cwd, path)}" +
      later.fold("")(p => s"; ${display(cwd, p)} also sets $key and wins at the next start") + ")"

  /** Change config files with `write`, then run `use` (which loads them), so that a failure of
    * either leaves the files as they were. `files` are those `write` may change; the global
    * config of `atcDir` among them is created first when it is missing. A project the user
    * trusted stays trusted when its config is among them, and one that was not trusted is not:
    * the user's own edit must not make it ask again. It is trusted again once the files hold
    * their final text, before `use` reads them. On failure the files get their bytes back, those
    * created are deleted, trust is restored when all files were restored cleanly, and the failure
    * is thrown again. */
  def editConfigs[A](cwd: Path, atcDir: Path, files: List[Path])(write: => Unit)(use: => A): A =
    val global = normalized(atcDir / "config.json")
    val uniqueFiles = files.distinctBy(normalized)
    // A repository can ship `.atc`, or the config in it, as a link that points the write at
    // another file. The global config is the user's own and may be a link they made; it is
    // told apart by its name, since a link to it would resolve to the same file.
    uniqueFiles.filterNot(normalized(_) == global).foreach: path =>
      checkWritableFile(path).left.foreach(reason => throw IllegalArgumentException(reason))
    // Resolve symlinks (permitted for the user's global config) so rollback restores
    // the link target in place rather than overwriting the symbolic link itself.
    val originals = uniqueFiles.filter(Files.exists(_)).map: p =>
      val target = p.toRealPath().nn
      target -> Files.readAllBytes(target).nn
    val created =
      if uniqueFiles.exists(normalized(_) == global) && !Files.exists(global) then Config.ensureGlobal(global) else Nil
    val project = Config.nonGlobalProjectRoot(cwd, atcDir).map(Config.projectPath)
    val trusted = project.exists(p => uniqueFiles.exists(Config.samePath(_, p))) &&
      ProjectTrust.pending(cwd, atcDir).isEmpty
    def retrust(): Unit = if trusted then ProjectTrust.trust(cwd, atcDir)
    try
      write
      retrust()
      use
    catch
      case NonFatal(e) =>
        var restoredCleanly = true
        // Every step runs although one fails, and the failure that started it is what is thrown.
        def restoring(step: => Unit): Unit =
          try step
          catch
            case NonFatal(failure) =>
              restoredCleanly = false
              e.addSuppressed(failure)
        originals.foreach((p, bytes) => restoring(OwnerOnlyFiles.replace(p, bytes, keepPermissions = true)))
        created.foreach(p => restoring(Files.deleteIfExists(p)))
        if restoredCleanly then restoring(retrust())
        throw e
