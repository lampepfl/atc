package atc.platform

import atc.concurrent.Locks.withLock
import atc.platform.PlatformPath./

import java.io.IOException
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.{
  AtomicMoveNotSupportedException,
  FileAlreadyExistsException,
  FileSystems,
  Files,
  LinkOption,
  NoSuchFileException,
}
import java.nio.file.{OpenOption, Path, StandardCopyOption}
import java.nio.file.StandardOpenOption.{CREATE, CREATE_NEW, WRITE}
import java.nio.file.attribute.{PosixFileAttributeView, PosixFilePermissions, UserPrincipal}
import java.util.UUID
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Files that can hold secrets: API keys, tokens, prompts, and saved sessions. A file created
  * by these methods is readable and writable by its owner only on POSIX filesystems, and uses
  * the filesystem's default access elsewhere. */
private[atc] object OwnerOnlyFiles:
  private val OwnerOnly = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))
  private val OwnerOnlyDir = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------"))
  private val jvmLocks = ConcurrentHashMap[Path, ReentrantLock]()

  /** Serialize updates across threads and processes. Lock a stable sibling because an
    * atomic replacement changes the target file while the update is in progress. */
  def withFileLock[A](target: Path)(body: => A): A =
    val path = target.toAbsolutePath.nn.resolveSibling(s"${target.getFileName}.lock").nn
    Option(path.getParent).foreach(createDirectories)
    val lock = jvmLocks.computeIfAbsent(PlatformPath.canonical(path), _ => ReentrantLock()).nn
    lock.withLock:
      Using.resource(open(path, CREATE, WRITE)): channel =>
        Using.resource(channel.lock().nn)(_ => body)

  /** Create `dir` (and any missing parents) as owner-only (`0700`) where POSIX permissions apply. */
  def createDirectories(dir: Path): Unit =
    try Files.createDirectories(dir, OwnerOnlyDir)
    catch case _: UnsupportedOperationException => Files.createDirectories(dir)
    ()

  /** The owner of `path` itself (without following links), when it is neither the user running
    * ATC nor a system administrator. Also returns `None` when the owner cannot be determined,
    * so filesystems that record no owner do not treat every file as foreign. */
  def foreignOwner(path: Path): Option[String] =
    try
      val owner = Files.getOwner(path, LinkOption.NOFOLLOW_LINKS).nn
      val name = owner.getName.nn
      Option.when(currentUser.exists(_ != owner) && !isAdministrator(name))(name)
    catch case _: IOException | _: UnsupportedOperationException => None

  private lazy val currentUser: Option[UserPrincipal] =
    try
      val lookup = FileSystems.getDefault.nn.getUserPrincipalLookupService.nn
      Option(System.getProperty("user.name")).filter(_.nonEmpty).flatMap(u => Option(lookup.lookupPrincipalByName(u)))
    catch case NonFatal(_) => None

  /** Administrative principals as the JDK names them on English Windows; localized Windows
    * installations may use different group names. TrustedInstaller owns the system drive root. */
  private val WindowsAdministrators =
    Set("BUILTIN\\Administrators", "NT AUTHORITY\\SYSTEM", "NT SERVICE\\TrustedInstaller")

  private def isAdministrator(name: String): Boolean =
    if Platform.isWindows then WindowsAdministrators.exists(_.equalsIgnoreCase(name))
    else name == "root"

  /** Open `path` with `options`; a newly created file is owner-only where POSIX permissions apply. */
  def open(path: Path, options: OpenOption*): FileChannel =
    val set = options.toSet.asJava
    try FileChannel.open(path, set, OwnerOnly).nn
    catch case _: UnsupportedOperationException => FileChannel.open(path, set).nn

  /** Create `path` holding `content`; throws `FileAlreadyExistsException` when it exists. */
  def create(path: Path, content: Array[Byte]): Unit =
    Using.resource(open(path, CREATE_NEW, WRITE)): channel =>
      val buffer = ByteBuffer.wrap(content).nn
      while buffer.hasRemaining do channel.write(buffer)

  /** Replace `target` with `content` through a temporary file beside it, moved into place
    * atomically where the filesystem allows. The new file is owner-only, or with
    * `keepPermissions` preserves `target`'s POSIX permissions. A failure leaves `target`
    * untouched and removes the temporary file. */
  def replace(target: Path, content: Array[Byte], keepPermissions: Boolean): Unit =
    val normalized = target.toAbsolutePath.nn.normalize.nn
    val dir = Option(normalized.getParent).getOrElse(
      throw IOException(s"Cannot replace a path without a parent directory: $target")
    )
    val fileName = Option(normalized.getFileName).getOrElse(
      throw IOException(s"Cannot replace a path without a file name: $target")
    )
    if keepPermissions then Files.createDirectories(dir) else createDirectories(dir)
    val temp = dir / s".$fileName.${UUID.randomUUID()}.tmp"
    var moved = false
    try
      create(temp, content)
      if keepPermissions then
        try Files.setPosixFilePermissions(temp, Files.getPosixFilePermissions(normalized))
        catch case _: UnsupportedOperationException | _: NoSuchFileException => ()
      try Files.move(temp, normalized, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      catch
        case _: AtomicMoveNotSupportedException =>
          Files.move(temp, normalized, StandardCopyOption.REPLACE_EXISTING)
      moved = true
    finally
      if !moved then
        try Files.deleteIfExists(temp)
        catch case _: IOException => ()

  /** Prepare the prompt-history file without following a final symlink and
    * make it owner-only on POSIX systems: user prompts can contain secrets.
    * Returning a path under the resolved parent also prevents a parent symlink
    * from being swapped after this check. */
  def secureHistoryFile(path: Path): Path =
    val absolute = path.toAbsolutePath.nn.normalize.nn
    val parent = Option(absolute.getParent).getOrElse(
      throw IllegalArgumentException(s"history path has no parent: $path")
    )
    Files.createDirectories(parent)
    val resolved = parent.toRealPath().nn / absolute.getFileName.nn
    if Files.isSymbolicLink(resolved) then
      throw IllegalArgumentException(s"refusing a symbolic link as the history file: $path")
    if !Files.exists(resolved, LinkOption.NOFOLLOW_LINKS) then
      try create(resolved, Array.emptyByteArray)
      catch case _: FileAlreadyExistsException => () // a concurrent ATC created it; validate below
    if !Files.isRegularFile(resolved, LinkOption.NOFOLLOW_LINKS) then
      throw IllegalArgumentException(s"history path is not a regular file: $path")
    val posix = Files.getFileAttributeView(
      resolved,
      classOf[PosixFileAttributeView],
      LinkOption.NOFOLLOW_LINKS,
    )
    if posix != null then posix.setPermissions(PosixFilePermissions.fromString("rw-------"))
    resolved
