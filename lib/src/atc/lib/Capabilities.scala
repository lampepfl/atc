package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 20
// @section Capabilities

@assumeSafe
trait Cap extends caps.Stateful, caps.ExclusiveCapability:
  // The pinned compiler charges every use of a stateful class without an update method as
  // read-only, even passing it to a full `T^` parameter; this member makes such uses count.
  private[atc] update def chargedInFull(): Unit = ()

// @api IOCap
// @short Capture root for machine effects (`given io`); derive nothing from it directly.
// @full Capture root for machine effects. It has no operations: use the `FileSystem`,
//   `Exec` and `Network` givens supplied by the current mode. Holding `io` cannot
//   create a capability that is not in scope.
// @code class IOCap extends Cap
@assumeSafe
class IOCap private[atc] () extends Cap

// @api UserIO
// @short Capability for output, `ask`, TODOs/notes, tab title, and `chat` (`given user: UserIO^` in every mode).
// @full Capability for `println`/`print`/`printf`, `ask`, TODO updates, and normal-model
//   `chat`. `given user: UserIO^` is available in every mode, so you can always
//   report results. Reading `todos` or `taskNotes` needs only its read-only view.
// @code class UserIO extends Cap
@assumeSafe
class UserIO private[atc] () extends Cap

// @api Access
// @short Path access level (`Write` includes `Read`).
// @code enum Access:
// @code   case Read, Write
@assumeSafe
enum Access:
  case Read, Write
@assumeSafe
object Access

// @api FileSystem
// @short File system capability (`FileSystem^` can write; bare `FileSystem` can only read).
// @full The file system, restricted to the configured (and session-granted) paths.
//   `requestFiles` hands a wider one to a block.
// @code abstract class FileSystem extends Cap
@assumeSafe
abstract class FileSystem private[atc] () extends Cap:
  // @api FileSystem.access
  // @short Handle for `path` (read-only when this `FileSystem` is).
  // @full A handle for `path` (absolute, or relative to the working directory). The
  //   handle is read-only exactly when this file system is.
  // @show
  def access(path: String): FileEntry^{this}
  // @end

// @api FileEntry
// @short Handle to a file or directory; `update def` operations require `FileSystem^`.
// @full A handle to a file or directory. Read operations work on any handle; the
//   `update def`s (`write`, `writeBytes`, `append`, `delete`, `mkdir` and
//   `writeClassified`) require one from a full `FileSystem^`, and a full
//   `FileSystem^` in scope.
// @code abstract class FileEntry extends Cap
@assumeSafe
abstract class FileEntry private[atc] () extends Cap:
  // @api FileEntry.path
  // @short Absolute, normalized path (`/` separators on Windows).
  // @full Absolute, normalized path. Windows separators are rendered as `/`; pass
  //   the returned value directly back to path-taking methods.
  // @show
  def path: String
  // @end

  // @api FileEntry.name
  // @show
  def name: String
  // @end

  // @api FileEntry.exists
  // @show
  def exists: Boolean
  // @end

  // @api FileEntry.isDirectory
  // @show
  def isDirectory: Boolean
  // @end

  // @api FileEntry.isClassified
  // @short Whether this file's content (or directory's listing) is classified.
  // @show
  def isClassified: Boolean
  // @end

  // @api FileEntry.size
  // @show
  def size: Long
  // @end

  // @api FileEntry.read
  // @show
  def read(): String
  // @end

  // @api FileEntry.readBytes
  // @show
  def readBytes(): Array[Byte]
  // @end

  // @api FileEntry.readLines
  // @show
  def readLines(): List[String]
  // @end

  // @api FileEntry.forEachLine
  // @short Stream lines with 1-based line numbers without loading the whole file.
  // @full Visit each line without loading the file into memory; `op` gets the line
  //   and its 1-based number.
  // @show
  def forEachLine(op: (String, Int) => Unit): Unit
  // @end

  // @api FileEntry.write
  // @modes local, full
  // @show
  update def write(content: String)(using FileSystem^): Unit
  // @end

  // @api FileEntry.writeBytes
  // @modes local, full
  // @show
  update def writeBytes(content: Array[Byte])(using FileSystem^): Unit
  // @end

  // @api FileEntry.append
  // @modes local, full
  // @show
  update def append(content: String)(using FileSystem^): Unit
  // @end

  // @api FileEntry.delete
  // @modes local, full
  // @short Delete this file, empty directory, or symlink (not its target).
  // @show
  update def delete()(using FileSystem^): Unit
  // @end

  // @api FileEntry.mkdir
  // @modes local, full
  // @short Create this directory, including missing parents.
  // @show
  update def mkdir()(using FileSystem^): Unit
  // @end

  // @api FileEntry.children
  // @short Immediate accessible children of an unclassified directory.
  // @full Immediate children of a (non-classified) directory; entries you cannot
  //   access are omitted. A symlink is listed under its own path and judged by
  //   what it reaches.
  // @show
  def children: List[FileEntry^{this}]
  // @end

  // @api FileEntry.walk
  // @short All descendants; classified and symlinked directories are listed but not entered.
  // @show
  def walk(): List[FileEntry^{this}]
  // @end

  // @api FileEntry.readClassified
  // @short Read any readable file as `Classified`.
  // @show
  def readClassified(): Classified[String]
  // @end

  // @api FileEntry.writeClassified
  // @modes local, full
  // @short Write classified content; target must be a classified path.
  // @show
  update def writeClassified(content: Classified[String])(using FileSystem^): Unit
  // @end

  // @api FileEntry.childrenClassified
  // @short Absolute paths of a classified directory's children (`/` separators on Windows).
  // @show
  def childrenClassified: Classified[List[String]]
  // @end

  // @api FileEntry.walkClassified
  // @short All descendant paths, including inside classified directories (`/` separators on Windows).
  // @show
  def walkClassified(): Classified[List[String]]
  // @end

// @api Exec
// @modes local, full
// @short Capability to run commands (`given ex`, no read-only view; commands also need `FileSystem^`).
// @full Capability to run commands (`given ex`), available in local and full modes.
//   It has no read-only view. `exec`, `execOutput` and `spawn` additionally
//   require `FileSystem^`.
// @code abstract class Exec extends caps.ExclusiveCapability
@assumeSafe
abstract class Exec private[atc] () extends caps.ExclusiveCapability

// @api Network
// @modes full
// @short Capability for HTTP requests (`given net`, full mode only, no read-only view).
// @code abstract class Network extends caps.ExclusiveCapability
@assumeSafe
abstract class Network private[atc] () extends caps.ExclusiveCapability
