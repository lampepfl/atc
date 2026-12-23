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
//   `Memory`, `Exec` and `Network` givens supplied by the current mode. Holding `io` cannot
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
abstract class FileSystem private[atc] () extends Cap

// @api Memory
// @short Persistent memory capability (`Memory^` can write/forget; bare `Memory` can only read/search).
// @full User-private persistent memory, restricted to configured and session-granted namespaces
//   (`project/...` and `global/...`). `requestMemory` hands a wider one to a block.
// @code abstract class Memory extends Cap
@assumeSafe
abstract class Memory private[atc] () extends Cap:
  // @api Memory.entry
  // @short Handle for memory `key` (`project/...` or `global/...`; read-only when this `Memory` is).
  // @full A handle for memory `key` (`project/...` or `global/...`). Read operations work on
  //   any handle; the `update def`s (`write`, `writeClassified`, and `delete`) require one
  //   from a full `Memory^`, and a full `Memory^` in scope.
  // @show
  def entry(key: String): MemoryEntry^{this}
  // @end

// @api MemoryEntry
// @short Handle to one memory entry; `update def` operations require `Memory^`.
// @full A handle to one memory entry (`project/...` or `global/...`). Read operations work
//   on any handle; `write`, `writeClassified`, and `delete` are `update def`s requiring a
//   handle from a full `Memory^` and a full `Memory^` in scope.
// @code abstract class MemoryEntry extends Cap
@assumeSafe
abstract class MemoryEntry private[atc] () extends Cap:
  // @api MemoryEntry.key
  // @short Canonical lowercase memory key (`project/...` or `global/...`).
  // @show
  def key: String
  // @end

  // @api MemoryEntry.exists
  // @show
  def exists: Boolean
  // @end

  // @api MemoryEntry.isClassified
  // @short Whether this memory key is classified by policy or stored as classified.
  // @show
  def isClassified: Boolean
  // @end

  // @api MemoryEntry.read
  // @short Read this unclassified memory (`None` if absent; throws if classified).
  // @show
  def read(): Option[MemoryRecord]
  // @end

  // @api MemoryEntry.readClassified
  // @short Read this memory (plain or classified) as `Classified[Option[MemoryRecord]]`.
  // @show
  def readClassified(): Classified[Option[MemoryRecord]]
  // @end

  // @api MemoryEntry.write
  // @modes local, full
  // @short Write or update this unclassified memory (refuses classified keys).
  // @code update def write(content: String, options: MemoryOptions = MemoryOptions())(using Memory^): Unit
  update def write(content: String)(using Memory^): Unit
  update def write(content: String, options: MemoryOptions)(using Memory^): Unit

  // @api MemoryEntry.writeClassified
  // @modes local, full
  // @short Write or update this memory as classified (failure-blind; stored in the classified partition).
  // @code update def writeClassified(content: Classified[String], options: MemoryOptions = MemoryOptions())(using Memory^): Unit
  update def writeClassified(content: Classified[String])(using Memory^): Unit
  update def writeClassified(content: Classified[String], options: MemoryOptions)(using Memory^): Unit

  // @api MemoryEntry.delete
  // @modes local, full
  // @short Delete this memory entry (`true` if one existed).
  // @show
  update def delete()(using Memory^): Boolean
  // @end

// @api Exec
// @short Command capability. Use execReadOnly with a read-only file system.
// @full Every mode supplies `ex`. Writing commands also require a full `FileSystem^`.
//   Only `withNetwork` can give a command network access.
// @code abstract class Exec extends caps.ExclusiveCapability
@assumeSafe
abstract class Exec private[atc] () extends caps.ExclusiveCapability

// @api Network
// @modes full
// @short Capability for HTTP requests (`given net`, full mode only, no read-only view).
// @code abstract class Network extends caps.ExclusiveCapability
@assumeSafe
abstract class Network private[atc] () extends caps.ExclusiveCapability
