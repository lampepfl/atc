package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 45
// @section Persistent memory

// @api MemoryKind
// @short Semantic kind for categorizing a stored memory.
// @code enum MemoryKind:
// @code   case Fact, Preference, Decision, Procedure, Reference, Note
@assumeSafe
enum MemoryKind:
  case Fact, Preference, Decision, Procedure, Reference, Note
@assumeSafe
object MemoryKind

// @api MemoryOptions
// @short Optional metadata for `remember` / `rememberClassified` (`kind`, one-line `summary`, and `tags`).
// @full Optional metadata for `remember` and `rememberClassified`: semantic `kind`
//   (default `Note`), a one-line `summary` (max 200 chars; for plain memories, derived
//   from the first content line if omitted; never derived from secret content for
//   classified memories), and up to 16 lowercase `tags`.
// @code case class MemoryOptions(kind: MemoryKind = MemoryKind.Note, summary: String = "", tags: List[String] = Nil)
@assumeSafe
case class MemoryOptions(kind: MemoryKind = MemoryKind.Note, summary: String = "", tags: List[String] = Nil)
@assumeSafe
object MemoryOptions

// @api MemoryMeta
// @short Memory index entry without full content (`key`, `kind`, `summary`, `tags`, `classified`, `updatedAt`).
// @code case class MemoryMeta(key: String, kind: MemoryKind, summary: String, tags: List[String], classified: Boolean, updatedAt: String)
@assumeSafe
case class MemoryMeta(key: String, kind: MemoryKind, summary: String, tags: List[String],
                      classified: Boolean, updatedAt: String)
@assumeSafe
object MemoryMeta

// @api MemoryRecord
// @short Stored memory entry including `content` and metadata.
// @code case class MemoryRecord(key: String, content: String, kind: MemoryKind = MemoryKind.Note, summary: String = "", tags: List[String] = Nil, classified: Boolean = false, updatedAt: String = "")
@assumeSafe
case class MemoryRecord(key: String, content: String, kind: MemoryKind = MemoryKind.Note,
                        summary: String = "", tags: List[String] = Nil,
                        classified: Boolean = false, updatedAt: String = "")
@assumeSafe
object MemoryRecord

@assumeSafe
trait MemoryApi:
  // @api requestMemory
  // @short Ask the user for `access` to memory `namespace` (`project`, `global`, or subpath); lends a wider `Memory` matching your `mem`'s view to `op`.
  // @full Ask the user for `access` (`Read` unless given) to memory `namespace` (`"project"`,
  //   `"global"`, or a sub-namespace such as `"global/prefs"`); inside `op` a wider `Memory`
  //   is in scope. It inherits the view of your `mem`: full with a full one, read-only with a
  //   read-only one, so read requests work in every mode (`Write` requires a full `Memory^` to
  //   use). It cannot escape the block. Throws `SecurityException` if denied or locked.
  // @code def requestMemory[T, C^](namespace: String, access: Access = Access.Read, reason: String = "")(using UserIO^, Memory^{C})(op: (Memory^{any.rd, C}) ?=> T): T
  def requestMemory[T, C^](namespace: String)(using UserIO^, Memory^{C})
                          (op: (Memory^{any.rd, C}) ?=> T): T
  def requestMemory[T, C^](namespace: String, access: Access)(using UserIO^, Memory^{C})
                          (op: (Memory^{any.rd, C}) ?=> T): T
  def requestMemory[T, C^](namespace: String, reason: String)(using UserIO^, Memory^{C})
                          (op: (Memory^{any.rd, C}) ?=> T): T
  def requestMemory[T, C^](namespace: String, access: Access, reason: String)(using UserIO^, Memory^{C})
                          (op: (Memory^{any.rd, C}) ?=> T): T

  // @api memoryEntry
  // @short Handle for memory `key` (`project/...` or `global/...`); read-only when `mem` is.
  // @show
  def memoryEntry(key: String)(using mem: Memory): MemoryEntry^{mem}
  // @end

  // @api memoryExists
  // @short Whether a memory entry exists at `key` (requires read access; works on classified keys).
  // @show
  def memoryExists(key: String)(using Memory): Boolean
  // @end

  // @api isMemoryClassified
  // @short Whether `key` is classified by policy or currently stored as classified (requires read access).
  // @show
  def isMemoryClassified(key: String)(using Memory): Boolean
  // @end

  // @api recall
  // @short Read an unclassified memory by `key` (`None` if absent; refuses classified keys).
  // @full Read an unclassified memory by canonical `key` (`project/...` or `global/...`).
  //   Returns `None` when no memory is stored at `key`. Throws `SecurityException` if
  //   read access is denied or if `key` is classified (use `recallClassified` instead).
  // @show
  def recall(key: String)(using Memory): Option[MemoryRecord]
  // @end

  // @api listMemories
  // @short List readable unclassified memories (optionally under `prefix`, e.g. `"project"` or `"global/prefs"`).
  // @full List metadata of readable, unclassified memories sorted by key. Omit `prefix` (or
  //   pass `""`) to list across all accessible scopes; pass `"project"`, `"global"`, or a
  //   sub-namespace to narrow the listing. Classified memories are skipped (and listing a
  //   policy-classified `prefix` directly throws; use `listClassifiedMemories` instead).
  // @code def listMemories(prefix: String = "")(using Memory): List[MemoryMeta]
  def listMemories()(using Memory): List[MemoryMeta]
  def listMemories(prefix: String)(using Memory): List[MemoryMeta]

  // @api searchMemory
  // @short Search readable unclassified memories by case-insensitive keywords across key, summary, tags, kind, and content.
  // @full Search readable, unclassified memories by whitespace-separated case-insensitive
  //   keywords across key, summary, tags, kind, and content (empty query returns all
  //   matching entries). Classified memories are skipped; use `searchClassifiedMemory` to
  //   search classified entries.
  // @code def searchMemory(query: String, prefix: String = "")(using Memory): List[MemoryRecord]
  def searchMemory(query: String)(using Memory): List[MemoryRecord]
  def searchMemory(query: String, prefix: String)(using Memory): List[MemoryRecord]

  // @api recallClassified
  // @short Read any readable memory (plain or classified) as `Classified[Option[MemoryRecord]]`.
  // @full Read any readable memory (plain or classified) as `Classified[Option[MemoryRecord]]`.
  //   Usable inside `Classified.map` and `classified` because reading requires only a read-only
  //   `Memory`. Permission or validation failures stay inside the returned `Classified`.
  // @show
  def recallClassified(key: String)(using Memory): Classified[Option[MemoryRecord]]
  // @end

  // @api listClassifiedMemories
  // @short List all readable memories (including classified ones) as `Classified[List[MemoryMeta]]`.
  // @code def listClassifiedMemories(prefix: String = "")(using Memory): Classified[List[MemoryMeta]]
  def listClassifiedMemories()(using Memory): Classified[List[MemoryMeta]]
  def listClassifiedMemories(prefix: String)(using Memory): Classified[List[MemoryMeta]]

  // @api searchClassifiedMemory
  // @short Search all readable memories (including classified ones); results stay `Classified`.
  // @full Search all readable memories (plain and classified) by case-insensitive keywords
  //   across key, summary, tags, kind, and content. Both plain and `Classified[String]`
  //   queries are supported; all matches and failures stay inside `Classified`.
  // @code def searchClassifiedMemory(query: String, prefix: String = "")(using Memory): Classified[List[MemoryRecord]]
  // @code def searchClassifiedMemory(query: Classified[String], prefix: String = "")(using Memory): Classified[List[MemoryRecord]]
  def searchClassifiedMemory(query: String)(using Memory): Classified[List[MemoryRecord]]
  def searchClassifiedMemory(query: String, prefix: String)(using Memory): Classified[List[MemoryRecord]]
  def searchClassifiedMemory(query: Classified[String])(using Memory): Classified[List[MemoryRecord]]
  def searchClassifiedMemory(query: Classified[String], prefix: String)(using Memory): Classified[List[MemoryRecord]]

  // @section Writing persistent memory
  // @modes local, full

  // @api remember
  // @short Save or update an unclassified memory at `key` (`project/...` or `global/...`; refuses classified keys).
  // @full Save or update an unclassified persistent memory at `key` (`project/...` or
  //   `global/...`), stored privately under `~/.atc/memory/`. Refuses keys that are
  //   classified by policy or currently hold a classified entry (use `rememberClassified`).
  //   Never store secrets in plain memories; use `rememberClassified` instead.
  // @code def remember(key: String, content: String, options: MemoryOptions = MemoryOptions())(using Memory^): Unit
  def remember(key: String, content: String)(using Memory^): Unit
  def remember(key: String, content: String, options: MemoryOptions)(using Memory^): Unit

  // @api rememberClassified
  // @short Save or update a classified memory at `key` (stored in the classified partition; failure-blind for the agent).
  // @full Save or update a classified memory at `key` (`project/...` or `global/...`).
  //   Stored permanently in the classified partition so it can never be read plain, listed
  //   in `listMemories`, searched by `searchMemory`, or injected into the system prompt.
  //   Key, permissions, and `options` are validated and the classified slot is reserved
  //   before inspecting `content`, so computation or storage failures never leak a bit to
  //   the agent (errors are shown only to the user). Never pass secrets inside `options`.
  // @code def rememberClassified(key: String, content: Classified[String], options: MemoryOptions = MemoryOptions())(using Memory^): Unit
  def rememberClassified(key: String, content: Classified[String])(using Memory^): Unit
  def rememberClassified(key: String, content: Classified[String], options: MemoryOptions)(using Memory^): Unit

  // @api forget
  // @short Delete a memory entry at `key` (returns `true` if one existed; works on plain and classified entries with write access).
  // @show
  def forget(key: String)(using Memory^): Boolean
  // @end
