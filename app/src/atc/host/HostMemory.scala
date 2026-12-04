package atc.host

import atc.ScalaSource
import atc.lib.*
import atc.memory.{MemoryStore, StoredMemory}
import atc.perms.{MemoryKey, MemoryScope, Perm, ScopeId}

import scala.util.{Failure, Success, Try}

/** Host-mediated persistent memory operations supplied by [[Host]].
  *
  * Every operation checks the originating [[Memory]] capability's permission scope, the
  * active sandbox mode, and configured/granted [[atc.perms.MemoryRule]]s. Classified
  * memories stay inside [[Classified]] values and cannot be read plain, listed plain,
  * searched plain, or overwritten by plain writes; `rememberClassified` is strictly
  * failure-blind so computation or storage errors never leak a bit to the agent. */
private[host] trait HostMemory:
  self: Host =>

  // ── Scoped permission widening ────────────────────────────────────

  def requestMemory[T, C <: caps.CapSet](namespace: String)(using UserIO, Memory)(op: Memory ?=> T): T =
    requestMemory(namespace, Access.Read, "")(op)

  def requestMemory[T, C <: caps.CapSet](namespace: String, access: Access)(using
    UserIO,
    Memory
  )(
    op: Memory ?=> T
  ): T =
    requestMemory(namespace, access, "")(op)

  def requestMemory[T, C <: caps.CapSet](namespace: String, reason: String)(using
    UserIO,
    Memory
  )(
    op: Memory ?=> T
  ): T =
    requestMemory(namespace, Access.Read, reason)(op)

  def requestMemory[T, C <: caps.CapSet](namespace: String, access: Access, reason: String)(using
    user: UserIO,
    parent: Memory,
  )(op: Memory ?=> T): T =
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: classified computations cannot request memory permissions.")
    val requestedAccess = access match
      case Access.Read => atc.perms.Access.Read
      case Access.Write => atc.perms.Access.Write
    inScope(policy.requestMemory(scopeOf(parent), namespace, requestedAccess, reason)): id =>
      op(using MemoryImpl(id, this))

  // ── Handles and metadata ──────────────────────────────────────────

  def memoryEntry(key: String)(using mem: Memory): MemoryEntry = mem.entry(key)

  def memoryExists(key: String)(using mem: Memory): Boolean =
    checkMemoryExists(scopeOf(mem), MemoryKey.normalizeKey(key))

  def isMemoryClassified(key: String)(using mem: Memory): Boolean =
    checkMemoryClassified(scopeOf(mem), MemoryKey.normalizeKey(key))

  // ── Plain reading, listing, and searching ─────────────────────────

  def recall(key: String)(using mem: Memory): Option[MemoryRecord] =
    readPlainMemory(scopeOf(mem), MemoryKey.normalizeKey(key))

  def listMemories()(using mem: Memory): List[MemoryMeta] =
    listMemories("")

  def listMemories(prefix: String)(using mem: Memory): List[MemoryMeta] =
    readablePlainEntries(scopeOf(mem), prefix, "listMemories", "listClassifiedMemories").map(_.toMeta)

  def searchMemory(query: String)(using mem: Memory): List[MemoryRecord] =
    searchMemory(query, "")

  def searchMemory(query: String, prefix: String)(using mem: Memory): List[MemoryRecord] =
    val entries = readablePlainEntries(scopeOf(mem), prefix, "searchMemory", "searchClassifiedMemory")
    MemoryStore.search(query, entries).map(_.toRecord)

  // ── Classified reading, listing, and searching ────────────────────

  def recallClassified(key: String)(using mem: Memory): Classified[Option[MemoryRecord]] =
    // Keep normalization, policy checks, and storage lookup inside ClassifiedImpl.attempt
    // so secret-derived keys cannot leak a bit through exceptions.
    ClassifiedImpl(ClassifiedImpl.attempt:
      val normalized = MemoryKey.normalizeKey(key)
      val scope = scopeOf(mem)
      val perm = requireMemoryRead(scope, normalized, "recallClassified")
      memoryStore.get(normalized).map(entry => entry.copy(classified = entry.classified || perm.classified).toRecord))

  def listClassifiedMemories()(using mem: Memory): Classified[List[MemoryMeta]] =
    listClassifiedMemories("")

  def listClassifiedMemories(prefix: String)(using mem: Memory): Classified[List[MemoryMeta]] =
    ClassifiedImpl(ClassifiedImpl.attempt:
      readableAllEntries(scopeOf(mem), prefix, "listClassifiedMemories").map(_.toMeta))

  def searchClassifiedMemory(query: String)(using mem: Memory): Classified[List[MemoryRecord]] =
    searchClassifiedMemory(query, "")

  def searchClassifiedMemory(query: String, prefix: String)(using mem: Memory): Classified[List[MemoryRecord]] =
    ClassifiedImpl(ClassifiedImpl.attempt:
      val entries = readableAllEntries(scopeOf(mem), prefix, "searchClassifiedMemory")
      MemoryStore.search(query, entries).map(_.toRecord))

  def searchClassifiedMemory(query: Classified[String])(using mem: Memory): Classified[List[MemoryRecord]] =
    searchClassifiedMemory(query, "")

  def searchClassifiedMemory(query: Classified[String], prefix: String)(using
    mem: Memory
  ): Classified[List[MemoryRecord]] =
    // Read-only `mem` allows chaining inside `flatMap`; failed `query` stays failed without touching disk.
    query.flatMap(q => searchClassifiedMemory(q, prefix))

  // ── Writing and deleting (full Memory^ required) ──────────────────

  def remember(key: String, content: String)(using mem: Memory): Unit =
    remember(key, content, MemoryOptions())

  def remember(key: String, content: String, options: MemoryOptions)(using mem: Memory): Unit =
    writePlainMemory(scopeOf(mem), MemoryKey.normalizeKey(key), content, options)

  def rememberClassified(key: String, content: Classified[String])(using mem: Memory): Unit =
    rememberClassified(key, content, MemoryOptions())

  def rememberClassified(key: String, content: Classified[String], options: MemoryOptions)(using
    mem: Memory
  ): Unit =
    writeClassifiedMemory(scopeOf(mem), MemoryKey.normalizeKey(key), ClassifiedImpl.unwrap(content), options)

  def forget(key: String)(using mem: Memory): Boolean =
    deleteMemory(scopeOf(mem), MemoryKey.normalizeKey(key))

  // ── Internal host primitives shared with MemoryEntryImpl ──────────

  private[host] def checkMemoryExists(scope: ScopeId, normalizedKey: String): Boolean =
    requireMemoryRead(scope, normalizedKey, "memoryExists")
    memoryStore.exists(normalizedKey)

  private[host] def checkMemoryClassified(scope: ScopeId, normalizedKey: String): Boolean =
    val perm = requireMemoryRead(scope, normalizedKey, "isMemoryClassified")
    perm.classified || memoryStore.isEntryClassified(normalizedKey)

  private[host] def readPlainMemory(scope: ScopeId, normalizedKey: String): Option[MemoryRecord] =
    val perm = requireMemoryRead(scope, normalizedKey, "recall")
    if perm.classified then
      throw SecurityException(
        s"Access denied: memory '$normalizedKey' is classified; 'recall' would reveal its content. Use recallClassified instead."
      )
    memoryStore.get(normalizedKey).map: entry =>
      if entry.classified then
        throw SecurityException(
          s"Access denied: memory '$normalizedKey' is classified; 'recall' would reveal its content. Use recallClassified instead."
        )
      entry.toRecord

  private[host] def readClassifiedMemory(scope: ScopeId, normalizedKey: String): Classified[Option[MemoryRecord]] =
    ClassifiedImpl(ClassifiedImpl.attempt:
      val perm = requireMemoryRead(scope, normalizedKey, "recallClassified")
      memoryStore.get(normalizedKey).map(entry =>
        entry.copy(classified = entry.classified || perm.classified).toRecord
      ))

  private[host] def writePlainMemory(
    scope: ScopeId,
    normalizedKey: String,
    content: String,
    options: MemoryOptions,
  ): Unit =
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: classified computations cannot write memory.")
    val perm = requireMemoryWrite(scope, normalizedKey, "remember")
    if perm.classified || memoryStore.isEntryClassified(normalizedKey) then
      throw SecurityException(
        s"Access denied: memory '$normalizedKey' is classified; plain 'remember' is not allowed. Use rememberClassified instead."
      )
    memoryStore.putPlain(normalizedKey, content, options)
    ()

  private[host] def writeClassifiedMemory(
    scope: ScopeId,
    normalizedKey: String,
    content: Try[String],
    options: MemoryOptions,
  ): Unit =
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: classified computations cannot write memory.")
    // Check permissions, validate public options, and reserve the classified slot BEFORE
    // inspecting `content` so neither a failed computation nor oversized/unencodable text
    // can leak a bit through exceptions or `memoryExists`/`isMemoryClassified`.
    requireMemoryWrite(scope, normalizedKey, "rememberClassified")
    val validOpts = memoryStore.prepareClassifiedSlot(normalizedKey, options)
    content match
      case Success(value) =>
        if ClassifiedImpl.attempt(memoryStore.commitClassifiedContent(normalizedKey, value, validOpts)).isFailure then
          classifiedSinkFailed(s"writing memory '$normalizedKey'")
      case Failure(_) =>
        classifiedSinkFailed(s"writing memory '$normalizedKey'")

  private[host] def deleteMemory(scope: ScopeId, normalizedKey: String): Boolean =
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: classified computations cannot delete memory.")
    requireMemoryWrite(scope, normalizedKey, "forget")
    memoryStore.delete(normalizedKey)

  private def readablePlainEntries(
    scope: ScopeId,
    rawPrefix: String,
    operation: String,
    classifiedAlternative: String,
  ): List[StoredMemory] =
    val prefix = MemoryKey.normalizePrefix(rawPrefix)
    val scopeOpt =
      if prefix.isEmpty then
        requireAnyMemoryRead(scope, operation)
        None
      else
        val perm = requireMemoryRead(scope, prefix, operation)
        if perm.classified then
          throw SecurityException(
            s"Access denied: memory namespace '$prefix' is classified; '$operation' would reveal its entries. Use $classifiedAlternative instead."
          )
        Some(MemoryKey.scopeOf(prefix))
    memoryStore.list(scopeOpt, includeClassified = false).filter: entry =>
      (prefix.isEmpty || MemoryKey.within(entry.key, prefix)) && {
        val perm = policy.effectiveMemory(scope, entry.key)
        perm.canRead && !perm.classified
      }

  private def readableAllEntries(scope: ScopeId, rawPrefix: String, operation: String): List[StoredMemory] =
    val prefix = MemoryKey.normalizePrefix(rawPrefix)
    val scopeOpt =
      if prefix.isEmpty then
        requireAnyMemoryRead(scope, operation)
        None
      else
        requireMemoryRead(scope, prefix, operation)
        Some(MemoryKey.scopeOf(prefix))
    memoryStore.list(scopeOpt, includeClassified = true).flatMap: entry =>
      if prefix.nonEmpty && !MemoryKey.within(entry.key, prefix) then None
      else
        val perm = policy.effectiveMemory(scope, entry.key)
        Option.when(perm.canRead)(entry.copy(classified = entry.classified || perm.classified))

  private def memoryDenied(target: String, operation: String, permission: Perm, hint: String): SecurityException =
    val guidance =
      if permission.locked then
        "The memory rule is locked. Permission requests cannot widen access; the user must change the configuration."
      else hint
    SecurityException(
      s"Access denied: $operation memory '$target' is not permitted (current permission: ${permission.describe}). $guidance"
    )

  private def requireMemoryRead(scope: ScopeId, keyOrNs: String, operation: String): Perm =
    requireMemoryAccess(scope, keyOrNs, operation, write = false)

  private def requireMemoryWrite(scope: ScopeId, keyOrNs: String, operation: String): Perm =
    requireMemoryAccess(scope, keyOrNs, operation, write = true)

  private def requireMemoryAccess(scope: ScopeId, keyOrNs: String, operation: String, write: Boolean): Perm =
    val permission = policy.effectiveMemory(scope, keyOrNs)
    if !(if write then permission.canWrite else permission.canRead) then
      val access = if write then "Access.Write" else "Access.Read"
      val shown = ScalaSource.stringLiteral(keyOrNs)
      throw memoryDenied(
        keyOrNs,
        operation,
        permission,
        s"Use requestMemory($shown, $access, reason) { ... } to ask the user.",
      )
    permission

  private def requireAnyMemoryRead(scope: ScopeId, operation: String): Unit =
    if !policy.hasAnyMemoryRead(scope) then
      throw SecurityException(
        s"Access denied: $operation is not permitted (no memory read rules are active). " +
          """Use requestMemory("project", Access.Read, reason) { ... } or requestMemory("global", Access.Read, reason) { ... } to ask the user."""
      )
