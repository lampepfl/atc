package atc.memory

import atc.{Debug, TextFiles}
import atc.concurrent.Locks.withLock
import atc.lib.{MemoryKind, MemoryMeta, MemoryOptions, MemoryRecord}
import atc.perms.{MemoryKey, MemoryScope, Policy}
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, NoSuchFileException, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest
import java.time.Instant
import java.time.temporal.ChronoUnit
import java.util.{HexFormat, Locale}
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** One stored persistent memory record loaded from disk. */
final case class StoredMemory(
  key: String,
  content: String,
  kind: MemoryKind,
  summary: String,
  tags: List[String],
  classified: Boolean,
  updatedAt: String,
):
  def scope: MemoryScope = MemoryKey.scopeOf(key)
  def toRecord: MemoryRecord = MemoryRecord(key, content, kind, summary, tags, classified, updatedAt)
  def toMeta: MemoryMeta = MemoryMeta(key, kind, summary, tags, classified, updatedAt)

/** User-private, owner-only persistent memory store partitioned into `plain/` and `classified/`
  * directories beneath `<globalDir>/memory/`.
  *
  * Layout:
  * {{{
  *   <globalDir>/memory/
  *     global/{plain,classified}/<sha256(key)>.json
  *     projects/<sha256(projectRoot)>/meta.json
  *     projects/<sha256(projectRoot)>/{plain,classified}/<sha256(key)>.json
  * }}}
  *
  * Keeping project memories under `~/.atc/memory/projects/<hash>/` ensures classified memories
  * are never committed to a repository and untrusted cloned repositories cannot plant poisoned
  * memory entries. Files are written atomically with owner-only POSIX permissions (`0600`). */
final class MemoryStore(val globalDir: Path, projectRoot: Path):
  import MemoryStore.*

  private val lock = ReentrantLock()
  private val rev = AtomicLong(0L)
  private var cachedPlainEntries: Option[(PlainSignature, List[StoredMemory])] = None
  private var cachedPromptIndex: Option[PromptIndexCache] = None
  private val canonicalProject: Path = PlatformPath.canonical(projectRoot)
  private val projectId: String = hashHex(PlatformPath.portable(canonicalProject))

  val baseDir: Path = globalDir.toAbsolutePath.nn.normalize.nn / "memory"
  val globalScopeDir: Path = baseDir / "global"
  val projectScopeDir: Path = baseDir / "projects" / projectId

  private def scopeDir(scope: MemoryScope): Path = scope match
    case MemoryScope.Project => projectScopeDir
    case MemoryScope.Global => globalScopeDir

  private def partitionDir(scope: MemoryScope, classified: Boolean): Path =
    scopeDir(scope) / (if classified then "classified" else "plain")

  private def entryFile(normalizedKey: String, classified: Boolean): Path =
    partitionDir(MemoryKey.scopeOf(normalizedKey), classified) / s"${hashHex(normalizedKey)}.json"

  private def bumpRevision(): Unit =
    rev.incrementAndGet()
    cachedPlainEntries = None
    cachedPromptIndex = None

  /** True if an entry exists in either the classified or plain partition. */
  def exists(normalizedKey: String): Boolean = lock.withLock:
    isReadableRegularFile(entryFile(normalizedKey, classified = true)) ||
    isReadableRegularFile(entryFile(normalizedKey, classified = false))

  /** True if `normalizedKey` is stored in the classified partition. */
  def isEntryClassified(normalizedKey: String): Boolean = lock.withLock:
    isReadableRegularFile(entryFile(normalizedKey, classified = true))

  /** Read `normalizedKey`, checking the classified partition first so a classified entry
    * can never be shadowed by a plain file. */
  def get(normalizedKey: String): Option[StoredMemory] = lock.withLock:
    readEntry(entryFile(normalizedKey, classified = true), forceClassified = true)
      .filter(_.key == normalizedKey)
      .orElse(
        readEntry(entryFile(normalizedKey, classified = false), forceClassified = false)
          .filter(_.key == normalizedKey)
      )

  /** Store or update an unclassified memory in the `plain/` partition. Refuses keys that
    * already live in the `classified/` partition. */
  def putPlain(
    normalizedKey: String,
    content: String,
    options: MemoryOptions = MemoryOptions(),
    now: Instant = Instant.now().nn,
  ): StoredMemory = lock.withLock:
    val validOpts = validateOptions(options)
    val cleanContent = validatePlainContent(content)
    val classifiedPath = entryFile(normalizedKey, classified = true)
    if isReadableRegularFile(classifiedPath) then
      throw SecurityException(
        s"Access denied: memory '$normalizedKey' is classified; plain 'remember' cannot overwrite it. Use rememberClassified or forget first."
      )
    val plainPath = entryFile(normalizedKey, classified = false)
    val isNew = !isReadableRegularFile(plainPath)
    if isNew then checkScopeCapacity(MemoryKey.scopeOf(normalizedKey))
    val summary =
      if validOpts.summary.nonEmpty then validOpts.summary
      else deriveSummary(cleanContent)
    val record = StoredMemory(
      key = normalizedKey,
      content = cleanContent,
      kind = validOpts.kind,
      summary = summary,
      tags = validOpts.tags,
      classified = false,
      updatedAt = formatTimestamp(now),
    )
    writeEntry(plainPath, record)
    bumpRevision()
    record

  /** Prepare the classified partition slot for `normalizedKey` BEFORE inspecting a `Classified`
    * computation. Validates public `options`, enforces scope capacity, deletes any prior plain
    * entry (irreversible promotion), and ensures a classified file exists on disk so neither
    * computation failure nor unencodable content can become an existence oracle. */
  def prepareClassifiedSlot(
    normalizedKey: String,
    options: MemoryOptions = MemoryOptions(),
    now: Instant = Instant.now().nn,
  ): ValidatedOptions = lock.withLock:
    val validOpts = validateOptions(options)
    val classifiedPath = entryFile(normalizedKey, classified = true)
    val plainPath = entryFile(normalizedKey, classified = false)
    val hasClassified = isReadableRegularFile(classifiedPath)
    val hasPlain = isReadableRegularFile(plainPath)
    if !hasClassified && !hasPlain then checkScopeCapacity(MemoryKey.scopeOf(normalizedKey))
    if hasPlain then
      checkSafeEntryPath(plainPath)
      Files.deleteIfExists(plainPath)
      bumpRevision()
    if !hasClassified then
      val placeholder = StoredMemory(
        key = normalizedKey,
        content = "",
        kind = validOpts.kind,
        summary = validOpts.summary,
        tags = validOpts.tags,
        classified = true,
        updatedAt = formatTimestamp(now),
      )
      writeEntry(classifiedPath, placeholder)
      bumpRevision()
    validOpts

  /** Commit validated classified `content` into the `classified/` partition. Must run inside
    * `ClassifiedImpl.attempt` after [[prepareClassifiedSlot]] so any validation or I/O error
    * stays confidential. Never derives `summary` from `content`. */
  def commitClassifiedContent(
    normalizedKey: String,
    content: String,
    validOpts: ValidatedOptions,
    now: Instant = Instant.now().nn,
  ): Unit = lock.withLock:
    val cleanContent = validateClassifiedContent(content)
    val record = StoredMemory(
      key = normalizedKey,
      content = cleanContent,
      kind = validOpts.kind,
      summary = validOpts.summary,
      tags = validOpts.tags,
      classified = true,
      updatedAt = formatTimestamp(now),
    )
    writeEntry(entryFile(normalizedKey, classified = true), record)
    bumpRevision()

  /** Delete any plain or classified entry stored at `normalizedKey`. */
  def delete(normalizedKey: String): Boolean = lock.withLock:
    val plainPath = entryFile(normalizedKey, classified = false)
    val classifiedPath = entryFile(normalizedKey, classified = true)
    var removed = false
    for p <- List(classifiedPath, plainPath) do
      if Files.exists(p, LinkOption.NOFOLLOW_LINKS) then
        checkSafeEntryPath(p)
        if Files.deleteIfExists(p) then removed = true
    if removed then bumpRevision()
    removed

  /** List stored memories in `scopeOpt` (or both scopes when `None`). When `includeClassified`
    * is false, entries stored in the `classified/` partition are omitted entirely without reading
    * or parsing classified files (including any plain file with a colliding filename). */
  def list(scopeOpt: Option[MemoryScope] = None, includeClassified: Boolean = false): List[StoredMemory] =
    lock.withLock:
      val scopes = scopeOpt.map(List(_)).getOrElse(List(MemoryScope.Project, MemoryScope.Global))
      val out = mutable.LinkedHashMap[String, StoredMemory]()
      scopes.foreach: scope =>
        val classifiedDir = partitionDir(scope, classified = true)
        val plainDir = partitionDir(scope, classified = false)
        if includeClassified then
          val classifiedEntries = scanPartition(classifiedDir, forceClassified = true)
          val classifiedKeys = classifiedEntries.map(_.key).toSet
          classifiedEntries.foreach(e => out.update(e.key, e))
          scanPartition(plainDir, forceClassified = false).foreach: e =>
            if !classifiedKeys.contains(e.key) then out.update(e.key, e)
        else
          val classifiedNames = listJsonFileNames(classifiedDir)
          scanPartition(plainDir, forceClassified = false, skipFileNames = classifiedNames).foreach: e =>
            if !e.classified then out.update(e.key, e)
      out.values.toList.sortBy(_.key)

  /** All entries (plain and classified) for user-facing `/memory` commands. */
  def allForUser(scopeOpt: Option[MemoryScope] = None): List[StoredMemory] =
    list(scopeOpt, includeClassified = true)

  /** Delete every memory entry (plain and classified) in `scope` and return the number deleted. */
  def clearScope(scope: MemoryScope): Int = lock.withLock:
    var deleted = 0
    for classified <- List(false, true) do
      val dir = partitionDir(scope, classified)
      if Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && OwnerOnlyFiles.foreignOwner(dir).isEmpty then
        try
          val files = Using.resource(Files.list(dir).nn)(_.iterator().nn.asScala.toList)
          files.foreach: f =>
            if f.getFileName.toString.endsWith(".json") && !PlatformPath.isLink(f) &&
              Files.isRegularFile(f, LinkOption.NOFOLLOW_LINKS) && OwnerOnlyFiles.foreignOwner(f).isEmpty
            then
              if Files.deleteIfExists(f) then deleted += 1
        catch case NonFatal(e) => Debug.trace(e)
    if deleted > 0 then bumpRevision()
    deleted

  /** Compact, bounded index of accessible, unclassified memories for the system prompt.
    * Uses `Policy.configMemoryPerm` (configured rules only, independent of session grants)
    * so the system prompt prefix stays cache-stable. Classified memories (whether stored in
    * the classified partition OR matched by a classified policy rule) are NEVER included. */
  def promptIndex(policy: Policy): List[MemoryMeta] = lock.withLock:
    val sig = plainSignature()
    cachedPromptIndex match
      case Some(cached) if (cached.policy eq policy) && cached.signature == sig => cached.index
      case _ =>
        val entries = plainEntriesFor(sig)
        val index = computePromptIndex(entries, policy)
        cachedPromptIndex = Some(PromptIndexCache(sig, policy, index))
        index

  private def plainEntriesFor(sig: PlainSignature): List[StoredMemory] =
    cachedPlainEntries match
      case Some((cachedSig, cachedEntries)) if cachedSig == sig => cachedEntries
      case _ =>
        val out = mutable.LinkedHashMap[String, StoredMemory]()
        def loadScope(scope: MemoryScope, stamps: List[FileStamp]): Unit =
          val dir = partitionDir(scope, classified = false)
          stamps.foreach: stamp =>
            readEntry(dir / stamp.name, forceClassified = false).foreach: e =>
              if !e.classified then out.update(e.key, e)
        loadScope(MemoryScope.Project, sig.projectPlain)
        loadScope(MemoryScope.Global, sig.globalPlain)
        val fresh = out.values.toList.sortBy(_.key)
        cachedPlainEntries = Some((sig, fresh))
        fresh

  private def plainSignature(): PlainSignature =
    val projClassified = listJsonFileNames(partitionDir(MemoryScope.Project, classified = true))
    val globalClassified = listJsonFileNames(partitionDir(MemoryScope.Global, classified = true))
    val projPlain = statPlainPartition(partitionDir(MemoryScope.Project, classified = false), projClassified)
    val globalPlain = statPlainPartition(partitionDir(MemoryScope.Global, classified = false), globalClassified)
    PlainSignature(rev.get(), projClassified, globalClassified, projPlain, globalPlain)

  private def statPlainPartition(dir: Path, skipFileNames: Set[String]): List[FileStamp] =
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) || OwnerOnlyFiles.foreignOwner(dir).nonEmpty then Nil
    else
      try
        Using.resource(Files.list(dir).nn): stream =>
          stream.iterator().nn.asScala
            .flatMap: p =>
              val name = p.getFileName.toString
              if !name.endsWith(".json") || skipFileNames.contains(name) then None
              else
                try
                  val attrs = Files.readAttributes(p, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
                  if !attrs.isRegularFile || attrs.isSymbolicLink || attrs.isOther then None
                  else
                    Some(
                      FileStamp(
                        name,
                        attrs.size(),
                        attrs.lastModifiedTime().nn.to(TimeUnit.NANOSECONDS),
                        Option(attrs.fileKey(): AnyRef | Null),
                      )
                    )
                catch case NonFatal(_) => None
            .toList
            .sortBy(_.name)
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          Nil

  private def computePromptIndex(entries: List[StoredMemory], policy: Policy): List[MemoryMeta] =
    val accessible = entries.filter: entry =>
      val perm = policy.configMemoryPerm(entry.key)
      perm.canRead && !perm.classified
    val ordered = accessible.sortBy(e => (if e.scope == MemoryScope.Project then 0 else 1, e.updatedAt, e.key))(
      using Ordering.Tuple3(using Ordering.Int, Ordering.String.reverse, Ordering.String)
    )
    val kept = List.newBuilder[MemoryMeta]
    var chars = 0
    var count = 0
    ordered.foreach: entry =>
      if count < MaxPromptEntries then
        val meta = entry.toMeta
        val lineCost = meta.key.length + meta.summary.length + meta.tags.map(_.length + 2).sum + 32
        if count == 0 || chars + lineCost <= MaxPromptChars then
          kept += meta
          chars += lineCost
          count += 1
    kept.result()

  private def checkScopeCapacity(scope: MemoryScope): Unit =
    val existingCount = countJsonFiles(partitionDir(scope, classified = false)) +
      countJsonFiles(partitionDir(scope, classified = true))
    if existingCount >= MaxEntriesPerScope then
      throw IllegalStateException(
        s"Memory scope '${scope.label}' reached the limit of $MaxEntriesPerScope entries; forget unused memories first."
      )

  private def countJsonFiles(dir: Path): Int =
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) then 0
    else
      try
        Using.resource(Files.list(dir).nn): stream =>
          stream.iterator().nn.asScala.count(p => p.getFileName.toString.endsWith(".json"))
      catch case NonFatal(_) => 0

  private def writeEntry(target: Path, record: StoredMemory): Unit =
    val dir = target.getParent.nn
    OwnerOnlyFiles.createDirectories(dir)
    if record.scope == MemoryScope.Project then ensureProjectMeta()
    checkSafeEntryPath(target)
    val bytes = TextFiles.strictUtf8(encode(record))
    if bytes.length > MaxEntryBytes then
      throw IllegalArgumentException(s"Encoded memory entry exceeds ${MaxEntryBytes / 1024} KiB limit.")
    OwnerOnlyFiles.replace(target, bytes, keepPermissions = false)

  private def ensureProjectMeta(): Unit =
    val metaFile = projectScopeDir / "meta.json"
    if !Files.exists(metaFile, LinkOption.NOFOLLOW_LINKS) then
      try
        OwnerOnlyFiles.createDirectories(projectScopeDir)
        val obj = ujson.Obj("projectRoot" -> PlatformPath.portable(canonicalProject))
        OwnerOnlyFiles.replace(
          metaFile,
          TextFiles.strictUtf8(ujson.write(obj, indent = 2) + "\n"),
          keepPermissions = false
        )
      catch case NonFatal(e) => Debug.trace(e)

  private def listJsonFileNames(dir: Path): Set[String] =
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) || OwnerOnlyFiles.foreignOwner(dir).nonEmpty then Set.empty
    else
      try
        Using.resource(Files.list(dir).nn): stream =>
          stream.iterator().nn.asScala
            .map(_.getFileName.toString)
            .filter(_.endsWith(".json"))
            .toSet
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          Set.empty

  private def scanPartition(
    dir: Path,
    forceClassified: Boolean,
    skipFileNames: Set[String] = Set.empty,
  ): List[StoredMemory] =
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) || OwnerOnlyFiles.foreignOwner(dir).nonEmpty then Nil
    else
      val files =
        try
          Using.resource(Files.list(dir).nn): stream =>
            stream.iterator().nn.asScala
              .filter: p =>
                val name = p.getFileName.toString
                name.endsWith(".json") && !skipFileNames.contains(name)
              .toList
              .sortBy(_.getFileName.toString)
        catch
          case NonFatal(e) =>
            Debug.trace(e)
            Nil
      files.flatMap(readEntry(_, forceClassified))

  private def isReadableRegularFile(path: Path): Boolean =
    try
      val attrs = Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
      attrs.isRegularFile && !attrs.isSymbolicLink && !attrs.isOther && OwnerOnlyFiles.foreignOwner(path).isEmpty
    catch case NonFatal(_) => false

  private def checkSafeEntryPath(path: Path): Unit =
    if PlatformPath.isLink(path) then
      throw SecurityException(s"Refusing to access symlinked memory file: ${PlatformPath.display(path)}")
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      if OwnerOnlyFiles.foreignOwner(path).nonEmpty then
        throw SecurityException(s"Refusing to access memory file owned by another user: ${PlatformPath.display(path)}")
      if !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then
        throw SecurityException(s"Refusing to access non-regular memory file: ${PlatformPath.display(path)}")

  private def readEntry(path: Path, forceClassified: Boolean): Option[StoredMemory] =
    try
      val attrs = Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
      if !attrs.isRegularFile || attrs.isSymbolicLink || attrs.isOther ||
        OwnerOnlyFiles.foreignOwner(path).nonEmpty
      then None
      else
        val bytes = Using.resource(Files.newInputStream(path).nn)(_.readNBytes(MaxEntryBytes + 1).nn)
        if bytes.length > MaxEntryBytes then None
        else Some(decode(String(bytes, UTF_8), forceClassified))
    catch
      case _: NoSuchFileException => None
      case NonFatal(e) =>
        Debug.trace(e)
        None

object MemoryStore:
  val MaxContentBytes: Int = 32 * 1024
  val MaxEntryBytes: Int = 64 * 1024
  val MaxEntriesPerScope: Int = 500
  val MaxSummaryChars: Int = 200
  val MaxAutoSummaryChars: Int = 120
  val MaxTags: Int = 16
  val MaxPromptEntries: Int = 40
  val MaxPromptChars: Int = 4000
  private val MaxJsonDepth: Int = 16
  private val TagRe = "^[a-z0-9][a-z0-9._-]{0,31}$".r

  private final case class FileStamp(name: String, size: Long, mtimeNanos: Long, fileKey: Option[AnyRef])
  private final case class PlainSignature(
    revision: Long,
    projectClassified: Set[String],
    globalClassified: Set[String],
    projectPlain: List[FileStamp],
    globalPlain: List[FileStamp],
  )
  private final case class PromptIndexCache(signature: PlainSignature, policy: Policy, index: List[MemoryMeta])

  final case class ValidatedOptions(kind: MemoryKind, summary: String, tags: List[String])

  def hashHex(text: String): String =
    val digest = MessageDigest.getInstance("SHA-256").nn.digest(text.getBytes(UTF_8))
    HexFormat.of().nn.formatHex(digest).nn

  def formatTimestamp(instant: Instant): String =
    instant.truncatedTo(ChronoUnit.SECONDS).nn.toString

  def parseKind(raw: String): MemoryKind =
    raw.trim.toLowerCase(Locale.ROOT) match
      case "fact" => MemoryKind.Fact
      case "preference" | "pref" => MemoryKind.Preference
      case "decision" => MemoryKind.Decision
      case "procedure" | "proc" => MemoryKind.Procedure
      case "reference" | "ref" => MemoryKind.Reference
      case "note" => MemoryKind.Note
      case other =>
        throw IllegalArgumentException(
          s"Unknown memory kind '$other' (expected fact|preference|decision|procedure|reference|note)."
        )

  def kindLabel(kind: MemoryKind): String = kind.toString.toLowerCase(Locale.ROOT)

  def validateOptions(options: MemoryOptions): ValidatedOptions =
    if options.summary.contains('\u0000') then
      throw IllegalArgumentException("Memory summary must not contain NUL characters.")
    val cleanSummary = TextFiles.collapseWhitespace(options.summary)
    if cleanSummary.length > MaxSummaryChars then
      throw IllegalArgumentException(
        s"Memory summary exceeds $MaxSummaryChars characters (got ${cleanSummary.length})."
      )
    if options.tags.size > MaxTags then
      throw IllegalArgumentException(s"Too many memory tags (${options.tags.size}); at most $MaxTags are allowed.")
    val cleanTags = options.tags.map: raw =>
      if raw.exists(_.isControl) then
        throw IllegalArgumentException("Memory tags must not contain control characters.")
      val normalized = raw.trim.toLowerCase(Locale.ROOT)
      if !TagRe.matches(normalized) then
        throw IllegalArgumentException(
          s"Invalid memory tag '$raw': use 1-32 lowercase letters, digits, '.', '_' or '-', starting with a letter or digit."
        )
      normalized
    .distinct
    ValidatedOptions(options.kind, cleanSummary, cleanTags)

  def validatePlainContent(content: String): String = validateContent(content, classified = false)

  def validateClassifiedContent(content: String): String = validateContent(content, classified = true)

  private def validateContent(content: String, classified: Boolean): String =
    if content.contains('\u0000') then
      val msg =
        if classified then "Classified memory content contains NUL characters."
        else "Memory content must not contain NUL characters."
      throw IllegalArgumentException(msg)
    val normalized = TextFiles.normalizeLf(TextFiles.stripBom(content))
    val bytes = TextFiles.strictUtf8(normalized)
    if bytes.length > MaxContentBytes then
      val msg =
        if classified then s"Classified memory content exceeds the ${MaxContentBytes / 1024} KiB limit."
        else s"Memory content exceeds the ${MaxContentBytes / 1024} KiB limit (${bytes.length} bytes)."
      throw IllegalArgumentException(msg)
    normalized

  private[memory] def deriveSummary(content: String): String =
    val first = content.linesIterator
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(_.dropWhile(_ == '#').trim)
      .find(_.nonEmpty)
      .getOrElse("")
    TextFiles.truncateEllipsis(TextFiles.collapseWhitespace(first), MaxAutoSummaryChars)

  /** Search `records` by case-insensitive whitespace-separated keywords across key, kind,
    * summary, tags, and content. Empty/blank query returns all `records` sorted by key. */
  def search(query: String, records: List[StoredMemory]): List[StoredMemory] =
    val normalized = TextFiles.collapseWhitespace(query).toLowerCase(Locale.ROOT)
    if normalized.isEmpty then records.sortBy(_.key)
    else
      val terms = normalized.split(' ').toList
      records
        .flatMap: rec =>
          val keyLower = rec.key.toLowerCase(Locale.ROOT)
          val kindLower = kindLabel(rec.kind)
          val summaryLower = rec.summary.toLowerCase(Locale.ROOT)
          val tagsLower = rec.tags.map(_.toLowerCase(Locale.ROOT))
          val contentLower = rec.content.toLowerCase(Locale.ROOT)
          val matchesAll = terms.forall: t =>
            keyLower.contains(t) || kindLower.contains(t) || summaryLower.contains(t) ||
              tagsLower.exists(_.contains(t)) || contentLower.contains(t)
          if !matchesAll then None
          else
            val rank =
              if keyLower == normalized then 0
              else if terms.forall(keyLower.contains) then 1
              else if terms.forall(t =>
                  keyLower.contains(t) || kindLower.contains(t) || summaryLower.contains(t) ||
                    tagsLower.exists(_.contains(t))
                )
              then 2
              else 3
            Some((rank, rec.key, rec))
        .sortBy((rank, key, _) => (rank, key))
        .map(_._3)

  private[memory] def encode(record: StoredMemory): String =
    val obj = ujson.Obj(
      "version" -> 1,
      "key" -> record.key,
      "kind" -> kindLabel(record.kind),
      "summary" -> record.summary,
      "tags" -> ujson.Arr.from(record.tags),
      "classified" -> record.classified,
      "updatedAt" -> record.updatedAt,
      "content" -> record.content,
    )
    ujson.write(obj, indent = 2) + "\n"

  private[memory] def decode(text: String, forceClassified: Boolean): StoredMemory =
    TextFiles.checkJsonDepth(text, MaxJsonDepth, "Memory entry JSON")
    val data = ujson.read(text)
    if data("version").num != 1 then throw IllegalArgumentException("Unsupported memory entry version")
    val key = MemoryKey.normalizeKey(data("key").str)
    val kind = data.obj.get("kind").flatMap(_.strOpt).map(parseKind).getOrElse(MemoryKind.Note)
    val summary = data.obj.get("summary").flatMap(_.strOpt).getOrElse("")
    val tags = data.obj.get("tags").flatMap(_.arrOpt).fold(Nil)(_.toList.flatMap(_.strOpt))
    val updatedAt = data.obj.get("updatedAt").flatMap(_.strOpt).getOrElse("")
    val content = data("content").str
    val storedClassified = data.obj.get("classified").flatMap(_.boolOpt).getOrElse(false)
    StoredMemory(
      key = key,
      content = content,
      kind = kind,
      summary = summary,
      tags = tags,
      // Entries in the classified partition are ALWAYS classified regardless of JSON field tampering.
      classified = forceClassified || storedClassified,
      updatedAt = updatedAt,
    )
