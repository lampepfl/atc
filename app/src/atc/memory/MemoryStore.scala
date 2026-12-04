package atc.memory

import atc.{Debug, TextFiles}
import atc.lib.{MemoryKind, MemoryMeta, MemoryOptions, MemoryRecord}
import atc.perms.{MemoryKey, MemoryScope, Policy}
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest
import java.time.Instant
import java.time.temporal.ChronoUnit
import java.util.{HexFormat, Locale}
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

  private val lock = new AnyRef
  private val canonicalProject: Path = PlatformPath.canonical(projectRoot)
  private val projectId: String = hashHex(PlatformPath.portable(canonicalProject))

  val baseDir: Path = globalDir.toAbsolutePath.nn.normalize.nn.resolve("memory").nn
  val globalScopeDir: Path = baseDir.resolve("global").nn
  val projectScopeDir: Path = baseDir.resolve("projects").nn.resolve(projectId).nn

  private def scopeDir(scope: MemoryScope): Path = scope match
    case MemoryScope.Project => projectScopeDir
    case MemoryScope.Global => globalScopeDir

  private def partitionDir(scope: MemoryScope, classified: Boolean): Path =
    scopeDir(scope).resolve(if classified then "classified" else "plain").nn

  private def entryFile(normalizedKey: String, classified: Boolean): Path =
    partitionDir(MemoryKey.scopeOf(normalizedKey), classified).resolve(s"${hashHex(normalizedKey)}.json").nn

  /** True if an entry exists in either the classified or plain partition. */
  def exists(normalizedKey: String): Boolean = lock.synchronized:
    isReadableRegularFile(entryFile(normalizedKey, classified = true)) ||
    isReadableRegularFile(entryFile(normalizedKey, classified = false))

  /** True if `normalizedKey` is stored in the classified partition. */
  def isEntryClassified(normalizedKey: String): Boolean = lock.synchronized:
    isReadableRegularFile(entryFile(normalizedKey, classified = true))

  /** Read `normalizedKey`, checking the classified partition first so a classified entry
    * can never be shadowed by a plain file. */
  def get(normalizedKey: String): Option[StoredMemory] = lock.synchronized:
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
  ): StoredMemory = lock.synchronized:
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
    record

  /** Prepare the classified partition slot for `normalizedKey` BEFORE inspecting a `Classified`
    * computation. Validates public `options`, enforces scope capacity, deletes any prior plain
    * entry (irreversible promotion), and ensures a classified file exists on disk so neither
    * computation failure nor unencodable content can become an existence oracle. */
  def prepareClassifiedSlot(
    normalizedKey: String,
    options: MemoryOptions = MemoryOptions(),
    now: Instant = Instant.now().nn,
  ): ValidatedOptions = lock.synchronized:
    val validOpts = validateOptions(options)
    val classifiedPath = entryFile(normalizedKey, classified = true)
    val plainPath = entryFile(normalizedKey, classified = false)
    val hasClassified = isReadableRegularFile(classifiedPath)
    val hasPlain = isReadableRegularFile(plainPath)
    if !hasClassified && !hasPlain then checkScopeCapacity(MemoryKey.scopeOf(normalizedKey))
    if hasPlain then
      checkSafeEntryPath(plainPath)
      Files.deleteIfExists(plainPath)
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
    validOpts

  /** Commit validated classified `content` into the `classified/` partition. Must run inside
    * `ClassifiedImpl.attempt` after [[prepareClassifiedSlot]] so any validation or I/O error
    * stays confidential. Never derives `summary` from `content`. */
  def commitClassifiedContent(
    normalizedKey: String,
    content: String,
    validOpts: ValidatedOptions,
    now: Instant = Instant.now().nn,
  ): Unit = lock.synchronized:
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

  /** Delete any plain or classified entry stored at `normalizedKey`. */
  def delete(normalizedKey: String): Boolean = lock.synchronized:
    val plainPath = entryFile(normalizedKey, classified = false)
    val classifiedPath = entryFile(normalizedKey, classified = true)
    var removed = false
    for p <- List(classifiedPath, plainPath) do
      if Files.exists(p, LinkOption.NOFOLLOW_LINKS) then
        checkSafeEntryPath(p)
        if Files.deleteIfExists(p) then removed = true
    removed

  /** List stored memories in `scopeOpt` (or both scopes when `None`). When `includeClassified`
    * is false, entries stored in the `classified/` partition are omitted entirely (including
    * any plain file with a colliding key). */
  def list(scopeOpt: Option[MemoryScope] = None, includeClassified: Boolean = false): List[StoredMemory] =
    lock.synchronized:
      val scopes = scopeOpt.map(List(_)).getOrElse(List(MemoryScope.Project, MemoryScope.Global))
      val out = mutable.LinkedHashMap[String, StoredMemory]()
      scopes.foreach: scope =>
        val classifiedEntries = scanPartition(partitionDir(scope, classified = true), forceClassified = true)
        val classifiedKeys = classifiedEntries.map(_.key).toSet
        if includeClassified then
          classifiedEntries.foreach(e => out.update(e.key, e))
        val plainEntries = scanPartition(partitionDir(scope, classified = false), forceClassified = false)
        plainEntries.foreach: e =>
          if !classifiedKeys.contains(e.key) && (includeClassified || !e.classified) then out.update(e.key, e)
      out.values.toList.sortBy(_.key)

  /** All entries (plain and classified) for user-facing `/memory` commands. */
  def allForUser(scopeOpt: Option[MemoryScope] = None): List[StoredMemory] =
    list(scopeOpt, includeClassified = true)

  /** Delete every memory entry (plain and classified) in `scope` and return the number deleted. */
  def clearScope(scope: MemoryScope): Int = lock.synchronized:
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
    deleted

  /** Compact, bounded index of accessible, unclassified memories for the system prompt.
    * Uses `Policy.configMemoryPerm` (configured rules only, independent of session grants)
    * so the system prompt prefix stays cache-stable. Classified memories (whether stored in
    * the classified partition OR matched by a classified policy rule) are NEVER included. */
  def promptIndex(policy: Policy): List[MemoryMeta] =
    val accessible = list(scopeOpt = None, includeClassified = false).filter: entry =>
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
    val metaFile = projectScopeDir.resolve("meta.json").nn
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

  private def scanPartition(dir: Path, forceClassified: Boolean): List[StoredMemory] =
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) || OwnerOnlyFiles.foreignOwner(dir).nonEmpty then Nil
    else
      val files =
        try
          Using.resource(Files.list(dir).nn): stream =>
            stream.iterator().nn.asScala
              .filter(p => p.getFileName.toString.endsWith(".json"))
              .toList
              .sortBy(_.getFileName.toString)
        catch
          case NonFatal(e) =>
            Debug.trace(e)
            Nil
      files.flatMap(readEntry(_, forceClassified))

  private def isReadableRegularFile(path: Path): Boolean =
    !PlatformPath.isLink(path) &&
      Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) &&
      OwnerOnlyFiles.foreignOwner(path).isEmpty

  private def checkSafeEntryPath(path: Path): Unit =
    if PlatformPath.isLink(path) then
      throw SecurityException(s"Refusing to access symlinked memory file: ${PlatformPath.display(path)}")
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      if OwnerOnlyFiles.foreignOwner(path).nonEmpty then
        throw SecurityException(s"Refusing to access memory file owned by another user: ${PlatformPath.display(path)}")
      if !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then
        throw SecurityException(s"Refusing to access non-regular memory file: ${PlatformPath.display(path)}")

  private def readEntry(path: Path, forceClassified: Boolean): Option[StoredMemory] =
    if !isReadableRegularFile(path) then None
    else
      try
        val attrs = Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn
        if !attrs.isRegularFile || attrs.isSymbolicLink || attrs.isOther then None
        else
          val bytes = Using.resource(Files.newInputStream(path).nn)(_.readNBytes(MaxEntryBytes + 1).nn)
          if bytes.length > MaxEntryBytes then None
          else
            val decoded = decode(String(bytes, UTF_8), forceClassified)
            Some(decoded)
      catch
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
    val cleanSummary = options.summary.replaceAll("\\s+", " ").trim
    if cleanSummary.length > MaxSummaryChars then
      throw IllegalArgumentException(
        s"Memory summary exceeds $MaxSummaryChars characters (got ${cleanSummary.length})."
      )
    if options.tags.size > MaxTags then
      throw IllegalArgumentException(s"Too many memory tags (${options.tags.size}); at most $MaxTags are allowed.")
    val cleanTags = options.tags.map: raw =>
      if raw.exists(c => c.isControl || c == '\u0000') then
        throw IllegalArgumentException("Memory tags must not contain control characters.")
      val normalized = raw.trim.toLowerCase(Locale.ROOT)
      if !TagRe.matches(normalized) then
        throw IllegalArgumentException(
          s"Invalid memory tag '$raw': use 1-32 lowercase letters, digits, '.', '_' or '-', starting with a letter or digit."
        )
      normalized
    .distinct
    ValidatedOptions(options.kind, cleanSummary, cleanTags)

  def validatePlainContent(content: String): String =
    if content.contains('\u0000') then
      throw IllegalArgumentException("Memory content must not contain NUL characters.")
    val normalized = normalizeLineEndings(content)
    val bytes = TextFiles.strictUtf8(normalized)
    if bytes.length > MaxContentBytes then
      throw IllegalArgumentException(
        s"Memory content exceeds the ${MaxContentBytes / 1024} KiB limit (${bytes.length} bytes)."
      )
    normalized

  def validateClassifiedContent(content: String): String =
    if content.contains('\u0000') then
      throw IllegalArgumentException("Classified memory content contains NUL characters.")
    val normalized = normalizeLineEndings(content)
    val bytes = TextFiles.strictUtf8(normalized)
    if bytes.length > MaxContentBytes then
      throw IllegalArgumentException(
        s"Classified memory content exceeds the ${MaxContentBytes / 1024} KiB limit."
      )
    normalized

  private def normalizeLineEndings(text: String): String =
    TextFiles.stripBom(text).replace("\r\n", "\n").replace('\r', '\n')

  private[memory] def deriveSummary(content: String): String =
    val first = content.linesIterator
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(_.dropWhile(_ == '#').trim)
      .find(_.nonEmpty)
      .getOrElse("")
    val oneLine = first.replaceAll("\\s+", " ").trim
    if oneLine.length <= MaxAutoSummaryChars then oneLine
    else TextFiles.takeChars(oneLine, MaxAutoSummaryChars - 1).trim + "…"

  /** Search `records` by case-insensitive whitespace-separated keywords across key, kind,
    * summary, tags, and content. Empty/blank query returns all `records` sorted by key. */
  def search(query: String, records: List[StoredMemory]): List[StoredMemory] =
    val normalized = query.trim.toLowerCase(Locale.ROOT)
    if normalized.isEmpty then records.sortBy(_.key)
    else
      val terms = normalized.split("\\s+").toList.filter(_.nonEmpty)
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
    checkJsonDepth(text, MaxJsonDepth)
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

  private def checkJsonDepth(text: String, maxDepth: Int): Unit =
    var depth = 0
    var inString = false
    var escaped = false
    var i = 0
    while i < text.length do
      val c = text.charAt(i)
      if inString then
        if escaped then escaped = false
        else if c == '\\' then escaped = true
        else if c == '"' then inString = false
      else
        c match
          case '"' => inString = true
          case '{' | '[' =>
            depth += 1
            if depth > maxDepth then throw IllegalArgumentException("Memory entry JSON is too deeply nested")
          case '}' | ']' => depth = (depth - 1).max(0)
          case _ => ()
      i += 1
