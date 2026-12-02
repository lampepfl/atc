package atc.config

import atc.{Debug, TextFiles}
import atc.perms.{Policy, ScopeId}
import atc.platform.{OwnerOnlyFiles, PlatformPath}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.util.Using
import scala.util.control.NonFatal

/** Auto-discovers project engineering-convention files (`AGENTS.md`, `CLAUDE.md`)
  * within the current project under the active permission policy. Files are read
  * strictly subject to [[Policy]] (skipping unreadable, classified, foreign-owned,
  * or out-of-tree symlink targets) and bounded in size before being framed as
  * untrusted repository data in the system prompt. */
private[atc] object ProjectConventions:
  val FileNames: List[String] = List("AGENTS.md", "CLAUDE.md")
  val MaxTotalChars: Int = 16000
  private val MaxFileBytes: Int = 64 * 1024

  /** Discover and read readable, non-classified convention files from `projectRoot`
    * (when distinct from `cwd`) and `cwd`, returning `(displayLabel, content)` pairs. */
  def load(cwd: Path, policy: Policy): List[(String, String)] =
    val canonicalCwd = PlatformPath.canonical(cwd)
    val root = Config.projectRoot(cwd)
      .filterNot(r => Config.samePath(r.resolve(".atc").nn, Config.globalDir))
      .map(PlatformPath.canonical)
    val dirs = (root.toList :+ canonicalCwd).distinct
    val seen = mutable.ListBuffer[Path]()
    val result = List.newBuilder[(String, String)]
    var remaining = MaxTotalChars

    for
      dir <- dirs
      name <- FileNames
      if remaining > 0
    do
      val candidate = dir.resolve(name).nn
      if Files.exists(candidate) then
        try
          val canonical = PlatformPath.canonical(candidate)
          val alreadyLoaded = seen.exists(Config.samePath(_, canonical))
          val inTree = PlatformPath.within(canonical, dir)
          val owned = OwnerOnlyFiles.foreignOwner(candidate).isEmpty && OwnerOnlyFiles.foreignOwner(canonical).isEmpty
          val perm = policy.effective(ScopeId.Base, canonical)
          if !alreadyLoaded && inTree && owned && Files.isRegularFile(canonical) && perm.canRead && !perm.classified
          then
            val bytes = Using.resource(Files.newInputStream(canonical).nn)(_.readNBytes(MaxFileBytes + 1).nn)
            val truncatedByBytes = bytes.length > MaxFileBytes
            val raw =
              TextFiles.stripBom(String(if truncatedByBytes then bytes.take(MaxFileBytes) else bytes, UTF_8)).trim
            if raw.nonEmpty then
              seen += canonical
              val label =
                if Config.samePath(dir, canonicalCwd) then name
                else PlatformPath.portable(canonicalCwd.relativize(canonical).nn)
              val clipped =
                if raw.length <= remaining && !truncatedByBytes then raw
                else TextFiles.takeChars(raw, remaining) + "\n[truncated]"
              remaining = (remaining - raw.length).max(0)
              result += (label -> clipped)
        catch case NonFatal(e) => Debug.trace(e)
    result.result()
