package atc.perms

import atc.TextFiles
import atc.platform.{Interruptible, Platform, PlatformPath}
import atc.platform.PlatformPath./

import java.io.IOException
import java.nio.file.{Files, LinkOption, Path}
import scala.annotation.tailrec
import scala.collection.concurrent.TrieMap
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal
import scala.util.matching.Regex

/** Whether a path is hidden from directory listings because git ignores it (config
  * `respectGitignore`). This is visibility, not permission: an ignored path is left out of
  * `ls`/`walk`/`find`/`grepRecursive`, but reading or writing it by name still works if the policy
  * allows it. */
trait GitIgnore:
  /** True if `p` (absolute) is ignored. */
  def ignores(p: Path): Boolean

  /** True if `p` (absolute) is ignored, reusing an already-known directory flag to avoid an extra stat. */
  def ignores(p: Path, isDirectory: Boolean): Boolean = ignores(p)

object GitIgnore:
  /** Ignores nothing (`"respectGitignore": false`). */
  val Disabled: GitIgnore = _ => false

  /** Reads the `.gitignore` files of the repository containing `cwd` (nested
    * ones included, deeper files taking precedence), and always ignores `.git`.
    * Files are read on first use and then cached for the session. Their rules
    * decide which names a listing shows, so a `.gitignore` is read only when the
    * base scope may read its canonical target and the target is not classified. The root is
    * canonical, like the listed paths it is compared with. */
  def apply(cwd: Path, policy: Policy): GitIgnore = Rules(repoRoot(PlatformPath.canonical(cwd)), policy)

  /** The nearest ancestor of `dir` holding a `.git` entry, or `dir` itself if there is none. A
    * `.gitignore` above the working directory still applies. */
  private def repoRoot(dir: Path): Path =
    PlatformPath.ancestors(dir).find(d => Files.exists(d / ".git")).getOrElse(dir)

  /** Snapshot of per-directory `.gitignore` caches tied to one `policy.sessionFileGrants` list.
    * Swapping this bundle atomically on grant changes guarantees concurrent readers never poison
    * a newly reset cache with stale refusals or results. */
  private final class CacheState(val grants: List[(Path, Access)]):
    /** The rules of each directory whose `.gitignore` was read or is absent. */
    val cache = TrieMap[Path, List[Rule]]()
    /** Directories whose `.gitignore` the policy refused under `grants`. */
    val refused = TrieMap[Path, Unit]()
    /** Whether each directory seen as a parent is ignored; a listing asks for all its entries. */
    val ignoredDirs = TrieMap[Path, Boolean]()

  private final class Rules(root: Path, policy: Policy) extends GitIgnore:
    private val stateLock = Object()
    @volatile private var state: CacheState = CacheState(policy.sessionFileGrants)

    private def currentState(): CacheState =
      val current = policy.sessionFileGrants
      val existing = state
      if current eq existing.grants then existing
      else
        stateLock.synchronized:
          val again = state
          if current eq again.grants then again
          else
            val fresh = CacheState(current)
            state = fresh
            fresh

    private def rulesOf(st: CacheState, dir: Path): List[Rule] = st.cache.get(dir) match
      case Some(rules) => rules
      case None if st.refused.contains(dir) => Nil
      case None =>
        load(dir) match
          case Some(rules) => st.cache.getOrElseUpdate(dir, rules)
          case None =>
            st.refused.put(dir, ())
            Nil

    /** The rules of `dir`'s `.gitignore`, or `None` when the policy refuses it. The
      * canonical target is judged and read, so a symlinked `.gitignore` is never
      * followed to a file that fails the check. */
    private def load(dir: Path): Option[List[Rule]] =
      val own = dir / ".gitignore"
      // A symlink that cannot be resolved (such as a link loop) remains a symlink here and yields no rules.
      val file =
        try PlatformPath.canonical(own)
        catch case _: IOException => own
      if !Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) then Some(Nil)
      else
        val permission = policy.effective(ScopeId.Base, file)
        if !permission.canRead || permission.classified then None
        else
          try
            val rawLines = Files.readAllLines(file).nn.asScala.toList
            val lines = rawLines match
              case first :: rest => TextFiles.stripBom(first) :: rest
              case Nil => Nil
            Some(lines.flatMap: line =>
              // A malformed pattern, such as an unbalanced character class,
              // disables its own line and not the file, as git does.
              try Rule.parse(line)
              catch case NonFatal(_) => None)
          catch case NonFatal(_) => Some(Nil) // unreadable or not text: no rules from it

    /** Component by component, as git decides it: a path is ignored as soon as
      * one of its ancestors is, so a negation inside an ignored directory does
      * not bring it back. For one component, the deepest `.gitignore` that
      * matches wins, and within a file the last matching rule wins. */
    def ignores(p: Path): Boolean =
      ignores(p, Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS))

    override def ignores(p: Path, isDirectory: Boolean): Boolean =
      ignores(currentState(), p, isDirectory)

    private def ignores(st: CacheState, p: Path, isDir: Boolean): Boolean =
      if !PlatformPath.within(p, root) || p.getNameCount == root.getNameCount then false
      else
        val parent = p.getParent.nn
        (parent.getNameCount > root.getNameCount &&
          st.ignoredDirs.getOrElseUpdate(parent, ignores(st, parent, isDir = true))) ||
        lastNameIgnored(st, p, isDir)

    /** Whether the rules ignore the last component of `p`, its ancestors aside. */
    private def lastNameIgnored(st: CacheState, p: Path, isDir: Boolean): Boolean =
      val rel = p.subpath(root.getNameCount, p.getNameCount).nn
      val n = rel.getNameCount
      if Platform.samePathName(rel.getName(n - 1).nn.toString, ".git") then true
      else
        var ignored = false
        var dir = root
        var j = 0
        while j < n do
          val rules = rulesOf(st, dir)
          if rules.nonEmpty then
            val name = PlatformPath.portable(rel.subpath(j, n).nn)
            for r <- rules if r.matches(name, isDir) do ignored = !r.negated
          if j + 1 < n then dir = dir / rel.getName(j).nn
          j += 1
        ignored

  /** One `.gitignore` line, compiled against paths relative to its own directory. */
  private[atc] final class Rule(val negated: Boolean, dirOnly: Boolean, regex: Regex):
    def matches(rel: String, isDir: Boolean): Boolean = (isDir || !dirOnly) && regex.matches(Interruptible(rel))

  private[atc] object Rule:
    /** `None` for blank lines and comments. */
    def parse(line: String): Option[Rule] =
      val text = trimTrailing(line)
      if text.isEmpty || text.startsWith("#") then None
      else
        val negated = text.startsWith("!")
        val body = if negated then text.drop(1) else text
        val dirOnly = body.endsWith("/")
        val pattern = body.stripSuffix("/")
        if pattern.isEmpty then None
        else
          // A `/` anywhere but at the end anchors the pattern to this directory;
          // otherwise it matches a path component at any depth below it.
          val core = pattern.stripPrefix("/")
          val anchored = pattern.startsWith("/") || core.contains('/')
          val prefix = if anchored then "" else "(?:.*/)?"
          val flags = if Platform.caseInsensitivePaths then "(?ius)" else "(?s)"
          Some(Rule(negated, dirOnly, Regex(flags + prefix + toRegex(core))))

    /** Trailing spaces are not part of the pattern unless preceded by an odd number of backslashes. */
    private def trimTrailing(line: String): String =
      var end = line.length
      while end > 0 && line.charAt(end - 1) == ' ' && !hasOddTrailingBackslashes(line, end - 1) do end -= 1
      line.substring(0, end).nn

    private def hasOddTrailingBackslashes(s: String, before: Int): Boolean =
      var count = 0
      var i = before - 1
      while i >= 0 && s.charAt(i) == '\\' do
        count += 1
        i -= 1
      (count & 1) == 1

    /** Git glob to regex over a `/`-separated relative path: `*`, `?` and a `[…]` class stop at a
      * separator, `**` crosses them. Unlike [[atc.platform.PathGlob]] it follows git: a run of two
      * or more stars acts as `**` when it is a whole name and as one `*` otherwise, `\` escapes a
      * character, an unclosed `[` is literal and braces have no meaning. */
    private def toRegex(glob: String): String =
      val out = StringBuilder()
      var i = 0
      while i < glob.length do
        glob.charAt(i) match
          case '*' =>
            var end = i + 1
            while end < glob.length && glob.charAt(end) == '*' do end += 1
            val wholeName = end - i >= 2 && (i == 0 || glob.charAt(i - 1) == '/')
            if wholeName && end < glob.length && glob.charAt(end) == '/' then
              out ++= "(?:.*/)?" // `**/` matches zero or more directories
              i = end + 1
            else if wholeName && end == glob.length then
              out ++= ".*" // a trailing `/**` matches everything inside
              i = end
            else
              out ++= "[^/]*"
              i = end
          case '?' =>
            out ++= "[^/]"
            i += 1
          case '[' =>
            val end = findClassEnd(glob, i + 1)
            if end < 0 then
              out ++= "\\["
              i += 1
            else
              out ++= "(?!/)"
              appendCharClass(out, glob, i + 1, end)
              i = end + 1
          case '\\' if i + 1 < glob.length =>
            appendLiteral(out, glob.charAt(i + 1))
            i += 2
          case c =>
            appendLiteral(out, c)
            i += 1
      out.toString

    @tailrec
    private def findClassEnd(glob: String, from: Int): Int =
      if from >= glob.length then -1
      else
        glob.charAt(from) match
          case '\\' if from + 1 < glob.length => findClassEnd(glob, from + 2)
          case ']' => from
          case _ => findClassEnd(glob, from + 1)

    private def appendCharClass(out: StringBuilder, glob: String, from: Int, end: Int): Unit =
      out.append('[')
      var j = from
      if j < end && glob.charAt(j) == '!' then
        out.append('^')
        j += 1
      while j < end do
        glob.charAt(j) match
          case '\\' if j + 1 < end =>
            val next = glob.charAt(j + 1)
            if next == '\\' || next == '[' || next == ']' || next == '^' || next == '-' || next == '&' then
              out.append('\\')
            out.append(next)
            j += 2
          case '[' | '&' =>
            out.append('\\').append(glob.charAt(j))
            j += 1
          case c =>
            out.append(c)
            j += 1
      out.append(']')

    private def appendLiteral(out: StringBuilder, c: Char): Unit =
      if "\\.^$|()[]{}*+?".indexOf(c) >= 0 then out.append('\\')
      out.append(c)
