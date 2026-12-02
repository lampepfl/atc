package atc.lib

import language.experimental.captureChecking
import caps.*

// ═══ Reading this file ════════════════════════════════════════════════════════
//
// This is the whole API you can call. Read these capture-checking types like
// permission bits:
//
//   • `FileSystem`, `FileEntry`, `IOCap` and `UserIO` have two views: `T^` is
//     the full one and the bare `T` the read-only one. `FileSystem^` can write,
//     `FileSystem` can only read, and `IOCap` is the read-only view of the
//     machine-effect root. A full capability can be passed where a read-only
//     one is wanted, never the other way round. `x.rd` names the read-only view
//     of `x`: `val ro: FileSystem^{fs.rd} = fs` is a file system that provably
//     cannot write (hand it to a helper that must only read).
//
//   • `update def` marks a mutating operation (write, delete, …). It compiles
//     only through a *full* capability; on a read-only one you get
//     "Cannot call update method … its capture set is read-only".

// ─── Classified data ─────────────────────────────────────────────────────────

/** Confidential data: you can compute with it but never see it.
 *
 *  `map` and `flatMap` accept functions that may capture only **read-only**
 *  capabilities. Within them, you can compute freely, use local `var`s and
 *  arrays, and read files. You can never
 *  write, run a command, use the network, `println`, normal-model `chat` or
 *  `ask`, because each of those needs a full capability. Whatever you compute
 *  stays classified; `toString` shows `Classified(***)`. Whatever the function
 *  throws, a stack overflow included, stays inside too: the result is a failed
 *  `Classified`, and no `try` around `map` sees it. Only the signals that stop
 *  an interrupted or timed-out run pass through.
 *
 *  Do not make nontermination, timeouts, timing or resource consumption depend
 *  on a secret; those side channels are not prevented.
 *
 *  The only supported destinations are `println` (the user sees the value while
 *  you still see `Classified(***)`), `writeClassified` (to a classified file),
 *  `classifiedChat` with the classified model, and `httpPostClassified` or
 *  `secretHeaders` to an allowed host. Calls carrying classified input return a
 *  `Classified` response.
 *
 *  {{{
 *  val secret = readClassified(".env")          // Classified[String]
 *  val upper  = secret.map(_.toUpperCase)       // ok, stays classified
 *  val n      = secret.map(s => s.length * 2)   // ok
 *  println(secret)                              // the user sees it; you don't
 *  }}}
 *  @keepWhole
 */
@assumeSafe
abstract class Classified[+T] private[atc] ():
  def map[B](op: T ->{any.rd} B): Classified[B]
  def flatMap[B](op: T ->{any.rd} Classified[B]): Classified[B]
  /** Combine two classified values. */
  def zip[B](that: Classified[B]): Classified[(T, B)] = flatMap(a => that.map(b => (a, b)))

// ─── Capabilities ────────────────────────────────────────────────────────────

@assumeSafe
trait Cap extends caps.Stateful, caps.ExclusiveCapability:
  // The pinned compiler charges every use of a stateful class without an update method as
  // read-only, even passing it to a full `T^` parameter; this member makes such uses count.
  private[atc] update def chargedInFull(): Unit = ()

/** Capture root for machine effects. It has no operations: use the `FileSystem`,
 *  `Exec` and `Network` givens supplied by the current mode. Holding `io` cannot
 *  create a capability that is not in scope. */
@assumeSafe
class IOCap private[atc] () extends Cap

/** Capability for `println`/`print`/`printf`, `ask`, TODO updates, and normal-model
 *  `chat`. `given user: UserIO^` is available in every mode, so you can always
 *  report results. Reading `todos` needs only its read-only view. */
@assumeSafe
class UserIO private[atc] () extends Cap

/** Level of access to a path. `Write` includes `Read`. */
@assumeSafe
enum Access:
  case Read, Write
@assumeSafe
object Access

/** The file system, restricted to the configured (and session-granted) paths.
 *  `requestFiles` hands a wider one to a block. */
@assumeSafe
abstract class FileSystem private[atc] () extends Cap:
  /** A handle for `path` (absolute, or relative to the working directory). The
   *  handle is read-only exactly when this file system is. */
  def access(path: String): FileEntry^{this}

/** A handle to a file or directory. Read operations work on any handle; the
 *  `update def`s (`write`, `writeBytes`, `append`, `delete`, `mkdir` and
 *  `writeClassified`) require one from a full `FileSystem^`, and a full
 *  `FileSystem^` in scope. */
@assumeSafe
abstract class FileEntry private[atc] () extends Cap:
  /** Absolute, normalized path. Windows separators are rendered as `/`; pass
   *  the returned value directly back to path-taking methods. */
  def path: String
  def name: String
  def exists: Boolean
  def isDirectory: Boolean
  /** Whether this file's content (or this directory's listing) is classified. */
  def isClassified: Boolean
  def size: Long
  def read(): String
  def readBytes(): Array[Byte]
  def readLines(): List[String]
  /** Visit each line without loading the file into memory; `op` gets the line
   *  and its 1-based number. */
  def forEachLine(op: (String, Int) => Unit): Unit
  update def write(content: String)(using FileSystem^): Unit
  update def writeBytes(content: Array[Byte])(using FileSystem^): Unit
  update def append(content: String)(using FileSystem^): Unit
  /** Delete this file or empty directory; a symlink is deleted itself, not its target. */
  update def delete()(using FileSystem^): Unit
  /** Create this directory, including missing parents. */
  update def mkdir()(using FileSystem^): Unit
  /** Immediate children of a (non-classified) directory; entries you cannot
   *  access are omitted. A symlink is listed under its own path and judged by
   *  what it reaches. */
  def children: List[FileEntry^{this}]
  /** All descendants; classified sub-directories and symlinked directories are
   *  listed but not entered. */
  def walk(): List[FileEntry^{this}]
  /** Read any readable file as `Classified`. */
  def readClassified(): Classified[String]
  /** Write classified content; the target must be a classified path. */
  update def writeClassified(content: Classified[String])(using FileSystem^): Unit
  /** Absolute paths of the children of a classified directory (`/` separators on Windows). */
  def childrenClassified: Classified[List[String]]
  /** All descendant paths, including inside classified directories (`/` separators on Windows). */
  def walkClassified(): Classified[List[String]]

/** Capability to run commands (`given ex`), available in local and full modes.
 *  It has no read-only view. `exec`, `execOutput` and `spawn` additionally
 *  require `FileSystem^`. */
@assumeSafe
abstract class Exec private[atc] () extends caps.ExclusiveCapability

/** Capability for HTTP requests (`given net`), available only in full mode. It
 *  has no read-only view. */
@assumeSafe
abstract class Network private[atc] () extends caps.ExclusiveCapability

/** A process started with `spawn` that you can interact with while it runs (a
 *  REPL, a dev server, a watcher). It captures the `ex` used to start it, so it
 *  cannot be used inside `Classified.map`. It lives until it exits, you `kill()`
 *  it, or the session ends; `runningProcesses` finds the live ones again. A
 *  program it leaves running after it exits is no longer tracked or killed, so
 *  spawn the server itself, not a launcher that starts it in the background. One
 *  spawned inside a `requestExec` block is also killed when that block ends,
 *  however the user answered, so start a long-lived process outside such a block;
 *  one spawned inside `withEnv` keeps running.
 *  `readUntil` throws `RuntimeException` on timeout and keeps the output
 *  available for a later `read()`. `waitFor` returns `None` on timeout.
 *
 *  {{{
 *  val py: Process^{ex} = spawn("python3 -i")      // top-level val: explicit type, like FileEntry
 *  py.readUntil(">>> ", 5000)
 *  py.sendLine("print(6 * 7)")
 *  println(py.readUntil(">>> ", 5000))            // "42\n>>> "
 *  py.kill()
 *  }}}
 */
@assumeSafe
abstract class Process private[atc] () extends caps.ExclusiveCapability:
  /** Its number in this session (`p1`, `p2`, …), as the user sees it. */
  def id: Int
  def commandLine: String
  def isAlive: Boolean
  /** The exit code once it has exited (pipefail-style for a pipeline). */
  def exitCode: Option[Int]
  /** Write to its stdin, exactly as given (`sendLine` adds the newline). */
  def send(text: String): Unit
  def sendLine(line: String): Unit
  /** Close its stdin (EOF). */
  def closeStdin(): Unit
  /** Stdout produced since the last read, consumed; "" when there is none. Never blocks. */
  def read(): String
  /** Likewise for stderr. */
  def readErr(): String
  /** Wait (at most `timeoutMs`) until `regex` matches the unread stdout; returns
   *  everything up to and including the match. */
  def readUntil(regex: String, timeoutMs: Long): String
  /** Wait up to `timeoutMs` for the process to exit, returning its unread output
   *  and exit code if it does. */
  def waitFor(timeoutMs: Long): Option[ProcessResult]
  /** Terminate it (and every stage of a pipeline). */
  def kill(): Unit

// ─── Data types ──────────────────────────────────────────────────────────────

/** One grep hit: the file (relative to the working directory when inside it),
 *  the 1-based line number and the line. */
@assumeSafe
case class GrepMatch(file: String, lineNumber: Int, line: String)
@assumeSafe
object GrepMatch

/** Limits for search. A reached limit is reported in SearchResult. */
@assumeSafe
case class SearchOptions(maxMatches: Int = 100, maxFiles: Int = 1000, maxLinesPerFile: Int = 10000,
                         maxLineChars: Int = 2000, maxCharsPerFile: Int = 1000000)
@assumeSafe
object SearchOptions

@assumeSafe
case class SearchResult(matches: List[GrepMatch], filesScanned: Int, limited: Boolean)
@assumeSafe
object SearchResult

/** Working notes retained across context cuts and saved sessions. Never include classified content. */
@assumeSafe
case class TaskNotes(goal: String = "", constraints: List[String] = Nil,
                     completed: List[String] = Nil, remaining: List[String] = Nil)
@assumeSafe
object TaskNotes

/** What a finished command produced. The REPL echo of a `val` holding one shows the
 *  exit code and the size of each stream only, so `println` the stream(s) you need. */
@assumeSafe
case class ProcessResult(exitCode: Int, stdout: String, stderr: String):
  override def toString: String =
    s"ProcessResult(exitCode = $exitCode, stdout = ${stdout.length} chars, stderr = ${stderr.length} chars)"
@assumeSafe
object ProcessResult

@assumeSafe
case class HttpResponse(status: Int, body: String)
@assumeSafe
object HttpResponse

/** Options for `exec`: the directory to run in (default: the working directory),
 *  the wall-clock limit (default 10 minutes; raise it for longer builds), text to
 *  feed to the command's standard input (stdin is closed either way, so a command
 *  that reads it gets EOF instead of hanging), and child-only environment variable
 *  overrides (`env`, added on top of any enclosing `withEnv`). */
@assumeSafe
case class ExecOptions(workingDir: String = ".", timeoutMs: Long = 600_000L, stdin: String = "",
                       env: Map[String, String] = Map.empty)
@assumeSafe
object ExecOptions

/** A reusable skill stored under `.atc/skills/<name>/SKILL.md`, with optional
 *  companion `files` (relative paths such as `"references/guide.md"` -> text).
 *  `readSkill` and `searchSkill` return skills visible to the model; `createSkill`
 *  proposes creating or updating a project skill for the user to approve. Set
 *  `disableModelInvocation` to restrict a created skill to manual `/<name>` runs. */
@assumeSafe
case class Skill(name: String, description: String, instructions: String,
                 files: Map[String, String] = Map.empty,
                 disableModelInvocation: Boolean = false)
@assumeSafe
object Skill

@assumeSafe
enum TodoStatus:
  case Pending, InProgress, Done
@assumeSafe
object TodoStatus

/** One item of the plan shown to the user. */
@assumeSafe
case class Todo(text: String, status: TodoStatus = TodoStatus.Pending)
@assumeSafe
object Todo

/** When a monitor runs: first `delayMs` after it is added, then `everyMs` after each run
 *  ends, at most `maxRuns` times (0: until it is stopped). */
@assumeSafe
case class Schedule(everyMs: Long, delayMs: Long = 0, maxRuns: Int = 0)
@assumeSafe
object Schedule

/** A running monitor: its number (`m1`, …), name, runs so far, and the error of its last
 *  run if that run failed. */
@assumeSafe
case class MonitorInfo(id: Int, name: String, runs: Int, lastError: Option[String])
@assumeSafe
object MonitorInfo

/** What a monitor does on each of its runs: `run` gets `send`, which reports to you. A
 *  monitor keeps its state in what `addMonitor`'s `create` made for it; being a
 *  single-method trait, it can be written as a lambda `send => ...`. */
@assumeSafe
trait Monitor:
  def run(send: String => Unit): Unit

/** Minimal JSON. `Json.parse(text)` reads it; navigate with `j("key")` and `j(i)`
 *  (a missing key or index gives `Json.Null`, so `j("a")(0)("b")` is safe to chain);
 *  read a leaf with `.str`/`.num`/`.int`/`.bool`/`.arr`/`.obj` (they throw with a clear
 *  message on the wrong kind; test with `.isNull`); build with `Json.obj("k" -> Json.Str("v"))`,
 *  `Json.arr(...)`, `Json.Num(1)`, `Json.Bool(true)`; change with `updated`/`removed`; and
 *  `render` (compact) or `pretty` gives the text back. Numbers are `Double`s (whole
 *  ones render without a decimal point); `toString` is `render`.
 *
 *  {{{
 *  val pkg = Json.parse(read("package.json"))
 *  println(pkg("scripts")("test").str)                                   // a leaf
 *  pkg("dependencies").obj.foreach((name, v) => println(s"$name ${v.str}"))
 *  write("package.json", pkg.updated("version", Json.Str("1.2.0")).pretty + "\n")
 *  }}}
 */
@assumeSafe
enum Json:
  case Null
  case Bool(value: Boolean)
  case Num(value: Double)
  case Str(value: String)
  case Arr(items: List[Json])
  case Obj(fields: List[(String, Json)])

  /** Field `key` of an object; `Null` when absent or not an object. */
  def apply(key: String): Json = this match
    case Obj(fields) =>
      fields.find(_._1 == key) match
        case Some((_, v)) => v
        case None         => Null
    case _ => Null
  /** Element `i` of an array; `Null` when out of range or not an array. */
  def apply(i: Int): Json = this match
    case Arr(items) if i >= 0 && i < items.length => items(i)
    case _                                        => Null
  def isNull: Boolean = this == Null
  def str: String = this match
    case Str(v) => v
    case _      => expected("a string")
  def num: Double = this match
    case Num(v) => v
    case _      => expected("a number")
  /** A whole number (`3.0` is fine, `3.5` throws). */
  def int: Int = this match
    case Num(v) if v.isWhole && v >= Int.MinValue && v <= Int.MaxValue => v.toInt
    case _                                                            => expected("a whole number")
  def bool: Boolean = this match
    case Bool(v) => v
    case _       => expected("a boolean")
  def arr: List[Json] = this match
    case Arr(items) => items
    case _          => expected("an array")
  def obj: List[(String, Json)] = this match
    case Obj(fields) => fields
    case _           => expected("an object")
  /** The field names of an object (empty otherwise). */
  def keys: List[String] = this match
    case Obj(fields) => fields.map(_._1)
    case _           => Nil
  /** This object with `key` set to `value` (at its existing position, or appended). */
  def updated(key: String, value: Json): Json = this match
    case Obj(fields) =>
      if fields.exists(_._1 == key) then Obj(fields.map(f => if f._1 == key then (key, value) else f))
      else Obj(fields :+ (key, value))
    case _ => expected("an object")
  /** This object without `key`. */
  def removed(key: String): Json = this match
    case Obj(fields) => Obj(fields.filterNot(_._1 == key))
    case _           => expected("an object")
  /** Compact JSON text. */
  def render: String = JsonCodec.render(this, pretty = false)
  /** Indented JSON text (2 spaces). */
  def pretty: String = JsonCodec.render(this, pretty = true)
  override def toString: String = render
  private def expected(what: String): Nothing =
    throw IllegalArgumentException(s"expected $what, got ${JsonCodec.kind(this)}: ${render.take(120)}")

@assumeSafe
object Json:
  /** Parse JSON text; throws `IllegalArgumentException` naming the offset on bad input
   *  (a trailing comma before `]`/`}` is tolerated). */
  def parse(text: String): Json = JsonCodec.parse(text)
  def obj(fields: (String, Json)*): Json = Obj(fields.toList)
  def arr(items: Json*): Json = Arr(items.toList)

// ─── The API ─────────────────────────────────────────────────────────────────

/** Agent-facing operations. All members and the current mode's givens are
 *  already in scope. Writes need `FileSystem^`; commands need `Exec^` and
 *  `FileSystem^`; HTTP needs `Network^`; user interaction needs `UserIO^`.
 *  If configured permissions deny an available effect, use its `request*`
 *  block. */
@assumeSafe
trait Interface:

  // ── This reference ──────────────────────────────────────────────

  /** Return the whole documentation of `name` in this reference: a method with
   *  all its overloads, a type with its members, or one type's member
   *  (`help("Process.read")`). An unknown name lists similar ones. */
  def help(name: String): String

  // ── Skills ──────────────────────────────────────────────────────

  /** Load an available model-visible skill by name (description, instructions,
   *  companion `files`, and options), without needing file-system access to `.atc`.
   *  Returns `None` when no model-visible skill has that name. */
  def readSkill(name: String): Option[Skill]

  /** Search available model-visible skills by case-insensitive keywords across
   *  name, description, instructions, and companion files. No argument or an empty
   *  query returns all available skills. */
  def searchSkill(): List[Skill]
  def searchSkill(query: String): List[Skill]

  /** Propose creating or updating a project skill under `.atc/skills/<name>/`.
   *  Always shows the full content or diff to the user for explicit approval (never
   *  session-wide and never granting general `.atc` access), throwing `SecurityException`
   *  if denied or revised. To update an existing skill, load it with `readSkill(name)`
   *  and pass a modified `.copy(...)` (omitting a key from `files` proposes deleting
   *  that companion file); pass long Markdown bodies through `texts`. */
  def createSkill(skill: Skill)(using UserIO^, FileSystem^): String
  def createSkill(skill: Skill, reason: String)(using UserIO^, FileSystem^): String

  // ── Texts of this call ──────────────────────────────────────────

  /** The `texts` argument of the `run_scala` call being run: each name to its
   *  string exactly as sent, with no Scala escaping. Put file contents, code in
   *  other languages and the strings of an edit there rather than in Scala
   *  literals, where `"""`, `\` and `$` need escapes:
   *  {{{
   *  // run_scala {"code": "...", "texts": {"app.py": "...", "old": "...", "new": "..."}}
   *  write("app.py", texts("app.py"))
   *  replaceExact("main.py", texts("old"), texts("new"))
   *  }}}
   *  A name the call did not send throws `NoSuchElementException` listing the names
   *  it did. Each call has its own texts: keep one in a `val` to use it later. */
  def texts: Map[String, String]

  // ── File system ─────────────────────────────────────────────────

  /** Ask the user for `access` (`Read` unless given) to `path`, a file or a whole
   *  subtree; inside `op` a wider `FileSystem` is in scope. It has the view of
   *  your `fs`: full with a full one, read-only with a read-only one, so the
   *  request works in every mode. It cannot escape the block. Throws
   *  `SecurityException` if the user denies it. */
  def requestFiles[T, C^](path: String)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T
  def requestFiles[T, C^](path: String, access: Access)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T
  def requestFiles[T, C^](path: String, access: Access, reason: String)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T

  /** A handle for `path` (relative paths resolve against the working directory);
   *  it is read-only exactly when `fs` is. */
  def access(path: String)(using fs: FileSystem): FileEntry^{fs}

  /** Read a whole file. */
  def read(path: String)(using FileSystem): String

  /** Read a file as lines. */
  def readLines(path: String)(using FileSystem): List[String]

  /** Read an inclusive 1-based window of at most 1000 lines, stopping at `to`.
   *  Returned lines use LF; long lines are capped at 2000 characters with a marker.
   *  Scanning stops after two million characters and reports that limit if reached. */
  def readRange(path: String, from: Int, to: Int)(using FileSystem): String

  /** Print a file with 1-based line numbers, like `cat -n` (`     1\tline`). This is
   *  the way to look at a file (`read`/`readLines` give the raw text to code with).
   *  The first form prints the file, the second lines `from` to `to` inclusive, like
   *  `sed -n 'from,to'`; `to` may run past the end (`[end of file: N lines]` marks
   *  it). Both show at most 400 lines, then name the `cat(path, from, to)` call that
   *  shows the rest. The range form scans at most two million characters and
   *  reports when that limit prevents completing the range. Lines longer than 2000
   *  characters are cut with a `[+N chars]` marker. The numbers are not in the
   *  file: never copy them into a `sed` pattern. */
  def cat(path: String)(using FileSystem, UserIO^): Unit
  def cat(path: String, from: Int, to: Int)(using FileSystem, UserIO^): Unit

  /** Read a file as raw bytes (for binary files; `read` decodes as UTF-8). */
  def readBytes(path: String)(using FileSystem): Array[Byte]

  /** Write (create or overwrite) a file, creating parent directories. */
  def write(path: String, content: String)(using FileSystem^): Unit

  /** Write raw bytes, creating parent directories. Use it with `readBytes` to
   *  copy a binary file: `writeBytes(to, readBytes(from))`. */
  def writeBytes(path: String, content: Array[Byte])(using FileSystem^): Unit

  /** Move a file by copying it and deleting the source. Requires write access
   *  to both paths; classified files are rejected. Parent directories are created.
   *  The operation is not atomic. Move directory contents individually. A symlink
   *  source is read through, and the link itself is deleted. */
  def move(from: String, to: String)(using FileSystem^): Unit
  /** Copy a file, binary-safe (`writeBytes(to, readBytes(from))`). A new file gets the
   *  source's permissions, as with `move`; one that exists keeps its own. */
  def copy(from: String, to: String)(using FileSystem^): Unit

  /** Edit a file in place, like `sed -E -i 's/pattern/replacement/g'`: replace
   *  every match of `pattern` (a Java regex; `^`/`$` match at line boundaries and
   *  `.` does not cross a newline, but a `\n` in the pattern may span lines) and
   *  return how many matches were replaced. In `replacement`, `$1`/`${name}`/`\1`
   *  insert a group, `\n`/`\t` a newline/tab, `\\`/`\$` a literal backslash/dollar.
   *  For literal text (code with `(`, `.`, `[`, `$`, `*`, …) quote both sides:
   *  `sed(p, quote(old), quoteReplacement(new))`. It throws `IllegalArgumentException` when
   *  nothing matches and leaves the file alone, so an edit that silently changed
   *  nothing cannot pass unnoticed; check a pattern with `grep(path, pattern)`
   *  when in doubt, and compare the count it returns with what you expected.
   *
   *  {{{
   *  sed("src/Main.scala", """^(\s*)val timeout = (\d+)$""", "$1val timeout = $2 * 2")   // 1
   *  sed("Makefile", "^CC=.*$", "CC=clang")
   *  sed("src/Main.scala", quote("foo(a, b)"), quoteReplacement("foo(a, b, c)"))   // literal edit
   *  }}}
   */
  def sed(path: String, pattern: String, replacement: String)(using FileSystem^): Int

  /** Replace one exact occurrence of `expected`; no regex or replacement escapes.
   *  Missing or ambiguous text throws before writing. Like `sed`, `replaceLines` and
   *  `insertLines`, it rewrites the file as UTF-8 text and refuses one that is not valid
   *  UTF-8 (edit such a file with `readBytes` and `writeBytes`). */
  def replaceExact(path: String, expected: String, replacement: String)(using FileSystem^): Unit

  /** A regex that matches `text` literally (`\Q…\E`), for a `sed` pattern. */
  def quote(text: String): String
  /** `text` as a literal `sed` replacement: its `\` and `$` escaped. */
  def quoteReplacement(text: String): String

  /** Replace lines `from` to `to` (1-based, inclusive, as `cat` numbers them) with
   *  `text` (any number of lines; empty deletes them) and return the text they held,
   *  so you can check it was what you expected. Line numbers shift after an edit:
   *  `cat` again before the next one, or edit bottom-up. */
  def replaceLines(path: String, from: Int, to: Int, text: String)(using FileSystem^): String
  /** Insert `text` before line `before` (`lineCount + 1` appends). */
  def insertLines(path: String, before: Int, text: String)(using FileSystem^): Unit

  /** Append to a file (created if missing). */
  def append(path: String, content: String)(using FileSystem^): Unit

  def exists(path: String)(using FileSystem): Boolean
  def isDirectory(path: String)(using FileSystem): Boolean
  /** Create a directory (and parents). */
  def mkdir(path: String)(using FileSystem^): Unit
  /** Delete a file, an empty directory or a symlink (the link, not its target).
   *  There is no recursive delete: for a tree, `walk(dir).reverse.foreach(delete)`
   *  then `delete(dir)`. */
  def delete(path: String)(using FileSystem^): Unit

  /** The entries of a directory (non-recursive). Paths are relative to the working
   *  directory when inside it, absolute otherwise. Windows separators are
   *  rendered as `/`; every helper accepts either native or returned paths. */
  def ls(dir: String)(using FileSystem): List[String]

  /** All descendants of `dir`, parents before children (classified subtrees are
   *  skipped); paths as in `ls`. */
  def walk(dir: String)(using FileSystem): List[String]

  /** Search one file for a regex (`quote(text)` for literal text); the matching lines. */
  def grep(path: String, pattern: String)(using FileSystem): List[GrepMatch]

  /** Search the files under `dir` selected by `glob` (see `find`) for a regex
   *  (`quote(text)` for literal text); classified files are skipped. Without a
   *  `glob`, every file. */
  def grepRecursive(dir: String, pattern: String)(using FileSystem): List[GrepMatch]
  def grepRecursive(dir: String, pattern: String, glob: String)(using FileSystem): List[GrepMatch]

  /** Search readable, unclassified files, with explicit work and output limits.
   *  Matching examines retained line prefixes only; `limited` reports any cap reached.
   *  Glob syntax is the same as `find`. Narrow the directory or raise limits when needed. */
  def search(dir: String, pattern: String, glob: String, options: SearchOptions)(using FileSystem): SearchResult

  /** The files under `dir` selected by `glob`: a plain glob (`"*.scala"`, `"Test?.txt"`)
   *  matches the file name; one containing `/` or `**` matches the path relative to
   *  `dir`, where `**` spans any number of directories, including none. Paths as in `ls`. */
  //   find("src", "**/*.scala")        every Scala file under src, at any depth
  //   find(".", "app/**/test/*.py")    test scripts anywhere under app
  def find(dir: String, glob: String)(using FileSystem): List[String]

  /** Read a file as `Classified` (required for classified paths). */
  def readClassified(path: String)(using FileSystem): Classified[String]

  /** Write classified content to a classified path. */
  def writeClassified(path: String, content: Classified[String])(using FileSystem^): Unit

  // ── Commands ────────────────────────────────────────────────────

  /** Ask the user for permission to run commands matching `commands` (patterns
   *  over the full command line, `*` a wildcard: `"git status"`, `"npm *"`).
   *  The block receives the wider `Exec^`; running a command also requires the
   *  ambient full `FileSystem^`. */
  def requestExec[T](commands: Iterable[String])(op: Exec^ ?=> T)(using UserIO^, Exec^): T
  def requestExec[T](commands: Iterable[String], reason: String)(op: Exec^ ?=> T)(using UserIO^, Exec^): T
  /** Request commands with the same `env` map you will pass in `ExecOptions` (merged
   *  over any enclosing `withEnv`); this does not set the variables itself. Overrides
   *  pre-approved by `env` config need no prompt, `denyEnv` overrides are refused, and
   *  unapproved values containing a literal `*` must be pre-approved in `env` config. */
  def requestExec[T](commands: Iterable[String], reason: String, env: Map[String, String])
                    (op: Exec^ ?=> T)(using UserIO^, Exec^): T

  /** Set environment variables for the commands run inside `op`: every `exec`,
   *  `execOutput` and `spawn` there, and each stage of a pipeline, starts with
   *  `vars` added to the environment it would otherwise get. Values are passed
   *  literally (`"$HOME/bin"` stays as written), and nothing reads the environment
   *  back. A nested block adds to the outer one and wins on a shared name. Names
   *  are letters, digits and `_`, not starting with a digit.
   *
   *  A command needs its own permission and, for each variable not pre-approved by `env` config
   *  (and not refused by `denyEnv`), one for `NAME=value command`: running `cargo test` with
   *  `RUST_LOG=debug` needs `cargo test` and `RUST_LOG=debug cargo test` (`RUST_LOG=* cargo *`
   *  permits any value). A refusal names the patterns to request. `withEnv` reuses the caller's
   *  `ex` permission scope rather than opening a new one, so a process spawned here keeps its
   *  variables, outlives the block, and can be returned as `Process^{ex}` (while still remaining
   *  confined to any enclosing `requestExec` block).
   *
   *  {{{
   *  withEnv(Map("RUST_LOG" -> "debug")) {
   *    requestExec(Set("cargo test"), "debug logs", env = Map("RUST_LOG" -> "debug")) {
   *      println(exec("cargo test").stderr)
   *    }
   *  }
   *  }}} */
  def withEnv[T](vars: Map[String, String])(using ex: Exec^)(op: Exec^{ex} ?=> T): T

  /** Run a command without a general shell. A one-line `command` honors quotes
   *  and supports pipelines with `|`, input `<`, output `>` / `>>`, and `2>&1`.
   *  `&&`, `;`, `||`, `&`, `$(...)`, globs and `$VAR` are not interpreted; run
   *  separate steps in Scala. A leading `NAME=value` is refused: use `ExecOptions(env = Map(...))`.
   *  With an explicit `args` sequence, `command` must be one program and every
   *  argument is passed verbatim.
   *
   *  Each pipeline stage needs command permission. Redirections use the normal
   *  file permissions and reject classified files. The result uses pipefail-style
   *  exit status and includes stdout/stderr; a non-zero exit does not throw
   *  (`execOutput` does). Pipelines have at most 16 stages.
   *
   *  The default working directory is `.`. Bare programs are found on `PATH`, not
   *  implicitly in the working directory (unless the user's `PATH` itself has an empty or
   *  relative entry); use `./program` to select one there.
   *  Quote arguments containing spaces (on Windows, `\` is a path separator).
   *  A timeout throws with the output so far. Requires both `Exec^` and
   *  `FileSystem^`.
   *  @keepWhole
   */
  def exec(command: String)(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, args: Seq[String])(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, args: Seq[String], workingDir: String)(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, args: Seq[String], options: ExecOptions)(using Exec^, FileSystem^): ProcessResult

  /** The stdout of a command that succeeded; throws `RuntimeException` with the exit
   *  code and stderr when it did not (use `exec` to inspect a failure). */
  def execOutput(command: String)(using Exec^, FileSystem^): String
  def execOutput(command: String, args: Seq[String])(using Exec^, FileSystem^): String
  def execOutput(command: String, args: Seq[String], options: ExecOptions)(using Exec^, FileSystem^): String

  /** Start a `Process` using `exec`'s grammar and checks. Stdin stays open;
   *  `options.stdin` is sent first and `timeoutMs` is ignored. At most eight may
   *  be live. The user sees starts, input and exits. */
  def spawn(command: String)(using ex: Exec^, fs: FileSystem^): Process^{ex}
  def spawn(command: String, options: ExecOptions)(using ex: Exec^, fs: FileSystem^): Process^{ex}
  /** The processes you started that are still running (to find a handle again). */
  def runningProcesses(using ex: Exec^): List[Process^{ex}]

  // ── Network ─────────────────────────────────────────────────────

  /** Ask the user for permission to reach `hosts` (`*` a wildcard, e.g. `"*.github.com"`). */
  def requestNetwork[T](hosts: Iterable[String])(op: Network^ ?=> T)(using UserIO^, Network^): T
  def requestNetwork[T](hosts: Iterable[String], reason: String)(op: Network^ ?=> T)(using UserIO^, Network^): T

  /** GET an `http`/`https` URL without following redirects. Responses are limited
   *  to 8 MiB; status >= 400 throws (use `httpRequest` to inspect it). Supplying
   *  `secretHeaders` keeps the response `Classified`. */
  def httpGet(url: String)(using Network^): String
  def httpGet(url: String, headers: Map[String, String])(using Network^): String
  def httpGet(url: String, headers: Map[String, String],
              secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]

  /** HTTP POST, same contract as `httpGet`. `contentType` (default
   *  `application/json`) becomes the `Content-Type` header unless `headers` or
   *  `secretHeaders` already set it. */
  def httpPost(url: String, body: String)(using Network^): String
  def httpPost(url: String, body: String, contentType: String)(using Network^): String
  def httpPost(url: String, body: String, contentType: String, headers: Map[String, String])(using Network^): String
  def httpPost(url: String, body: String, contentType: String,
               headers: Map[String, String],
               secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]

  /** Any method; return raw status/body without throwing on an HTTP error.
   *  Supplying `secretHeaders` keeps the response `Classified`. */
  def httpRequest(method: String, url: String)(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String)(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String, headers: Map[String, String])(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String,
                  headers: Map[String, String],
                  secretHeaders: Map[String, Classified[String]])(using Network^): Classified[HttpResponse]

  /** POST a classified body; the response stays classified. */
  def httpPostClassified(url: String, body: Classified[String])(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String], contentType: String)(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String], contentType: String,
                         headers: Map[String, String],
                         secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]

  // ── Concurrency ─────────────────────────────────────────────────

  /** Run the tasks at the same time, at most eight at once, and return their
   *  results in the tasks' order once all of them have finished. A `parallel`
   *  called inside a task runs its own tasks one after another on that task's
   *  thread. A task can do what its captured capabilities allow.
   *
   *  The tasks run on separate threads, so they MUST be independent: never let
   *  two tasks write, append to or delete the same file or directory, run
   *  commands that touch the same files, or read what another task is writing.
   *  Never share mutable data between tasks or with the enclosing code (no
   *  outer `var`, `Array`, `StringBuilder` or other mutable object written from
   *  a task): each task returns its result, and you combine and print the
   *  returned list afterwards (output printed from inside tasks interleaves).
   *
   *  When a task throws, the others still finish and `parallel` rethrows the
   *  first failure in task order; a fatal error, such as the signal that stops
   *  an interrupted or timed-out run, takes precedence. Catch inside the task to
   *  keep the other results. Prompts raised by several tasks are put to the user
   *  one at a time. `C` (what the tasks capture) is inferred; never write it.
   *
   *  {{{
   *  val outputs = parallel(List("git status", "git diff --stat").map(c => () => execOutput(c)))
   *  val mixed = parallel(List(() => httpGet(url), () => execOutput("ls")))
   *  }}}
   *  @keepWhole
   */
  def parallel[A, C^](tasks: Seq[() ->{C} A]): List[A]

  // ── Monitors ────────────────────────────────────────────────────

  /** Call `create` once to make a monitor, run it in the background on `schedule`, and
   *  return its number; each run calls the monitor's `run(send)`. Each `send(text)` reaches
   *  you as a message `[monitor mN "name"] text`: at your next step while you work, or in a
   *  new turn when you are idle. Send only what needs your attention, since each message
   *  costs a turn, and stop a monitor whose job is done with `stopMonitor`.
   *
   *  `create` may capture only `io` and what derives from it (`fs`, `ex`, `net`), so neither
   *  it nor the monitor can print, ask, request permissions or use a capability from a
   *  `request*` block. What a monitor keeps across runs (a `var`, an array, a spawned
   *  process) is made inside `create`, and the monitor holds it; a `var` from outside cannot
   *  be captured. A monitor runs with the configured permissions and those the user granted
   *  for the session, so when it needs more, ask in a `request*` block first and have the
   *  user allow it for the session. `create` runs at once, in your snippet; a failed run is
   *  reported to you, and after three failed runs in a row the monitor stops. Monitors end
   *  with the REPL (`/reset`, a mode change, `/new`). At most eight run at once, and
   *  `everyMs` is at least 1000.
   *
   *  {{{
   *  val notes = addMonitor("notes", Schedule(everyMs = 5_000)) { () =>
   *    var last = read("notes.md")                 // kept across runs
   *    send =>
   *      val now = read("notes.md")
   *      if now != last then
   *        send(s"notes.md changed: ${now.linesIterator.size} lines now")
   *        last = now
   *  }
   *  // once it has done its job: stopMonitor(notes)
   *  }}}
   *  @keepWhole
   */
  def addMonitor(name: String, schedule: Schedule)(using user: UserIO^, io: IOCap)
                (create: () ->{io} Monitor^{fresh}): Int

  /** The monitors that are running. */
  def monitors(using UserIO): List[MonitorInfo]

  /** Stop monitor `id`; a run in progress is interrupted, and one that has ended stays so. */
  def stopMonitor(id: Int)(using UserIO^): Unit

  // ── Output ──────────────────────────────────────────────────────

  /** Print to the conversation. This is how you report results. A `Classified`
   *  value prints in full for the user but as `Classified(***)` for you. */
  def println(x: Any)(using UserIO^): Unit
  def println()(using UserIO^): Unit
  def print(x: Any)(using UserIO^): Unit
  def printf(fmt: String, args: Any*)(using UserIO^): Unit

  // ── Talking to the user ─────────────────────────────────────────

  /** Ask the user and wait (`None` if they decline). Offer `options` for bounded
   *  choices; `multiple` joins selections with `; `. Use this for decisions or
   *  user-only facts, not permissions (use `request*`). */
  def ask(question: String)(using UserIO^): Option[String]
  def ask(question: String, options: List[String])(using UserIO^): Option[String]
  def ask(question: String, options: List[String], multiple: Boolean)(using UserIO^): Option[String]

  /** Replace the TODO list shown to the user; keep it updated on multi-step tasks. */
  def setTodos(items: List[Todo])(using UserIO^): Unit

  /** The current TODO list. */
  def todos(using UserIO): List[Todo]

  /** Set the status of the item whose text exactly equals `text`; throws if absent. */
  def markTodo(text: String, status: TodoStatus)(using UserIO^): Unit

  /** Update the goal, user constraints, completed work and next steps for a multi-step task. */
  def setTaskNotes(notes: TaskNotes)(using UserIO^): Unit
  def taskNotes(using UserIO): TaskNotes

  /** Name the user's terminal tab `title` (a few words) for the session, as `/title` does;
   *  `""` gives it back its default name. Inside tmux it names the window too. Nothing
   *  changes where atc does not name the tab (a `-p` run, `terminalTitle` off). */
  def setTitle(title: String)(using UserIO^): Unit

  // ── Classified ──────────────────────────────────────────────────

  /** Wrap a value as `Classified`. */
  def classify[T](value: T): Classified[T]

  // ── LLM ─────────────────────────────────────────────────────────

  /** Ask the untrusted normal model a one-shot question. Requires `UserIO^`;
   *  never send secrets. */
  def chat(message: String)(using UserIO^): String

  /** Ask the configured classified model. This capability-free operation may be
   *  called inside `Classified.map`; it fails if no classified model is configured. */
  def classifiedChat(message: String): String

  /** Ask the classified model about classified input; the answer stays classified. */
  def classifiedChat(message: Classified[String]): Classified[String]
