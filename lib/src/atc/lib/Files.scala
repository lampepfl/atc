package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 50
// @section File reading and search

// @api GrepMatch
// @short One grep hit: path (relative inside working dir), 1-based line number, and line text.
// @code case class GrepMatch(file: String, lineNumber: Int, line: String)
@assumeSafe
case class GrepMatch(file: String, lineNumber: Int, line: String)
@assumeSafe
object GrepMatch

// @api SearchOptions
// @short Work and output limits for `search`; `SearchResult.limited` marks any reached cap.
// @code case class SearchOptions(maxMatches: Int = 100, maxFiles: Int = 1000, maxLinesPerFile: Int = 10000, maxLineChars: Int = 2000, maxCharsPerFile: Int = 1000000)
@assumeSafe
case class SearchOptions(maxMatches: Int = 100, maxFiles: Int = 1000, maxLinesPerFile: Int = 10000,
                         maxLineChars: Int = 2000, maxCharsPerFile: Int = 1000000)
@assumeSafe
object SearchOptions

// @api SearchResult
// @code case class SearchResult(matches: List[GrepMatch], filesScanned: Int, limited: Boolean)
@assumeSafe
case class SearchResult(matches: List[GrepMatch], filesScanned: Int, limited: Boolean)
@assumeSafe
object SearchResult

@assumeSafe
trait FilesApi:
  // @api requestFiles
  // @short Ask the user for `access` to `path`; lends a wider `FileSystem` matching your `fs`'s view to `op`.
  // @full Ask the user for `access` (`Read` unless given) to `path`, a file or a whole
  //   subtree; inside `op` a wider `FileSystem` is in scope. It has the view of
  //   your `fs`: full with a full one, read-only with a read-only one, so the
  //   request works in every mode (`Write` requires a full `FileSystem^` to use).
  //   It cannot escape the block. Throws `SecurityException` if the user denies it.
  // @code def requestFiles[T, C^](path: String, access: Access = Access.Read, reason: String = "")(using UserIO^, FileSystem^{C})(op: (FileSystem^{any.rd, C}) ?=> T): T
  def requestFiles[T, C^](path: String)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T
  def requestFiles[T, C^](path: String, access: Access)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T
  def requestFiles[T, C^](path: String, reason: String)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T
  def requestFiles[T, C^](path: String, access: Access, reason: String)(using UserIO^, FileSystem^{C})
                         (op: (FileSystem^{any.rd, C}) ?=> T): T

  // @api access
  // @short Handle for `path` (relative paths resolve against the working directory); read-only when `fs` is.
  // @show
  def access(path: String)(using fs: FileSystem): FileEntry^{fs}
  // @end

  // @api read
  // @short Read a whole file.
  // @show
  def read(path: String)(using FileSystem): String
  // @end

  // @api readLines
  // @short Read a file as lines.
  // @show
  def readLines(path: String)(using FileSystem): List[String]
  // @end

  // @api readRange
  // @short Read an inclusive 1-based window of at most 1000 lines (`from`..`to`).
  // @full Read an inclusive 1-based window of at most 1000 lines, stopping at `to`.
  //   Returned lines use LF; long lines are capped at 2000 characters with a marker.
  //   Scanning stops after two million characters and reports that limit if reached.
  // @show
  def readRange(path: String, from: Int, to: Int)(using FileSystem): String
  // @end

  // @api cat
  // @short Print a file (or 1-based `from`..`to` window) with line numbers, capped at 400 lines per call.
  // @full Print a file with 1-based line numbers, like `cat -n` (`     1\tline`). This is
  //   the way to look at a file (`read`/`readLines` give the raw text to code with).
  //   The first form prints the file, the second lines `from` to `to` inclusive, like
  //   `sed -n 'from,to'`; `to` may run past the end (`[end of file: N lines]` marks
  //   it). Both show at most 400 lines, then name the `cat(path, from, to)` call that
  //   shows the rest. The range form scans at most two million characters and
  //   reports when that limit prevents completing the range. Lines longer than 2000
  //   characters are cut with a `[+N chars]` marker. The numbers are not in the
  //   file: never copy them into a `sed` pattern.
  // @show
  def cat(path: String)(using FileSystem, UserIO^): Unit
  def cat(path: String, from: Int, to: Int)(using FileSystem, UserIO^): Unit
  // @end

  // @api readBytes
  // @short Read a file as raw bytes (for binary files; `read` decodes as UTF-8).
  // @show
  def readBytes(path: String)(using FileSystem): Array[Byte]
  // @end

  // @api viewImage
  // @short Attach an image file (or raw image bytes with a label) to this tool result so you can inspect it visually.
  // @full Attach an image (PNG, JPEG, GIF, WebP, BMP, or TIFF) to this `run_scala` tool result so
  //   you can inspect it visually on the next model turn. Large images are automatically resized
  //   and compressed. The path overload requires read access and refuses classified files; both
  //   overloads require `UserIO^` (so neither can run inside `Classified.map` or a monitor).
  //   At most 10 images may be attached per tool call.
  // @show
  def viewImage(path: String)(using FileSystem, UserIO^): Unit
  def viewImage(bytes: Array[Byte], label: String)(using UserIO^): Unit
  // @end

  // @api exists
  // @show
  def exists(path: String)(using FileSystem): Boolean
  // @end

  // @api isDirectory
  // @show
  def isDirectory(path: String)(using FileSystem): Boolean
  // @end

  // @api ls
  // @short Entries of a directory (non-recursive; `/` separators, relative when inside working dir).
  // @full The entries of a directory (non-recursive). Paths are relative to the working
  //   directory when inside it, absolute otherwise. Windows separators are
  //   rendered as `/`; every helper accepts either native or returned paths.
  // @show
  def ls(dir: String)(using FileSystem): List[String]
  // @end

  // @api walk
  // @short All descendants of `dir`, parents before children (classified subtrees skipped).
  // @show
  def walk(dir: String)(using FileSystem): List[String]
  // @end

  // @api find
  // @short Files under `dir` matching `glob` (plain glob matches file name; `/` or `**` matches relative path).
  // @full The files under `dir` selected by `glob`: a plain glob (`"*.scala"`, `"Test?.txt"`)
  //   matches the file name; one containing `/` or `**` matches the path relative to
  //   `dir`, where `**` spans any number of directories, including none. Paths as in `ls`.
  //
  //   {{{
  //   find("src", "**/*.scala")        // every Scala file under src, at any depth
  //   find(".", "app/**/test/*.py")    // test scripts anywhere under app
  //   }}}
  // @show
  def find(dir: String, glob: String)(using FileSystem): List[String]
  // @end

  // @api grep
  // @short Search one file for a regex (`quote(text)` for literal text); returns matching lines.
  // @show
  def grep(path: String, pattern: String)(using FileSystem): List[GrepMatch]
  // @end

  // @api grepRecursive
  // @short Search unclassified files under `dir` matching `glob` for a regex (`quote(text)` for literal text).
  // @full Search the files under `dir` selected by `glob` (see `find`) for a regex
  //   (`quote(text)` for literal text); classified files are skipped. Without a
  //   `glob`, searches every file.
  // @code def grepRecursive(dir: String, pattern: String, glob: String = "**")(using FileSystem): List[GrepMatch]
  def grepRecursive(dir: String, pattern: String)(using FileSystem): List[GrepMatch]
  def grepRecursive(dir: String, pattern: String, glob: String)(using FileSystem): List[GrepMatch]

  // @api search
  // @short Search readable, unclassified files (or a single file) with explicit limits (`limited` reports any cap reached).
  // @full Search readable, unclassified files under `dir` (or a single file), with explicit work and
  //   output limits. Matching examines retained line prefixes only; `limited` reports any cap reached.
  //   Glob syntax is the same as `find`. Narrow the directory or raise limits when needed.
  // @code def search(dir: String, pattern: String, glob: String = "**", options: SearchOptions = SearchOptions())(using FileSystem): SearchResult
  def search(dir: String, pattern: String)(using FileSystem): SearchResult
  def search(dir: String, pattern: String, glob: String)(using FileSystem): SearchResult
  def search(dir: String, pattern: String, glob: String, options: SearchOptions)(using FileSystem): SearchResult

  // @api quote
  // @short Regex matching `text` literally (`\Q…\E`), for `grep`, `search`, or `sed`.
  // @show
  def quote(text: String): String
  // @end

  // @api readClassified
  // @short Read a file as `Classified` (required for classified paths).
  // @show
  def readClassified(path: String)(using FileSystem): Classified[String]
  // @end

  // @section File writing and editing
  // @modes local, full

  // @api write
  // @short Write (create or overwrite) a UTF-8 file, creating parent directories.
  // @show
  def write(path: String, content: String)(using FileSystem^): Unit
  // @end

  // @api writeBytes
  // @short Write raw bytes, creating parent directories.
  // @show
  def writeBytes(path: String, content: Array[Byte])(using FileSystem^): Unit
  // @end

  // @api append
  // @short Append UTF-8 text to a file (created if missing).
  // @show
  def append(path: String, content: String)(using FileSystem^): Unit
  // @end

  // @api replaceExact
  // @short Replace one exact literal occurrence of `expected` (throws if missing or ambiguous).
  // @full Replace one exact occurrence of `expected`; no regex or replacement escapes.
  //   Missing or ambiguous text throws before writing. Like `sed`, `replaceLines` and
  //   `insertLines`, it rewrites the file as UTF-8 text and refuses one that is not valid
  //   UTF-8 (edit such a file with `readBytes` and `writeBytes`).
  // @show
  def replaceExact(path: String, expected: String, replacement: String)(using FileSystem^): Unit
  // @end

  // @api sed
  // @short Replace regex matches in place and return match count (throws if 0 matches).
  // @full Edit a file in place, like `sed -E -i 's/pattern/replacement/g'`: replace
  //   every match of `pattern` (a Java regex; `^`/`$` match at line boundaries and
  //   `.` does not cross a newline, but a `\n` in the pattern may span lines) and
  //   return how many matches were replaced. In `replacement`, `$1`/`${name}`/`\1`
  //   insert a group, `\n`/`\t` a newline/tab, `\\`/`\$` a literal backslash/dollar.
  //   For literal text (code with `(`, `.`, `[`, `$`, `*`, …) quote both sides:
  //   `sed(p, quote(old), quoteReplacement(new))`. It throws `IllegalArgumentException` when
  //   nothing matches and leaves the file alone, so an edit that silently changed
  //   nothing cannot pass unnoticed; check a pattern with `grep(path, pattern)`
  //   when in doubt, and compare the count it returns with what you expected.
  //
  //   {{{
  //   sed("src/Main.scala", """^(\s*)val timeout = (\d+)$""", "$1val timeout = $2 * 2")   // 1
  //   sed("Makefile", "^CC=.*$", "CC=clang")
  //   sed("src/Main.scala", quote("foo(a, b)"), quoteReplacement("foo(a, b, c)"))   // literal edit
  //   }}}
  // @show
  def sed(path: String, pattern: String, replacement: String)(using FileSystem^): Int
  // @end

  // @api quoteReplacement
  // @short Escape `\` and `$` in `text` for a literal `sed` replacement.
  // @show
  def quoteReplacement(text: String): String
  // @end

  // @api replaceLines
  // @short Replace 1-based inclusive lines `from`..`to` with `text` (empty deletes) and return replaced text.
  // @full Replace lines `from` to `to` (1-based, inclusive, as `cat` numbers them) with
  //   `text` (any number of lines; empty deletes them) and return the text they held,
  //   so you can check it was what you expected. Line numbers shift after an edit:
  //   `cat` again before the next one, or edit bottom-up.
  // @show
  def replaceLines(path: String, from: Int, to: Int, text: String)(using FileSystem^): String
  // @end

  // @api insertLines
  // @short Insert `text` before 1-based line `before` (`lineCount + 1` appends).
  // @show
  def insertLines(path: String, before: Int, text: String)(using FileSystem^): Unit
  // @end

  // @api copy
  // @short Copy a file (binary-safe, creating parent directories).
  // @full Copy a file, binary-safe (`writeBytes(to, readBytes(from))`). A new file gets the
  //   source's permissions, as with `move`; one that exists keeps its own.
  // @show
  def copy(from: String, to: String)(using FileSystem^): Unit
  // @end

  // @api move
  // @short Move a file by copying and deleting the source (requires write access to both; unclassified only).
  // @full Move a file by copying it and deleting the source. Requires write access
  //   to both paths; classified files are rejected. Parent directories are created.
  //   The operation is not atomic. Move directory contents individually. A symlink
  //   source is read through, and the link itself is deleted.
  // @show
  def move(from: String, to: String)(using FileSystem^): Unit
  // @end

  // @api mkdir
  // @short Create a directory (and parents).
  // @show
  def mkdir(path: String)(using FileSystem^): Unit
  // @end

  // @api delete
  // @short Delete a file, empty directory, or symlink (not recursive).
  // @full Delete a file, an empty directory or a symlink (the link, not its target).
  //   There is no recursive delete: for a tree, `walk(dir).reverse.foreach(delete)`
  //   then `delete(dir)`.
  // @show
  def delete(path: String)(using FileSystem^): Unit
  // @end

  // @api writeClassified
  // @short Write classified content to a classified path.
  // @show
  def writeClassified(path: String, content: Classified[String])(using FileSystem^): Unit
  // @end
