package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 10
// @section Reading this reference
// @short Capabilities have two views: `T^` is full and bare `T` (or `x.rd`) is read-only; `update def` requires a full capability. All top-level helpers and the current mode's givens are already in scope.
// @full Read capture-checking types like permission bits:
//   - `FileSystem`, `FileEntry`, `Memory`, `MemoryEntry`, `IOCap` and `UserIO` have two views: `T^` is the full one and bare `T` is the read-only one (`x.rd` names `x`'s read-only view, e.g. `val ro: FileSystem^{fs.rd} = fs`). A full capability can be passed where a read-only one is expected, never the reverse.
//   - `update def` marks a mutating operation and compiles only through a full capability.
//   - All API helpers and the active mode's givens are already in scope; if configured permissions deny an available effect, wrap the call in its `request*` block.

@assumeSafe
trait Interface
    extends SkillsApi,
      MemoryApi,
      FilesApi,
      ImagesApi,
      ProcessesApi,
      NetworkApi,
      MonitorsApi,
      UserApi,
      ClassifiedApi:

  // @section Core helpers

  // @api help
  // @short Return full documentation for an API symbol (`"sed"`, `"Process"`, `"Process.read"`), or suggest similar names.
  // @show
  def help(name: String): String
  // @end

  // @api texts
  // @short Named strings sent in this `run_scala` call's `texts` object, verbatim with no Scala escaping.
  // @full The `texts` argument of the `run_scala` call being run: each name to its
  //   string exactly as sent, with no Scala escaping. Put file contents, code in
  //   other languages and the strings of an edit there rather than in Scala
  //   literals, where `"""`, `\` and `$` need escapes:
  //
  //   {{{
  //   // run_scala {"code": "...", "texts": {"app.py": "...", "old": "...", "new": "..."}}
  //   write("app.py", texts("app.py"))
  //   replaceExact("main.py", texts("old"), texts("new"))
  //   }}}
  //
  //   A name the call did not send throws `NoSuchElementException` listing the names
  //   it did. Each call has its own texts: keep one in a `val` to use it later.
  // @show
  def texts: Map[String, String]
  // @end

  // @api parallel
  // @short Run independent tasks concurrently (up to 8 at once) and return results in order; tasks must not share mutable state or touch the same files.
  // @full Run the tasks at the same time, at most eight at once, and return their
  //   results in the tasks' order once all of them have finished. A `parallel`
  //   called inside a task runs its own tasks one after another on that task's
  //   thread. A task can do what its captured capabilities allow.
  //
  //   The tasks run on separate threads, so they MUST be independent: never let
  //   two tasks write, append to or delete the same file or directory, run
  //   commands that touch the same files, or read what another task is writing.
  //   Never share mutable data between tasks or with the enclosing code (no
  //   outer `var`, `Array`, `StringBuilder` or other mutable object written from
  //   a task): each task returns its result, and you combine and print the
  //   returned list afterwards (output printed from inside tasks interleaves).
  //
  //   When a task throws, the others still finish and `parallel` rethrows the
  //   first failure in task order; a fatal error, such as the signal that stops
  //   an interrupted or timed-out run, takes precedence. Catch inside the task to
  //   keep the other results. Prompts raised by several tasks are put to the user
  //   one at a time. `C` (what the tasks capture) is inferred; never write it.
  //
  //   {{{
  //   val outputs = parallel(List("git status", "git diff --stat").map(c => () => execOutput(c)))
  //   val mixed = parallel(List(() => httpGet(url), () => execOutput("ls")))
  //   }}}
  // @show
  def parallel[A, C^](tasks: Seq[() ->{C} A]): List[A]
  // @end
