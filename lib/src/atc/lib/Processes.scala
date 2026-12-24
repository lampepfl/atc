package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 60
// @section Commands and processes

// @api ProcessResult
// @short Finished command output (`toString` shows stream lengths only; `println` `stdout`/`stderr` explicitly).
// @full What a finished command produced. The REPL echo of a `val` holding one shows the
//   exit code and the size of each stream only, so `println` the stream(s) you need.
// @code case class ProcessResult(exitCode: Int, stdout: String, stderr: String)
@assumeSafe
case class ProcessResult(exitCode: Int, stdout: String, stderr: String):
  override def toString: String =
    s"ProcessResult(exitCode = $exitCode, stdout = ${stdout.length} chars, stderr = ${stderr.length} chars)"
@assumeSafe
object ProcessResult

// @api ExecOptions
// @short Options for `exec`/`execReadOnly`/`execOutput`/`spawn`: working dir, timeout (default 10m), stdin, and child `env` overrides.
// @full Options for command execution (`exec`, `execReadOnly`, `execOutput`, `spawn`): the
//   directory to run in (default: the working directory), the wall-clock limit (default 10
//   minutes; raise it for longer builds), text to feed to the command's standard input (stdin
//   is closed either way, so a command that reads it gets EOF instead of hanging), and
//   child-only environment variable overrides (`env`, added on top of any enclosing `withEnv`).
// @code case class ExecOptions(workingDir: String = ".", timeoutMs: Long = 600_000L, stdin: String = "", env: Map[String, String] = Map.empty)
@assumeSafe
case class ExecOptions(workingDir: String = ".", timeoutMs: Long = 600_000L, stdin: String = "",
                       env: Map[String, String] = Map.empty)
@assumeSafe
object ExecOptions

// @api Process
// @modes isolate, local, full
// @short Interactive background process started with `spawn` (killed when a permission scope it uses or the session ends).
// @full A process started with `spawn` that you can interact with while it runs (a
//   REPL, a dev server, a watcher). It captures the `ex` used to start it, so it
//   cannot be used inside `Classified.map`. It lives until it exits, you `kill()`
//   it, or the session ends; `runningProcesses` finds the live ones again. A
//   program it leaves running after it exits is no longer tracked or killed, so
//   spawn the server itself, not a launcher that starts it in the background. One
//   started with a temporary file, command or network grant ends with that scope,
//   however the user answered, so start a long-lived process outside such a block;
//   one spawned inside `withEnv` keeps running.
//   `readUntil` throws `RuntimeException` on timeout and keeps the output
//   available for a later `read()`. `waitFor` returns `None` on timeout.
//
//   {{{
//   val py: Process^{ex} = spawn("python3 -i")      // top-level val: explicit capture set
//   py.readUntil(">>> ", 5000)
//   py.sendLine("print(6 * 7)")
//   println(py.readUntil(">>> ", 5000))            // "42\n>>> "
//   py.kill()
//   }}}
// @code abstract class Process extends caps.ExclusiveCapability
@assumeSafe
abstract class Process private[atc] () extends caps.ExclusiveCapability:
  // @api Process.id
  // @short Session number (`p1`, `p2`, …), as shown to the user.
  // @show
  def id: Int
  // @end

  // @api Process.commandLine
  // @show
  def commandLine: String
  // @end

  // @api Process.isAlive
  // @show
  def isAlive: Boolean
  // @end

  // @api Process.exitCode
  // @short Exit code once exited (pipefail-style for a pipeline).
  // @show
  def exitCode: Option[Int]
  // @end

  // @api Process.send
  // @short Write raw text to stdin (`sendLine` appends `\n`).
  // @show
  def send(text: String): Unit
  // @end

  // @api Process.sendLine
  // @show
  def sendLine(line: String): Unit
  // @end

  // @api Process.closeStdin
  // @short Close stdin (EOF).
  // @show
  def closeStdin(): Unit
  // @end

  // @api Process.read
  // @short Stdout produced since the last read, consumed; "" when there is none. Never blocks.
  // @show
  def read(): String
  // @end

  // @api Process.readErr
  // @short Unread stderr since the last read, consumed; never blocks.
  // @show
  def readErr(): String
  // @end

  // @api Process.readUntil
  // @short Wait up to `timeoutMs` until `regex` matches unread stdout; returns output through the match.
  // @show
  def readUntil(regex: String, timeoutMs: Long): String
  // @end

  // @api Process.waitFor
  // @short Wait up to `timeoutMs` for exit, returning remaining output and exit code (`None` on timeout).
  // @show
  def waitFor(timeoutMs: Long): Option[ProcessResult]
  // @end

  // @api Process.kill
  // @short Terminate the process (and every stage of a pipeline).
  // @show
  def kill(): Unit
  // @end

@assumeSafe
trait ProcessesApi:
  // @api execReadOnly
  // @short Run a command with read-only file access and private scratch space. Requires OS confinement.
  // @full No output redirection. Without network, any program outside denyCommands may run.
  //   Environment overrides still need approval. Inside classified, output stays classified.
  // @code def execReadOnly(command: String, args: Seq[String] = Nil, options: ExecOptions = ExecOptions())(using Exec^, FileSystem): ProcessResult
  def execReadOnly(command: String)(using Exec^, FileSystem): ProcessResult
  def execReadOnly(command: String, args: Seq[String])(using Exec^, FileSystem): ProcessResult
  def execReadOnly(command: String, options: ExecOptions)(using Exec^, FileSystem): ProcessResult
  def execReadOnly(command: String, args: Seq[String], options: ExecOptions)(using Exec^, FileSystem): ProcessResult

  // @api requestExec
  // @modes isolate, local, full
  // @short Ask permission for command patterns (`*` wildcard, e.g. `"git status"`, `"npm *"`); pass matching `env` overrides if used.
  // @full Ask the user for permission to run commands matching `commands` (patterns
  //   over the full command line, `*` a wildcard: `"git status"`, `"npm *"`).
  //   The block receives the wider `Exec^`; running a command also requires the
  //   ambient full `FileSystem^`. Pass `env` with the same overrides you pass in
  //   `ExecOptions` (merged over any enclosing `withEnv`); overrides pre-approved by
  //   `env` config need no prompt, `denyEnv` overrides are refused, and unapproved
  //   values containing a literal `*` must be pre-approved in `env` config.
  // @code def requestExec[T](commands: Iterable[String], reason: String = "", env: Map[String, String] = Map.empty)(op: Exec^ ?=> T)(using UserIO^, Exec^): T
  def requestExec[T](commands: Iterable[String])(op: Exec^ ?=> T)(using UserIO^, Exec^): T
  def requestExec[T](commands: Iterable[String], reason: String)(op: Exec^ ?=> T)(using UserIO^, Exec^): T
  def requestExec[T](commands: Iterable[String], env: Map[String, String])
                    (op: Exec^ ?=> T)(using UserIO^, Exec^): T
  def requestExec[T](commands: Iterable[String], reason: String, env: Map[String, String])
                    (op: Exec^ ?=> T)(using UserIO^, Exec^): T

  // @api withEnv
  // @short Add literal environment variables for commands run inside `op` (each unapproved `NAME=value cmd` needs permission).
  // @full Set environment variables for the commands run inside `op`: every `exec`,
  //   `execReadOnly`, `execOutput` and `spawn` there (including `classified { ... }` blocks),
  //   and each stage of a pipeline, starts with `vars` added to the environment it would
  //   otherwise get. Values are passed literally (`"$HOME/bin"` stays as written), and nothing
  //   reads the environment back. A nested block adds to the outer one and wins on a shared
  //   name. Names are letters, digits and `_`, not starting with a digit.
  //
  //   A command needs its own permission (when required) and, for each variable not pre-approved
  //   by `env` config (and not refused by `denyEnv`), one for `NAME=value command`: running
  //   `cargo test` with `RUST_LOG=debug` needs `cargo test` and `RUST_LOG=debug cargo test`
  //   (`RUST_LOG=* cargo *` permits any value). A refusal names the patterns to request. `withEnv`
  //   reuses the caller's `ex` permission scope rather than opening a new one, so a process
  //   spawned here keeps its variables, outlives the block, and can be returned as `Process^{ex}`
  //   (while still remaining confined to any enclosing `requestExec` block).
  //
  //   {{{
  //   withEnv(Map("RUST_LOG" -> "debug")) {
  //     requestExec(Set("cargo test"), "debug logs", env = Map("RUST_LOG" -> "debug")) {
  //       println(exec("cargo test").stderr)
  //     }
  //   }
  //   }}}
  // @show
  def withEnv[T](vars: Map[String, String])(using ex: Exec^)(op: Exec^{ex} ?=> T): T
  // @end

  // @api exec
  // @modes isolate, local, full
  // @short Run a command without a shell (supports `|`, `<`, `>`, `>>`, `2>&1`, no `&&`/`;`/`||`/`$VAR`/globs; leading `NAME=value` is refused — use `ExecOptions(env = Map(...))`; non-zero exit does not throw).
  // @full Run a command without a general shell. A one-line `command` honors quotes
  //   and supports pipelines with `|`, input `<`, output `>` / `>>`, and `2>&1`.
  //   `&&`, `;`, `||`, `&`, `$(...)`, globs and `$VAR` are not interpreted; run
  //   separate steps in Scala. A leading `NAME=value` is refused: use `ExecOptions(env = Map(...))`.
  //   With a non-empty `args` sequence, `command` must be one program and every
  //   argument is passed verbatim.
  //
  //   Each pipeline stage needs command permission. Redirections use the normal
  //   file permissions and reject classified files. The result uses pipefail-style
  //   exit status and includes stdout/stderr; a non-zero exit does not throw
  //   (`execOutput` does). Pipelines have at most 16 stages.
  //
  //   The default working directory is `.`. Bare programs are found on `PATH`, not
  //   implicitly in the working directory (unless the user's `PATH` itself has an empty or
  //   relative entry); use `./program` to select one there.
  //   Quote arguments containing spaces (on Windows, `\` is a path separator).
  //   A timeout throws with the output so far. Requires both `Exec^` and
  //   `FileSystem^`.
  // @code def exec(command: String, args: Seq[String] = Nil, options: ExecOptions = ExecOptions())(using Exec^, FileSystem^): ProcessResult
  def exec(command: String)(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, options: ExecOptions)(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, args: Seq[String])(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, args: Seq[String], workingDir: String)(using Exec^, FileSystem^): ProcessResult
  def exec(command: String, args: Seq[String], options: ExecOptions)(using Exec^, FileSystem^): ProcessResult

  // @api execOutput
  // @modes isolate, local, full
  // @short Run a command and return stdout; throws `RuntimeException` with exit code and stderr on non-zero exit.
  // @code def execOutput(command: String, args: Seq[String] = Nil, options: ExecOptions = ExecOptions())(using Exec^, FileSystem^): String
  def execOutput(command: String)(using Exec^, FileSystem^): String
  def execOutput(command: String, options: ExecOptions)(using Exec^, FileSystem^): String
  def execOutput(command: String, args: Seq[String])(using Exec^, FileSystem^): String
  def execOutput(command: String, args: Seq[String], options: ExecOptions)(using Exec^, FileSystem^): String

  // @api spawn
  // @modes isolate, local, full
  // @short Start an interactive `Process` using `exec`'s grammar and checks.
  // @full Start a `Process` using `exec`'s grammar and checks. Stdin stays open;
  //   `options.stdin` is sent first and `timeoutMs` is ignored. At most eight may
  //   be live. The user sees starts, input and exits.
  // @code def spawn(command: String, options: ExecOptions = ExecOptions())(using ex: Exec^, fs: FileSystem^): Process^{ex}
  def spawn(command: String)(using ex: Exec^, fs: FileSystem^): Process^{ex}
  def spawn(command: String, options: ExecOptions)(using ex: Exec^, fs: FileSystem^): Process^{ex}

  // @api runningProcesses
  // @modes isolate, local, full
  // @short Live processes you started that are visible in the current scope.
  // @show
  def runningProcesses(using ex: Exec^): List[Process^{ex}]
  // @end
