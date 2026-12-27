package atc.ui

import atc.Debug

import java.io.File
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{Executor, LinkedBlockingQueue, TimeUnit}
import scala.util.Using
import scala.util.control.NonFatal

/** Manages the tmux window name shown as the tab label when running inside tmux.
  * Because tmux defaults to `automatic-rename` and OSC 0 only updates the pane title (which the
  * default status line omits), ATC invokes `rename-window` directly when `automatic-rename` is on
  * and leaves user-named windows untouched. `restore` re-enables `automatic-rename` on exit.
  *
  * `run` executes a tmux command and returns its stdout (`None` on failure). Commands are queued
  * on `executor` so callers holding `Screen`'s lock never block on tmux. */
private[ui] final class TmuxWindow(
  pane: String,
  run: List[String] => Option[String],
  executor: Executor,
  onClose: () => Unit = () => (),
):
  /** The window's own `automatic-rename` before atc named it: empty when it followed the
    * session's setting. `None` when tmux does not name this window, or cannot be asked. */
  private lazy val before: Option[String] =
    for
      naming <- run(List("display-message", "-p", "-t", pane, "#{automatic-rename}"))
      if naming.trim == "1"
      own <- run(List("show-options", "-w", "-q", "-v", "-t", pane, "automatic-rename"))
    yield own.trim
  /** Whether atc named the window, and so has to hand the naming back. Read and written by the commands. */
  private var named = false
  @volatile private var restored = false

  /** Name the window `name`, unless the user named it. Strip `#` so tmux never evaluates
    * `#(...)` shell commands or `#{...}` format expansions from untrusted titles or repo paths. */
  def rename(name: String): Unit = executor.execute: () =>
    // `--`: a name that starts with `-` is not an option.
    val safe = name.replace("#", "")
    if !restored && before.isDefined then named = run(List("rename-window", "-t", pane, "--", safe)).isDefined || named

  /** Hand window naming back to tmux temporarily while keeping future [[rename]] calls enabled
    * (for toggling `terminalTitle` off and back on mid-session). */
  def unname(): Unit =
    if !restored then executor.execute(() => resetAutomaticRename())

  /** Let tmux name the window again, as it did before; later names are ignored. */
  def restore(): Unit =
    restored = true
    executor.execute(() => resetAutomaticRename())

  private def resetAutomaticRename(): Unit =
    if named then
      named = false
      // Unset, the window follows the session's setting again, which was on.
      val handBack = if before.contains("") then List("-u", "automatic-rename") else List("automatic-rename", "on")
      run(List("set-option", "-w", "-t", pane) ++ handBack)
      ()

  /** Restore window naming and release executor resources. */
  def close(): Unit =
    restore()
    onClose()

private[ui] object TmuxWindow:
  /** How long a tmux command may take: a server that does not answer is given up on. */
  private val TimeoutMillis = 2000L

  /** The window of the pane this process runs in, from the variables tmux sets; `None`
    * outside tmux. */
  def current(env: String => Option[String]): Option[TmuxWindow] =
    for
      _ <- env("TMUX").filter(_.nonEmpty)
      pane <- env("TMUX_PANE").filter(_.nonEmpty)
    yield
      // One worker; `None` ends it, and commands that come after are dropped.
      val queue = LinkedBlockingQueue[Option[Runnable]]()
      val worker = Background.start("atc-tmux"):
        Iterator.continually(queue.take()).takeWhile(_.isDefined).flatten.foreach: command =>
          try command.run()
          catch case NonFatal(e) => Debug.trace(e)
      TmuxWindow(
        pane,
        tmux,
        command => queue.put(Some(command)),
        onClose = () =>
          queue.put(None)
          worker.join(TimeoutMillis),
      )

  /** Run `tmux` with `arguments`, which reach it as they are, without a shell. Its output
    * is a word or nothing, so it is read once the command has ended. */
  private def tmux(arguments: List[String]): Option[String] =
    try
      val builder = ProcessBuilder(("tmux" :: arguments)*)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
      Option(System.getProperty("user.home")).filter(_.nonEmpty).foreach(h => builder.directory(File(h)))
      val process = builder.start().nn
      process.getOutputStream.nn.close()
      Using.resource(process.getInputStream.nn): in =>
        if process.waitFor(TimeoutMillis, TimeUnit.MILLISECONDS) then
          Option.when(process.exitValue == 0)(String(in.readAllBytes(), UTF_8))
        else
          process.destroyForcibly()
          None
    catch
      case NonFatal(e) =>
        Debug.log(s"tmux ${arguments.headOption.getOrElse("")} failed: $e")
        None
