package atc.checkpoint

import atc.Threads
import atc.platform.{Platform, PlatformPath, WindowsExecutable}

import java.io.InputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.Locale
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** `git` with the store as its directory and the project as its work tree; with `index`,
  * that file as its index instead of the store's. */
private[checkpoint] final class Git(gitDir: Path, workTree: Path, index: Option[Path] = None):
  private val prefix =
    List("git", s"--git-dir=$gitDir", s"--work-tree=$workTree", "-c", "core.fsmonitor=false") ++
      List("-c", "user.name=atc", "-c", "user.email=atc@localhost", "-c", "commit.gpgSign=false")
  private val environment = index.map(file => "GIT_INDEX_FILE" -> file.toString).toMap

  def apply(args: String*): Array[Byte] =
    Git.run(prefix ++ args, Array.emptyByteArray, Some(workTree), environment = environment).out

  def withInput(input: Array[Byte], args: String*): Array[Byte] =
    Git.run(prefix ++ args, input, Some(workTree), environment = environment).out

  def check(fail: Boolean, args: String*): Array[Byte] =
    Git.run(prefix ++ args, Array.emptyByteArray, Some(workTree), check = fail, environment = environment).out

private[checkpoint] object Git:
  final case class Result(exit: Int, out: Array[Byte], err: String)

  /** How long one git command may take. */
  private val TimeoutSeconds = 300L

  private def formatCommand(command: List[String]): String =
    command.filterNot(a => a.startsWith("--git-dir=") || a.startsWith("--work-tree=")).mkString(" ")

  /** Run a git command line. Resolves `git` via [[WindowsExecutable.resolve]] so Windows
    * never runs an untrusted `git.exe` in the project's working directory. Strips every
    * `GIT_` variable from the child environment and kills the process on timeout or interrupt. */
  def run(
    command: List[String],
    input: Array[Byte],
    cwd: Option[Path],
    check: Boolean = true,
    environment: Map[String, String] = Map.empty,
  ): Result =
    val resolved = WindowsExecutable.resolve(command, cwd.getOrElse(PlatformPath.userHome))
    val builder = ProcessBuilder(resolved.asJava)
    cwd.foreach(d => builder.directory(d.toFile))
    if input.isEmpty then builder.redirectInput(ProcessBuilder.Redirect.from(Platform.nullDevice))
    val variables = builder.environment().nn
    variables.keySet().nn.removeIf(_.toUpperCase(Locale.ROOT).startsWith("GIT_"))
    variables.put("GIT_TERMINAL_PROMPT", "0")
    environment.foreach((name, value) => variables.put(name, value))
    val process = builder.start().nn
    val out = drain(process.getInputStream.nn)
    val err = drain(process.getErrorStream.nn)
    if input.nonEmpty then
      Threads.startVirtual("atc-git-stdin"): () =>
        try Using.resource(process.getOutputStream.nn)(_.write(input))
        catch case NonFatal(_) => ()
    val finished =
      try process.waitFor(TimeoutSeconds, TimeUnit.SECONDS)
      catch
        case e: InterruptedException =>
          process.destroyForcibly()
          Thread.currentThread().interrupt()
          throw e
    if !finished then
      process.destroyForcibly()
      throw IllegalStateException(s"${formatCommand(command)} did not finish in $TimeoutSeconds s")
    val result = Result(process.exitValue, out(), String(err(), UTF_8).trim)
    if check && result.exit != 0 then
      throw IllegalStateException(s"${formatCommand(command)} failed (${result.exit}): ${result.err.take(500)}")
    result

  /** Read `stream` to its end on a virtual thread; the returned function waits for the bytes. */
  private def drain(stream: InputStream): () => Array[Byte] =
    val bytes = AtomicReference(Array.emptyByteArray)
    val thread = Threads.startVirtual("atc-git-drain"): () =>
      try bytes.set(Using.resource(stream)(_.readAllBytes().nn))
      catch case NonFatal(_) => ()
    () =>
      try thread.join()
      catch case _: InterruptedException => Thread.currentThread().interrupt()
      bytes.get().nn
