package atc.llm

import atc.{ProcessEnvironment, Threads}
import atc.concurrent.Locks.withLock
import atc.platform.{ProcessTree, WindowsExecutable}

import java.io.{IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Comparator
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Shared isolated subprocess lifecycle for CLI-backed model adapters (`claude`, `agy`):
  * empty temp directory with shutdown-hook cleanup, secret/override env scrubbing,
  * Windows executable resolution, bounded stderr ring buffer, and process-tree teardown. */
private[atc] object CliProcess:
  private val MaxStderrChars = 8000
  private val liveDirs = ConcurrentHashMap.newKeySet[Path]().nn

  private lazy val dirCleanupRegistered: Boolean =
    ProcessTree.onShutdown(() => liveDirs.asScala.toList.foreach(cleanupDir))
    true

  final class Handle(
    val input: OutputStream,
    val output: InputStream,
    val stop: () => Unit,
    val diagnostics: () => String,
    val directory: Path = Path.of(".").nn,
  )

  /** Start `command` in an isolated temporary directory whose name starts with `dirPrefix`.
    * `prepareDir` may write adapter-specific files (such as an agent definition) before launch. */
  def launch(
    dirPrefix: String,
    command: List[String],
    removedEnv: Set[String],
    extraEnv: Map[String, String],
    notFoundMessage: String,
    stderrThreadName: String,
    graceMs: Long = 200L,
    prepareDir: Path => Unit = _ => (),
  ): Handle =
    val _ = dirCleanupRegistered
    val dir = Files.createTempDirectory(dirPrefix).nn
    liveDirs.add(dir)
    val process =
      try
        prepareDir(dir)
        val builder = ProcessBuilder().directory(dir.toFile)
        val env = builder.environment().nn
        ProcessEnvironment.configureChild(env, removedEnv, extraEnv)
        // Windows would otherwise search ATC's working directory, the project, before PATH.
        try builder.command(WindowsExecutable.resolve(command, dir, env.asScala).asJava).nn.start().nn
        catch case e: IOException => throw IOException(notFoundMessage, e)
      catch
        case NonFatal(e) =>
          cleanupDir(dir)
          throw e
    ProcessTree.track(process)
    process.onExit().nn.thenRun: () =>
      ProcessTree.untrack(process)
      cleanupDir(dir)

    val errorsLock = ReentrantLock()
    val errors = StringBuilder()
    val drain = Threads.startVirtual(stderrThreadName): () =>
      try
        Using.resource(InputStreamReader(process.getErrorStream.nn, UTF_8)): in =>
          // A process can emit arbitrarily long lines. Bound each read as well as the retained tail.
          val buffer = new Array[Char](4096)
          var count = in.read(buffer)
          while count >= 0 do
            errorsLock.withLock:
              errors.appendAll(buffer, 0, count)
              if errors.length > MaxStderrChars then errors.delete(0, errors.length - MaxStderrChars)
            count = in.read(buffer)
      catch case NonFatal(_) => ()

    def stopProcess(): Unit =
      try process.getOutputStream.nn.close()
      catch case NonFatal(_) => ()
      ProcessTree.terminate(process, graceMs)
      ProcessTree.untrack(process)

    def readDiagnostics(): String =
      if process.isAlive then
        try process.waitFor(50, TimeUnit.MILLISECONDS)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
      if !process.isAlive then
        try drain.join(200)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
      errorsLock.withLock(errors.toString)

    Handle(
      process.getOutputStream.nn,
      process.getInputStream.nn,
      stopProcess,
      readDiagnostics,
      dir,
    )

  private def cleanupDir(dir: Path): Unit =
    liveDirs.remove(dir)
    try
      if Files.exists(dir) then
        Using.resource(Files.walk(dir).nn): walk =>
          walk.sorted(Comparator.reverseOrder()).nn.forEach: p =>
            try Files.deleteIfExists(p)
            catch case NonFatal(_) => ()
    catch case NonFatal(_) => ()
