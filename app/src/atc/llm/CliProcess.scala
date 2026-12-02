package atc.llm

import atc.{LauncherEnvironment, Threads}
import atc.config.KeyBindings
import atc.platform.WindowsExecutable

import java.io.{BufferedReader, IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Comparator
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Shared isolated subprocess lifecycle for CLI-backed model adapters (`claude`, `agy`):
  * empty temp directory with shutdown-hook cleanup, secret/override env scrubbing,
  * Windows executable resolution, bounded stderr ring buffer, and process-tree teardown. */
private[llm] object CliProcess:
  private val MaxStderrChars = 8000
  private val liveDirs = ConcurrentHashMap.newKeySet[Path]().nn
  private val liveProcesses = ConcurrentHashMap.newKeySet[java.lang.Process]().nn

  private lazy val shutdownHookInstalled: Boolean =
    try
      Runtime.getRuntime.nn.addShutdownHook(Thread(() =>
        liveProcesses.asScala.toList.foreach(forceKillTree)
        liveDirs.asScala.toList.foreach(cleanupDir)
      ))
    catch case _: IllegalStateException => ()
    true

  final class Handle(
    val input: OutputStream,
    val output: InputStream,
    val directory: Path,
    val stop: () => Unit,
    val diagnostics: () => String,
  )

  /** Start `command` in an isolated temporary directory whose name starts with `dirPrefix`.
    * `prepareDir` may write adapter-specific files (such as an agent definition) before launch. */
  def launch(
    dirPrefix: String,
    command: List[String],
    removedEnv: Seq[String],
    extraEnv: Map[String, String],
    notFoundMessage: String,
    stderrThreadName: String,
    graceMs: Long = 200L,
    prepareDir: Path => Unit = _ => (),
  ): Handle =
    val _ = shutdownHookInstalled
    val dir = Files.createTempDirectory(dirPrefix).nn
    liveDirs.add(dir)
    val process =
      try
        prepareDir(dir)
        val builder = ProcessBuilder().directory(dir.toFile)
        val env = builder.environment().nn
        env.keySet().nn.removeIf(LauncherEnvironment.isInternal)
        (removedEnv ++ KeyBindings.KnownSecretVariables).foreach(env.remove)
        extraEnv.foreach((k, v) => env.put(k, v))
        // Windows would otherwise search ATC's working directory, the project, before PATH.
        try builder.command(WindowsExecutable.resolve(command, dir).asJava).nn.start().nn
        catch case e: IOException => throw IOException(notFoundMessage, e)
      catch
        case NonFatal(e) =>
          cleanupDir(dir)
          throw e
    liveProcesses.add(process)
    process.onExit().nn.thenRun { () =>
      liveProcesses.remove(process)
      cleanupDir(dir)
    }

    val errors = StringBuilder()
    val drain = Threads.daemon(stderrThreadName): () =>
      try
        Using.resource(BufferedReader(InputStreamReader(process.getErrorStream.nn, UTF_8))): in =>
          Iterator.continually(in.readLine()).takeWhile(_ != null).foreach: line =>
            errors.synchronized:
              errors.append(line.nn).append('\n')
              if errors.length > MaxStderrChars then errors.delete(0, errors.length - MaxStderrChars)
      catch case NonFatal(_) => ()
    drain.start()

    def stopProcess(): Unit =
      try process.getOutputStream.nn.close()
      catch case NonFatal(_) => ()
      val children = snapshotDescendants(process)
      children.reverse.foreach(destroyQuietly)
      process.destroy()
      val exited =
        try process.waitFor(graceMs, TimeUnit.MILLISECONDS)
        catch
          case _: InterruptedException =>
            Thread.currentThread().interrupt()
            false
      val remaining = (children ++ snapshotDescendants(process)).distinct
      remaining.reverse.filter(_.isAlive).foreach(destroyForciblyQuietly)
      if !exited || process.isAlive then process.destroyForcibly()
      liveProcesses.remove(process)
      ()

    def readDiagnostics(): String =
      if process.isAlive then
        try process.waitFor(50, TimeUnit.MILLISECONDS)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
      if !process.isAlive then
        try drain.join(200)
        catch case _: InterruptedException => Thread.currentThread().interrupt()
      errors.synchronized(errors.toString)

    Handle(
      process.getOutputStream.nn,
      process.getInputStream.nn,
      dir,
      stopProcess,
      readDiagnostics,
    )

  private def snapshotDescendants(process: java.lang.Process): List[ProcessHandle] =
    try Using.resource(process.descendants().nn)(_.iterator().nn.asScala.toList)
    catch case NonFatal(_) => Nil

  private def destroyQuietly(h: ProcessHandle): Unit =
    try { h.destroy(); () }
    catch case NonFatal(_) => ()

  private def destroyForciblyQuietly(h: ProcessHandle): Unit =
    try { h.destroyForcibly(); () }
    catch case NonFatal(_) => ()

  private def forceKillTree(process: java.lang.Process): Unit =
    liveProcesses.remove(process)
    snapshotDescendants(process).reverse.filter(_.isAlive).foreach(destroyForciblyQuietly)
    if process.isAlive then process.destroyForcibly()
    ()

  private def cleanupDir(dir: Path): Unit =
    liveDirs.remove(dir)
    try
      if Files.exists(dir) then
        Using.resource(Files.walk(dir).nn): walk =>
          walk.sorted(Comparator.reverseOrder()).nn.forEach: p =>
            try Files.deleteIfExists(p)
            catch case NonFatal(_) => ()
    catch case NonFatal(_) => ()
