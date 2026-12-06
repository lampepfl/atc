package atc

import atc.host.{CommandLine, Processes}
import atc.lib.ProcessResult
import atc.platform.Platform

import java.io.InputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Locale

/** A small child JVM used by process tests. Unlike `echo`, `cat`, `sort` and
  * `sleep`, it exists on every platform that can run the tests, and it reads and
  * writes UTF-8 with LF line endings. */
object TestProcess:
  private def write(text: String): Unit =
    System.out.write(text.getBytes(UTF_8))
    System.out.flush()

  private def writeErr(text: String): Unit =
    System.err.write(text.getBytes(UTF_8))
    System.err.flush()

  private def copy(in: InputStream): Unit =
    val buffer = new Array[Byte](8192)
    var count = in.read(buffer)
    while count >= 0 do
      if count > 0 then
        System.out.write(buffer, 0, count)
        System.out.flush()
      count = in.read(buffer)

  def main(args: Array[String]): Unit = args.toList match
    case "echo" :: rest => write(rest.mkString(" ") + "\n")
    case "unsorted" :: Nil => write("c\nb\na\n")
    case "pwd" :: Nil => write(Path.of("").toAbsolutePath.nn.normalize.nn.toString + "\n")
    case "env" :: name :: Nil => write(Option(System.getenv(name)).fold("<unset>")(_ => "<set>") + "\n")
    case "value" :: name :: Nil => write(Option(System.getenv(name)).getOrElse("<unset>") + "\n")
    case "cat" :: Nil => copy(System.in)
    case "cat" :: files => files.foreach(file => System.out.write(Files.readAllBytes(Path.of(file)).nn))
    case "upper" :: Nil =>
      val text = String(System.in.readAllBytes(), UTF_8)
      write(text.toUpperCase(Locale.ROOT))
    case "sort" :: Nil =>
      val text = String(System.in.readAllBytes(), UTF_8)
      text.linesIterator.toList.sorted.foreach(line => write(line + "\n"))
    case "fail" :: code :: rest =>
      if rest.nonEmpty then writeErr(rest.mkString(" ") + "\n")
      sys.exit(code.toInt)
    case "sleep" :: millis :: Nil => Thread.sleep(millis.toLong)
    case "stderr" :: chars :: Nil => writeErr("e" * chars.toInt)
    case other =>
      writeErr(s"bad TestProcess arguments: ${other.mkString(" ")}\n")
      sys.exit(64)

/** Builds command lines for [[TestProcess]] using the same injective rendering
  * as the host's process grammar. `pattern(mode)` permits that fixture mode and
  * any following arguments, without permitting every invocation of Java. */
object ProcessFixture:
  private val javaExecutable: String =
    Path.of(sys.props("java.home"), "bin", if Platform.isWindows then "java.exe" else "java").nn.toString
  private val classpath: String = sys.props("java.class.path").nn
  private val base: List[String] = javaCommand("atc.TestProcess", jvmArgs = List("-Dfile.encoding=UTF-8"))

  /** Build a `java` invocation targeting `mainClass` on the current test classpath. */
  def javaCommand(mainClass: String, args: List[String] = Nil, jvmArgs: List[String] = Nil): List[String] =
    (List(javaExecutable) ++ jvmArgs ++ List("-cp", classpath, mainClass)) ++ args

  def line(argv: String*): String = CommandLine.Stage(argv.toList).line

  /** The words of the first program of `command`. */
  def argv(command: String): List[String] = CommandLine.parsePipeline(command).stages.head.argv

  def command(mode: String, args: String*): String = line((base ++ (mode +: args))*)

  def pattern(mode: String): String = CommandLine.parsePipeline(command(mode)).stages.head.line

  /** Run one process to completion with [[Processes.run]]. */
  def run(pb: ProcessBuilder, name: String, timeoutMs: Long, live: Option[Processes.LiveOutput] = None): ProcessResult =
    Processes.run(List(pb), List(name), name, timeoutMs, live, "")
