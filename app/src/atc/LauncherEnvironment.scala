package atc

import atc.platform.Platform

import java.nio.file.{Path, Paths}

/** Private environment protocol shared by the Windows wrapper and the JVM.
  * Keeping it here prevents Windows transport details from leaking into CLI,
  * sandbox, and child-process logic. */
private[atc] object LauncherEnvironment:
  private val Prefix = "ATC_INTERNAL_"
  val LibraryClasspath: String = Prefix + "LIB_CLASSPATH"

  private val WorkingDirectory = Prefix + "LAUNCH_CWD"
  private val ArgCount = Prefix + "ARG_COUNT"
  private val ArgPrefix = Prefix + "ARG_"
  private val EncodedArgSentinel = "x"
  private val MaxArguments = 10_000

  def isInternal(name: String): Boolean =
    name.regionMatches(true, 0, Prefix, 0, Prefix.length)

  /** Restore arguments carried through the Unicode Windows environment. Active on Windows only. */
  def arguments(
    argv: List[String],
    environment: String => Option[String],
    enabled: Boolean = Platform.isWindows,
  ): List[String] =
    if !enabled then argv
    else
      environment(ArgCount) match
        case None => argv
        case Some(rawCount) =>
          val count = rawCount.toIntOption.filter(n => n >= 0 && n <= MaxArguments).getOrElse(
            throw IllegalArgumentException(s"Invalid internal launcher argument count: $rawCount")
          )
          List.tabulate(count): index =>
            val encoded = environment(ArgPrefix + index).getOrElse(
              throw IllegalArgumentException(s"Windows launcher did not provide argument $index of $count")
            )
            if !encoded.startsWith(EncodedArgSentinel) then
              throw IllegalArgumentException(s"Windows launcher provided an invalid argument $index of $count")
            encoded.drop(EncodedArgSentinel.length)

  /** The user's launch directory. The Windows wrapper starts Java in the jar
    * directory so that it opens the jars by name, not through a legacy argv path. */
  def workingDirectory(
    environment: String => Option[String] = ProcessEnvironment.get,
    enabled: Boolean = Platform.isWindows,
  ): Path =
    Option.when(enabled)(environment(WorkingDirectory)).flatten
      .map(value => Paths.get(value).nn.toAbsolutePath.nn.normalize.nn)
      .getOrElse(Paths.get("").nn.toAbsolutePath.nn.normalize)
