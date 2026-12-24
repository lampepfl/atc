package atc

/** CLI option definitions shared between the server (`Cli`) and terminal client (`ClientOptions`). */
object CommandLine:
  val FlagsWithValues: Set[String] =
    Set(
      "-c",
      "--config",
      "-C",
      "--cwd",
      "-m",
      "--model",
      "-p",
      "--prompt",
      "-i",
      "--image",
      "--mode",
      "--output",
      "--client",
    )

  /** Split `--flag=value` into `(flag, value)` when `flag` is in [[FlagsWithValues]]. */
  def splitLongOption(arg: String): Option[(String, String)] =
    val eq = arg.indexOf('=')
    if eq > 2 && arg.startsWith("--") then
      val flag = arg.substring(0, eq)
      Option.when(FlagsWithValues(flag))((flag, arg.substring(eq + 1)))
    else None
