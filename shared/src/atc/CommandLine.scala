package atc

/** What the server's command line and the terminal client's own look at it have in common. */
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
      "--client"
    )

  /** `--flag=value` as the two arguments it stands for. */
  def splitLongOption(arg: String): Option[(String, String)] =
    val eq = arg.indexOf('=')
    if eq > 2 && arg.startsWith("--") && FlagsWithValues(arg.substring(0, eq)) then
      Some((arg.substring(0, eq), arg.substring(eq + 1)))
    else None
