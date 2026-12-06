package atc.platform

import atc.ProcessEnvironment
import atc.platform.PlatformPath./

import java.io.{File, IOException}
import java.nio.file.{Files, Path}
import java.util.Locale
import scala.util.Try

/** Secure Windows executable lookup and launcher validation.
  *
  * Windows `CreateProcess` searches the current directory before `PATH`. That
  * would let a repository-local executable shadow a command the user permitted.
  * This resolver implements the safe lookup explicitly and honors `PATHEXT`.
  */
private[atc] object WindowsExecutable:
  private val DefaultExtensions = ".COM;.EXE;.BAT;.CMD"
  private val AllowAmbiguousCommands = "jdk.lang.Process.allowAmbiguousCommands"
  @volatile private var configured = false

  /** Disable OpenJDK's ambiguous legacy command/batch quoting on Windows. */
  def configureProcessRuntime(): Unit =
    if Platform.isWindows && (!configured || System.getProperty(AllowAmbiguousCommands) != "false") then
      System.setProperty(AllowAmbiguousCommands, "false")
      configured = true

  /** Resolve `argv.head` safely on Windows; other platforms pass `argv` through. */
  def resolve(
    argv: List[String],
    workingDir: Path,
    environment: collection.Map[String, String] = ProcessEnvironment.entries,
  ): List[String] =
    if !Platform.isWindows || argv.isEmpty then argv
    else
      configureProcessRuntime()
      val command = argv.head
      if command.isBlank || command == "." || command == ".." then
        throw IOException(s"Invalid executable name '$command'")
      PlatformPath.driveRelativeValidationError(command).foreach: reason =>
        throw IllegalArgumentException(s"Invalid executable path '$command': $reason")
      val extensions = environmentValue(environment, "PATHEXT").getOrElse(DefaultExtensions)
        .split(';').iterator.map(_.trim).filter(_.nonEmpty)
        .map: extension =>
          val dotted = if extension.startsWith(".") then extension else s".$extension"
          (dotted, dotted.toLowerCase(Locale.ROOT))
        .toList
      val raw = workingDir.getFileSystem.nn.getPath(command).nn
      val explicit = raw.isAbsolute || command.exists(char => char == '/' || char == '\\')
      val bases =
        if explicit then List(if raw.isAbsolute then raw else workingDir / raw)
        else pathBases(command, workingDir, environment)

      val resolved = bases.iterator.flatMap(candidates(_, extensions)).find(Files.isRegularFile(_))
      resolved match
        case None if explicit =>
          // Do not hand a missing relative path to ProcessBuilder: Win32 CreateProcessW resolves
          // relative program names against the parent JVM's OS CWD rather than `workingDir`.
          throw IOException(s"Executable '$command' does not exist in '$workingDir'")
        case None =>
          throw IOException(
            s"Executable '$command' was not found on PATH; on Windows ATC does not search the working directory for bare commands (use .\\$command explicitly)"
          )
        case Some(path) => validate(path, argv, command)

  private def environmentValue(environment: collection.Map[String, String], name: String): Option[String] =
    environment.collectFirst { case (key, value) if key.equalsIgnoreCase(name) => value }

  private def pathBases(
    command: String,
    workingDir: Path,
    environment: collection.Map[String, String],
  ): List[Path] =
    environmentValue(environment, "PATH").toList.flatMap(_.split(File.pathSeparatorChar))
      .map(_.trim).filter(_.nonEmpty)
      .flatMap: value =>
        // Empty and relative PATH entries mean "the current directory" on
        // Windows. Ignore them so they cannot restore cwd shadowing.
        val unquoted = value.stripPrefix("\"").stripSuffix("\"")
        Try(workingDir.getFileSystem.nn.getPath(unquoted).nn).toOption.filter(_.isAbsolute).map(_ / command)

  private def candidates(base: Path, extensions: List[(String, String)]): List[Path] =
    val name = Option(base.getFileName).fold("")(_.toString)
    if name.isEmpty then Nil
    else
      val exact = List(base)
      val lower = name.toLowerCase(Locale.ROOT)
      val hasKnownExtension = extensions.exists((_, lowerExt) => lower.endsWith(lowerExt))
      if hasKnownExtension then exact
      else extensions.map((extension, _) => base.resolveSibling(name + extension).nn) ++ exact

  private def validate(path: Path, argv: List[String], command: String): List[String] =
    val resolved = path.toString :: argv.tail
    val lower = Option(path.getFileName).fold("")(_.toString).toLowerCase(Locale.ROOT)
    if lower.endsWith(".cmd") || lower.endsWith(".bat") then
      if resolved.exists(_.exists(char => char == '%' || char == '!' || char == '\r' || char == '\n' || char == 0)) then
        throw IllegalArgumentException(
          s"Unsafe path or argument for Windows batch command '$command': %, ! and line breaks can be expanded by cmd.exe; invoke an explicitly permitted cmd.exe command if shell syntax is intended"
        )
    else if lower.contains('.') && !lower.endsWith(".exe") && !lower.endsWith(".com") then
      throw IllegalArgumentException(
        s"Windows cannot execute '$command' directly; invoke its interpreter explicitly (for example powershell.exe -File for .ps1)"
      )
    resolved
