package atc.platform

import atc.{Debug, ProcessEnvironment, Threads}
import atc.llm.Images

import java.nio.charset.StandardCharsets.{UTF_16LE, UTF_8}
import java.nio.file.{Files, Path}
import java.util.{Base64, Locale}
import java.util.concurrent.{ExecutionException, FutureTask, TimeUnit, TimeoutException}
import scala.util.Using
import scala.util.control.NonFatal

/** Reads image data (or a copied image file path) from the OS clipboard using native platform
  * tools so headless terminals never initialize AWT or spawn a macOS Dock icon. */
private[atc] object Clipboard:
  private val TimeoutMillis = 5_000L
  private val PreferredLinuxMimes = List("image/png", "image/jpeg", "image/webp", "image/gif", "image/bmp")

  private def sizeLimitError(maxBytes: Int = Images.MaxRawInputBytes): String =
    s"Clipboard image exceeds the ${Images.formatBytes(maxBytes.toLong)} limit."

  enum ClipData:
    /** Raw image bytes copied directly (e.g. a screenshot). */
    case Bytes(data: Array[Byte], label: String)
    /** A local file path copied from Finder / Explorer / file manager. */
    case FilePath(path: Path)

  /** Attempt to read an image from the system clipboard.
    * Returns `Right(ClipData)` on success or `Left(message)` explaining why none was available. */
  def readImage(env: String => Option[String] = ProcessEnvironment.get): Either[String, ClipData] =
    if Platform.isMac then readMac()
    else if Platform.isWindows then readWindows()
    else readLinux(env)

  private val MacScript: String =
    """on writeImage(imgData, outPath, kind)
      |  set f to open for access outPath with write permission
      |  try
      |    set eof f to 0
      |    write imgData to f
      |  on error errMsg number errNum
      |    close access f
      |    error errMsg number errNum
      |  end try
      |  close access f
      |  return "bytes:" & kind
      |end writeImage
      |on run argv
      |  set outPath to POSIX file (item 1 of argv)
      |  set clipInfo to (clipboard info) as text
      |  if clipInfo contains "PNGf" then
      |    return my writeImage(the clipboard as «class PNGf», outPath, "png")
      |  else if clipInfo contains "JPEG" then
      |    return my writeImage(the clipboard as JPEG picture, outPath, "jpeg")
      |  else if clipInfo contains "TIFF" then
      |    return my writeImage(the clipboard as TIFF picture, outPath, "tiff")
      |  else
      |    try
      |      set filePath to POSIX path of (the clipboard as «class furl»)
      |      return "file:" & filePath
      |    on error
      |      return "none"
      |    end try
      |  end if
      |end run""".stripMargin

  private def readMac(): Either[String, ClipData] =
    readTempResult(".img")(tmp => List("osascript", "-e", MacScript, "--", tmp.toAbsolutePath.nn.toString))

  private def readWindows(): Either[String, ClipData] =
    readTempResult(".png"): tmp =>
      val escaped = tmp.toAbsolutePath.nn.toString.replace("'", "''")
      val script =
        s"""Add-Type -AssemblyName System.Windows.Forms
           |Add-Type -AssemblyName System.Drawing
           |if ([System.Windows.Forms.Clipboard]::ContainsImage()) {
           |  $$img = [System.Windows.Forms.Clipboard]::GetImage()
           |  $$img.Save('$escaped', [System.Drawing.Imaging.ImageFormat]::Png)
           |  $$img.Dispose()
           |  Write-Output 'bytes:png'
           |} elseif ([System.Windows.Forms.Clipboard]::ContainsFileDropList()) {
           |  $$files = [System.Windows.Forms.Clipboard]::GetFileDropList()
           |  if ($$files.Count -eq 1) {
           |    Write-Output ('file:' + $$files[0])
           |  } else {
           |    Write-Output 'none'
           |  }
           |} else {
           |  Write-Output 'none'
           |}""".stripMargin
      val encoded = Base64.getEncoder.nn.encodeToString(script.getBytes(UTF_16LE)).nn
      List("powershell.exe", "-NoProfile", "-NonInteractive", "-STA", "-EncodedCommand", encoded)

  private def readTempResult(suffix: String)(commandFor: Path => List[String]): Either[String, ClipData] =
    // `Files.createTempFile` already creates owner-only (`0600`) files on POSIX.
    val tmp = Files.createTempFile("atc-clip-", suffix).nn
    try
      runCommand(commandFor(tmp)).flatMap: out =>
        val result = String(out, UTF_8).trim
        if result.startsWith("bytes:") then
          val ext = result.stripPrefix("bytes:").trim
          val label = if ext.nonEmpty then s"clipboard.$ext" else "clipboard.png"
          val bytes = Using.resource(Files.newInputStream(tmp).nn)(_.readNBytes(Images.MaxRawInputBytes + 1).nn)
          validateBytes(bytes, label)
        else if result.startsWith("file:") then
          val p = PlatformPath.parse(result.stripPrefix("file:").trim)
          if Images.hasImageExtension(p) && Files.isRegularFile(p) then Right(ClipData.FilePath(p))
          else Left("No image in clipboard.")
        else Left("No image in clipboard.")
    finally
      try Files.deleteIfExists(tmp)
      catch case NonFatal(_) => ()

  private final case class ToolFailure(message: String, unavailable: Boolean = false)

  private def readLinux(env: String => Option[String]): Either[String, ClipData] =
    val isWayland = env("WAYLAND_DISPLAY").exists(_.nonEmpty)
    val isX11 = env("DISPLAY").exists(_.nonEmpty)
    if !isWayland && !isX11 then
      Left("No graphical clipboard available (no DISPLAY or WAYLAND_DISPLAY); attach a file with /image <path>.")
    else if isWayland then
      readWayland() match
        case Right(data) => Right(data)
        case Left(fail) if fail.unavailable =>
          if isX11 then readX11().left.map(_.message)
          else Left("Install wl-paste to paste clipboard images, or use /image <path>.")
        case Left(fail) => Left(fail.message)
    else readX11().left.map(_.message)

  private def readWayland(): Either[ToolFailure, ClipData] =
    readLinuxTool(List("wl-paste", "--list-types"), t => List("wl-paste", "--no-newline", "--type", t))

  private def readX11(): Either[ToolFailure, ClipData] =
    readLinuxTool(
      List("xclip", "-selection", "clipboard", "-t", "TARGETS", "-o"),
      t => List("xclip", "-selection", "clipboard", "-t", t, "-o"),
    )

  private def readLinuxTool(
    listCmd: List[String],
    readTypeCmd: String => List[String],
  ): Either[ToolFailure, ClipData] =
    runCommandResult(listCmd).flatMap: out =>
      val types = String(out, UTF_8).linesIterator.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).toSet
      PreferredLinuxMimes.find(types.contains) match
        case Some(mime) =>
          runCommandResult(readTypeCmd(mime))
            .flatMap(validateBytes(_, s"clipboard.${mime.stripPrefix("image/")}").left.map(ToolFailure(_)))
        case None if types.contains("text/uri-list") =>
          runCommandResult(readTypeCmd("text/uri-list")).flatMap(parseUriList(_).left.map(ToolFailure(_)))
        case None => Left(ToolFailure("No image in clipboard."))

  private def validateBytes(bytes: Array[Byte], label: String): Either[String, ClipData] =
    if bytes.isEmpty then Left("No image in clipboard.")
    else if bytes.length > Images.MaxRawInputBytes then Left(sizeLimitError())
    else Right(ClipData.Bytes(bytes, label))

  private def parseUriList(raw: Array[Byte]): Either[String, ClipData] =
    val lines = String(raw, UTF_8).linesIterator.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).toList
    lines match
      case single :: Nil =>
        Images.parsePastedPaths(single, PlatformPath.userHome) match
          case Some(path :: Nil) => Right(ClipData.FilePath(path))
          case _ => Left("No image in clipboard.")
      case _ => Left("No image in clipboard.")

  private[platform] def runCommand(
    command: List[String],
    timeoutMillis: Long = TimeoutMillis,
    maxBytes: Int = Images.MaxRawInputBytes,
  ): Either[String, Array[Byte]] =
    runCommandResult(command, timeoutMillis, maxBytes).left.map(_.message)

  private def runCommandResult(
    command: List[String],
    timeoutMillis: Long = TimeoutMillis,
    maxBytes: Int = Images.MaxRawInputBytes,
  ): Either[ToolFailure, Array[Byte]] =
    var proc: Process | Null = null
    try
      val home = PlatformPath.userHome
      val resolved = WindowsExecutable.resolve(command, home)
      val started = ProcessBuilder(resolved*)
        .directory(home.toFile)
        .redirectInput(ProcessBuilder.Redirect.from(Platform.nullDevice))
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start().nn
      proc = started
      val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(timeoutMillis)
      val readTask = FutureTask[Array[Byte]](() =>
        Using.resource(started.getInputStream.nn)(_.readNBytes(maxBytes + 1).nn)
      )
      Threads.startVirtual("atc-clipboard-read")(readTask)
      val readOutcome: Either[ToolFailure, Array[Byte]] =
        try Right(readTask.get(timeoutMillis, TimeUnit.MILLISECONDS).nn)
        catch
          case _: TimeoutException =>
            started.destroyForcibly()
            readTask.cancel(true)
            Left(ToolFailure("Reading the clipboard timed out."))
          case _: InterruptedException =>
            started.destroyForcibly()
            readTask.cancel(true)
            Thread.currentThread().interrupt()
            Left(ToolFailure("Reading the clipboard was interrupted."))
          case e: ExecutionException =>
            started.destroyForcibly()
            throw Option(e.getCause).getOrElse(e)
      readOutcome.flatMap: bytes =>
        // Check the size limit before inspecting exitValue(): closing stdout early after reading
        // `maxBytes + 1` bytes can cause the writer to exit with SIGPIPE (non-zero).
        if bytes.length > maxBytes then
          started.destroyForcibly()
          Left(ToolFailure(sizeLimitError(maxBytes)))
        else
          val remainingMs = TimeUnit.NANOSECONDS.toMillis(deadline - System.nanoTime()).max(0L)
          if !started.waitFor(remainingMs, TimeUnit.MILLISECONDS) then
            started.destroyForcibly()
            Left(ToolFailure("Reading the clipboard timed out."))
          else if started.exitValue() != 0 then Left(ToolFailure("No image in clipboard."))
          else Right(bytes)
    catch
      case _: InterruptedException =>
        val p = proc
        if p != null then p.destroyForcibly()
        Thread.currentThread().interrupt()
        Left(ToolFailure("Reading the clipboard was interrupted."))
      case NonFatal(e) =>
        val p = proc
        if p != null then p.destroyForcibly()
        Debug.log(s"clipboard command ${command.head} failed: ${Debug.message(e)}")
        Left(ToolFailure(
          s"Could not read clipboard (${command.head} unavailable); attach a file with /image <path>.",
          unavailable = true,
        ))
