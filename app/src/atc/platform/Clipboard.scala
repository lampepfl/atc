package atc.platform

import atc.{Debug, ProcessEnvironment}
import atc.llm.Images

import java.nio.charset.StandardCharsets.{UTF_16LE, UTF_8}
import java.nio.file.{Files, Path}
import java.util.{Base64, Locale}
import java.util.concurrent.TimeUnit
import scala.util.Using
import scala.util.control.NonFatal

/** Reads image data (or a copied image file path) from the OS clipboard using native platform
  * tools so headless terminals never initialize AWT or spawn a macOS Dock icon. */
private[atc] object Clipboard:
  private val TimeoutSeconds = 5L
  private val PreferredLinuxMimes = List("image/png", "image/jpeg", "image/webp", "image/gif", "image/bmp")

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

  private def readMac(): Either[String, ClipData] =
    val tmp = Files.createTempFile("atc-clip-", ".img").nn
    try
      // Keep the temp file owner-only when possible since clipboard screenshots may be sensitive.
      try OwnerOnlyFiles.replace(tmp, Array.emptyByteArray, keepPermissions = false)
      catch case NonFatal(_) => ()
      val script =
        """on run argv
          |  set outPath to POSIX file (item 1 of argv)
          |  set clipInfo to (clipboard info) as text
          |  if clipInfo contains "PNGf" then
          |    set imgData to the clipboard as «class PNGf»
          |    set f to open for access outPath with write permission
          |    set eof f to 0
          |    write imgData to f
          |    close access f
          |    return "bytes:png"
          |  else if clipInfo contains "JPEG" then
          |    set imgData to the clipboard as JPEG picture
          |    set f to open for access outPath with write permission
          |    set eof f to 0
          |    write imgData to f
          |    close access f
          |    return "bytes:jpeg"
          |  else if clipInfo contains "TIFF" then
          |    set imgData to the clipboard as TIFF picture
          |    set f to open for access outPath with write permission
          |    set eof f to 0
          |    write imgData to f
          |    close access f
          |    return "bytes:tiff"
          |  else
          |    try
          |      set filePath to POSIX path of (the clipboard as «class furl»)
          |      return "file:" & filePath
          |    on error
          |      return "none"
          |    end try
          |  end if
          |end run""".stripMargin
      runCommand(List("osascript", "-e", script, "--", tmp.toAbsolutePath.nn.toString)) match
        case Left(err) => Left(err)
        case Right(out) =>
          val result = String(out, UTF_8).trim
          if result.startsWith("bytes:") then
            val ext = result.stripPrefix("bytes:").trim
            val bytes = Using.resource(Files.newInputStream(tmp).nn)(_.readNBytes(Images.MaxRawInputBytes + 1).nn)
            if bytes.isEmpty then Left("No image in clipboard.")
            else if bytes.length > Images.MaxRawInputBytes then
              Left(s"Clipboard image exceeds the ${Images.formatBytes(Images.MaxRawInputBytes.toLong)} limit.")
            else Right(ClipData.Bytes(bytes, s"clipboard.$ext"))
          else if result.startsWith("file:") then
            val p = PlatformPath.parse(result.stripPrefix("file:").trim)
            if Images.hasImageExtension(p) && Files.isRegularFile(p) then Right(ClipData.FilePath(p))
            else Left("No image in clipboard.")
          else Left("No image in clipboard.")
    finally
      try Files.deleteIfExists(tmp)
      catch case NonFatal(_) => ()

  private def readWindows(): Either[String, ClipData] =
    val tmp = Files.createTempFile("atc-clip-", ".png").nn
    try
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
      runCommand(List("powershell.exe", "-NoProfile", "-NonInteractive", "-STA", "-EncodedCommand", encoded)) match
        case Left(err) => Left(err)
        case Right(out) =>
          val result = String(out, UTF_8).trim
          if result == "bytes:png" then
            val bytes = Using.resource(Files.newInputStream(tmp).nn)(_.readNBytes(Images.MaxRawInputBytes + 1).nn)
            if bytes.isEmpty then Left("No image in clipboard.")
            else if bytes.length > Images.MaxRawInputBytes then
              Left(s"Clipboard image exceeds the ${Images.formatBytes(Images.MaxRawInputBytes.toLong)} limit.")
            else Right(ClipData.Bytes(bytes, "clipboard.png"))
          else if result.startsWith("file:") then
            val p = PlatformPath.parse(result.stripPrefix("file:").trim)
            if Images.hasImageExtension(p) && Files.isRegularFile(p) then Right(ClipData.FilePath(p))
            else Left("No image in clipboard.")
          else Left("No image in clipboard.")
    finally
      try Files.deleteIfExists(tmp)
      catch case NonFatal(_) => ()

  private def readLinux(env: String => Option[String]): Either[String, ClipData] =
    val isWayland = env("WAYLAND_DISPLAY").exists(_.nonEmpty)
    val isX11 = env("DISPLAY").exists(_.nonEmpty)
    if !isWayland && !isX11 then
      Left("No graphical clipboard available (no DISPLAY or WAYLAND_DISPLAY); attach a file with /image <path>.")
    else if isWayland then
      readWayland().orElse(if isX11 then readX11()
      else Left("Install wl-paste to paste clipboard images, or use /image <path>."))
    else readX11()

  private def readWayland(): Either[String, ClipData] =
    runCommand(List("wl-paste", "--list-types")).flatMap: out =>
      val types = String(out, UTF_8).linesIterator.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).toSet
      PreferredLinuxMimes.find(types.contains) match
        case Some(mime) =>
          runCommand(List("wl-paste", "--no-newline", "--type", mime)).flatMap: bytes =>
            if bytes.isEmpty then Left("No image in clipboard.")
            else if bytes.length > Images.MaxRawInputBytes then
              Left(s"Clipboard image exceeds the ${Images.formatBytes(Images.MaxRawInputBytes.toLong)} limit.")
            else Right(ClipData.Bytes(bytes, s"clipboard.${mime.stripPrefix("image/")}"))
        case None if types.contains("text/uri-list") =>
          runCommand(List("wl-paste", "--no-newline", "--type", "text/uri-list")).flatMap(parseUriList)
        case None => Left("No image in clipboard.")

  private def readX11(): Either[String, ClipData] =
    runCommand(List("xclip", "-selection", "clipboard", "-t", "TARGETS", "-o")).flatMap: out =>
      val types = String(out, UTF_8).linesIterator.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).toSet
      PreferredLinuxMimes.find(types.contains) match
        case Some(mime) =>
          runCommand(List("xclip", "-selection", "clipboard", "-t", mime, "-o")).flatMap: bytes =>
            if bytes.isEmpty then Left("No image in clipboard.")
            else if bytes.length > Images.MaxRawInputBytes then
              Left(s"Clipboard image exceeds the ${Images.formatBytes(Images.MaxRawInputBytes.toLong)} limit.")
            else Right(ClipData.Bytes(bytes, s"clipboard.${mime.stripPrefix("image/")}"))
        case None if types.contains("text/uri-list") =>
          runCommand(List("xclip", "-selection", "clipboard", "-t", "text/uri-list", "-o")).flatMap(parseUriList)
        case None => Left("No image in clipboard.")

  private def parseUriList(raw: Array[Byte]): Either[String, ClipData] =
    val lines = String(raw, UTF_8).linesIterator.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).toList
    lines match
      case single :: Nil =>
        Images.parsePastedPaths(single, PlatformPath.userHome) match
          case Some(path :: Nil) => Right(ClipData.FilePath(path))
          case _ => Left("No image in clipboard.")
      case _ => Left("No image in clipboard.")

  private def runCommand(command: List[String]): Either[String, Array[Byte]] =
    try
      val home = PlatformPath.userHome
      val resolved = WindowsExecutable.resolve(command, home)
      val proc = ProcessBuilder(resolved*)
        .directory(home.toFile)
        .redirectInput(ProcessBuilder.Redirect.from(Platform.nullDevice))
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start().nn
      val bytes = Using.resource(proc.getInputStream.nn)(_.readNBytes(Images.MaxRawInputBytes + 1).nn)
      if !proc.waitFor(TimeoutSeconds, TimeUnit.SECONDS) then
        proc.destroyForcibly()
        Left("Reading the clipboard timed out.")
      else if proc.exitValue() != 0 then Left("No image in clipboard.")
      else Right(bytes)
    catch
      case NonFatal(e) =>
        Debug.log(s"clipboard command ${command.head} failed: ${Debug.message(e)}")
        Left(s"Could not read clipboard (${command.head} unavailable); attach a file with /image <path>.")
