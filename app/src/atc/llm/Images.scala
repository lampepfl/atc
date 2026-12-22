package atc.llm

import atc.TextFiles
import atc.platform.{Platform, PlatformPath}
import atc.platform.PlatformPath./

import java.awt.{Color, RenderingHints}
import java.awt.image.BufferedImage
import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.net.{URI, URLDecoder}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.util.{Base64, Locale}
import javax.imageio.{IIOImage, ImageIO, ImageWriteParam}
import javax.imageio.stream.ImageInputStream
import scala.util.Using
import scala.util.control.NonFatal

/** Validates, inspects, auto-resizes, and base64-encodes images for vision-capable LLM providers.
  *
  * Always detects image formats from magic bytes rather than trusting file extensions or declared
  * MIME types, checks pixel dimensions before decoding to defend against decompression bombs, and
  * keeps encoded payloads safely below every provider's per-image size and dimension limits. */
private[atc] object Images:
  /** Largest raw image file or payload read into memory before resizing (25 MiB). */
  val MaxRawInputBytes: Int = 25 * 1024 * 1024

  /** Largest encoded binary image kept in an [[ImageInput]] (~3.57 MiB -> <= 5 MB base64,
    * staying below Anthropic's 5 MB base64 image limit as well as OpenAI/Gemini limits). */
  val MaxBinaryBytes: Int = 3_750_000

  /** Maximum long-edge pixel dimension before proportional downscaling. */
  val MaxDimension: Int = 1568

  /** Maximum decoded pixel count (8000x8000) before refusing as a decompression bomb. */
  val MaxPixels: Long = 64_000_000L

  /** Maximum number of images attached to one user message or tool evaluation. */
  val MaxImagesPerMessage: Int = 10

  /** MIME types universally accepted on the wire by all supported vision providers. */
  val SupportedWireMediaTypes: Set[String] = Set("image/png", "image/jpeg", "image/gif", "image/webp")

  /** File extensions recognized for drag-and-drop path auto-detection. */
  val ImageExtensions: Set[String] = Set("png", "jpg", "jpeg", "gif", "webp", "bmp", "tif", "tiff")

  private val JpegQualities: List[Float] = List(0.85f, 0.75f, 0.60f)

  private def ensureHeadless(): Unit =
    if System.getProperty("java.awt.headless") == null then
      System.setProperty("java.awt.headless", "true")
      ()

  /** Detect image MIME type from magic bytes; `None` if unrecognized. */
  def detectMediaType(bytes: Array[Byte]): Option[String] =
    if bytes.length >= 8 &&
      bytes(0) == 0x89.toByte && bytes(1) == 0x50 && bytes(2) == 0x4e && bytes(3) == 0x47 &&
      bytes(4) == 0x0d && bytes(5) == 0x0a && bytes(6) == 0x1a && bytes(7) == 0x0a
    then Some("image/png")
    else if bytes.length >= 3 && bytes(0) == 0xff.toByte && bytes(1) == 0xd8.toByte && bytes(2) == 0xff.toByte then
      Some("image/jpeg")
    else if bytes.length >= 6 &&
      bytes(0) == 'G' && bytes(1) == 'I' && bytes(2) == 'F' && bytes(3) == '8' &&
      (bytes(4) == '7' || bytes(4) == '9') && bytes(5) == 'a'
    then Some("image/gif")
    else if bytes.length >= 12 &&
      bytes(0) == 'R' && bytes(1) == 'I' && bytes(2) == 'F' && bytes(3) == 'F' &&
      bytes(8) == 'W' && bytes(9) == 'E' && bytes(10) == 'B' && bytes(11) == 'P'
    then Some("image/webp")
    else if bytes.length >= 2 && bytes(0) == 'B' && bytes(1) == 'M' then Some("image/bmp")
    else if bytes.length >= 4 &&
      ((bytes(0) == 'I' && bytes(1) == 'I' && bytes(2) == 42 && bytes(3) == 0) ||
        (bytes(0) == 'M' && bytes(1) == 'M' && bytes(2) == 0 && bytes(3) == 42))
    then Some("image/tiff")
    else None

  /** Read and prepare an image file from disk. Refuses non-regular files (directories, FIFOs,
    * devices) and files larger than [[MaxRawInputBytes]]. */
  def fromFile(path: Path, label: String = ""): ImageInput =
    val attrs = Files.readAttributes(path, classOf[BasicFileAttributes]).nn
    if !attrs.isRegularFile then
      throw IllegalArgumentException(s"Image path is not a regular file: ${PlatformPath.display(path)}")
    if attrs.size() > MaxRawInputBytes then
      throw IllegalArgumentException(
        s"Image '${effectiveLabel(path, label)}' is too large (${formatBytes(attrs.size())}; limit is ${formatBytes(MaxRawInputBytes.toLong)})"
      )
    val bytes = Using.resource(Files.newInputStream(path).nn)(_.readNBytes(MaxRawInputBytes + 1).nn)
    if bytes.length > MaxRawInputBytes then
      throw IllegalArgumentException(
        s"Image '${effectiveLabel(path, label)}' exceeds the ${formatBytes(MaxRawInputBytes.toLong)} raw input limit"
      )
    prepare(bytes, effectiveLabel(path, label))

  private def effectiveLabel(path: Path, label: String): String =
    val trimmed = label.trim
    if trimmed.nonEmpty then trimmed
    else Option(path.getFileName).map(_.toString).getOrElse(PlatformPath.display(path))

  /** Decode a base64 string or `data:<mime>;base64,<data>` URI and prepare the image.
    * Rejects oversized payloads before decoding and validates actual magic bytes. */
  def fromBase64(data: String, label: String = ""): ImageInput =
    val raw = data.trim
    val payload =
      if raw.regionMatches(true, 0, "data:", 0, 5) then
        val comma = raw.indexOf(',')
        if comma < 0 then throw IllegalArgumentException("Invalid data URI: missing ',' separator")
        val header = raw.substring(5, comma).nn
        if !header.toLowerCase(Locale.ROOT).endsWith(";base64") then
          throw IllegalArgumentException("Image data URI must be base64-encoded")
        raw.substring(comma + 1).nn
      else raw
    val maxBase64Chars = (MaxRawInputBytes.toLong * 4L / 3L) + 256L
    if payload.length.toLong > maxBase64Chars then
      throw IllegalArgumentException(
        s"Image payload exceeds the ${formatBytes(MaxRawInputBytes.toLong)} raw input limit"
      )
    val bytes =
      try Base64.getMimeDecoder.nn.decode(payload).nn
      catch
        case e: IllegalArgumentException =>
          throw IllegalArgumentException(s"Invalid base64 image data: ${Option(e.getMessage).getOrElse("malformed")}")
    if bytes.length > MaxRawInputBytes then
      throw IllegalArgumentException(
        s"Image exceeds the ${formatBytes(MaxRawInputBytes.toLong)} raw input limit"
      )
    prepare(bytes, label)

  /** Validate, auto-resize/compress if necessary, and encode raw image bytes into an [[ImageInput]]. */
  def prepare(bytes: Array[Byte], label: String = ""): ImageInput =
    if bytes.isEmpty then throw IllegalArgumentException("Image data is empty")
    if bytes.length > MaxRawInputBytes then
      throw IllegalArgumentException(
        s"Image exceeds the ${formatBytes(MaxRawInputBytes.toLong)} raw input limit"
      )
    val cleanLabel = sanitizeLabel(label)
    val detected = detectMediaType(bytes).getOrElse(
      throw IllegalArgumentException(
        "Unsupported image format (expected PNG, JPEG, GIF, WebP, BMP, or TIFF)"
      )
    )
    if detected == "image/webp" then prepareWebp(bytes, cleanLabel)
    else prepareWithImageIO(bytes, detected, cleanLabel)

  private def prepareWebp(bytes: Array[Byte], label: String): ImageInput =
    val (w, h) = webpDimensions(bytes).getOrElse((0, 0))
    if w > 0 && h > 0 && w.toLong * h.toLong > MaxPixels then
      throw IllegalArgumentException(s"Image dimensions (${w}x${h}) exceed the maximum pixel limit")
    if bytes.length > MaxBinaryBytes then
      throw IllegalArgumentException(
        s"WebP image (${formatBytes(bytes.length.toLong)}) exceeds the ${formatBytes(MaxBinaryBytes.toLong)} limit and cannot be re-encoded automatically; convert to PNG or JPEG first"
      )
    ImageInput(
      mediaType = "image/webp",
      data = Base64.getEncoder.nn.encodeToString(bytes).nn,
      label = label,
      width = w,
      height = h,
      byteSize = bytes.length,
    )

  private def prepareWithImageIO(bytes: Array[Byte], detected: String, label: String): ImageInput =
    ensureHeadless()
    val (w, h, decodedOpt) = probeAndMaybeDecode(bytes, detected)
    decodedOpt match
      case None =>
        // Already a supported wire format within dimension and byte limits: keep original bytes verbatim.
        ImageInput(
          mediaType = detected,
          data = Base64.getEncoder.nn.encodeToString(bytes).nn,
          label = label,
          width = w,
          height = h,
          byteSize = bytes.length,
        )
      case Some(original) =>
        val scaled = scaleToFit(original, MaxDimension)
        val (outMedia, outBytes, outW, outH) = compress(scaled, preferPng = detected != "image/jpeg")
        ImageInput(
          mediaType = outMedia,
          data = Base64.getEncoder.nn.encodeToString(outBytes).nn,
          label = label,
          width = outW,
          height = outH,
          byteSize = outBytes.length,
        )

  /** Inspect dimensions before allocating pixel buffers. Returns `(w, h, None)` when the original
    * bytes can be sent verbatim without re-encoding, or `(w, h, Some(img))` when transcoding,
    * resizing, or compression is required. */
  private def probeAndMaybeDecode(bytes: Array[Byte], detected: String): (Int, Int, Option[BufferedImage]) =
    val iis: ImageInputStream | Null = ImageIO.createImageInputStream(ByteArrayInputStream(bytes))
    if iis == null then throw IllegalArgumentException(s"Could not decode $detected image")
    Using.resource(iis): stream =>
      val readers = ImageIO.getImageReaders(stream).nn
      if !readers.hasNext then throw IllegalArgumentException(s"No decoder available for $detected image")
      val reader = readers.next().nn
      try
        reader.setInput(stream, true, true)
        val w = reader.getWidth(0)
        val h = reader.getHeight(0)
        if w <= 0 || h <= 0 then throw IllegalArgumentException("Image has invalid dimensions")
        if w.toLong * h.toLong > MaxPixels then
          throw IllegalArgumentException(s"Image dimensions (${w}x${h}) exceed the maximum pixel limit")
        val keepVerbatim =
          SupportedWireMediaTypes.contains(detected) &&
            w <= MaxDimension && h <= MaxDimension &&
            bytes.length <= MaxBinaryBytes
        if keepVerbatim then (w, h, None)
        else
          val img: BufferedImage | Null = reader.read(0)
          if img == null then throw IllegalArgumentException(s"Could not decode $detected image")
          (w, h, Some(img))
      finally reader.dispose()

  private def scaleToFit(img: BufferedImage, maxEdge: Int): BufferedImage =
    val w = img.getWidth
    val h = img.getHeight
    val longest = w.max(h)
    if longest <= maxEdge then img
    else
      val scale = maxEdge.toDouble / longest.toDouble
      val newW = (w * scale).round.toInt.max(1)
      val newH = (h * scale).round.toInt.max(1)
      val imageType =
        if img.getColorModel.nn.hasAlpha then BufferedImage.TYPE_INT_ARGB else BufferedImage.TYPE_INT_RGB
      val out = BufferedImage(newW, newH, imageType)
      val g = out.createGraphics().nn
      try
        g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC)
        g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY)
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
        g.drawImage(img, 0, 0, newW, newH, null)
      finally g.dispose()
      out

  private def flattenAlpha(img: BufferedImage): BufferedImage =
    if !img.getColorModel.nn.hasAlpha && img.getType == BufferedImage.TYPE_INT_RGB then img
    else
      val out = BufferedImage(img.getWidth, img.getHeight, BufferedImage.TYPE_INT_RGB)
      val g = out.createGraphics().nn
      try
        g.setColor(Color.WHITE)
        g.fillRect(0, 0, img.getWidth, img.getHeight)
        g.drawImage(img, 0, 0, null)
      finally g.dispose()
      out

  private def encodePng(img: BufferedImage): Array[Byte] =
    val baos = ByteArrayOutputStream()
    if !ImageIO.write(img, "png", baos) then throw IllegalStateException("PNG image encoder unavailable")
    baos.toByteArray.nn

  private def encodeJpeg(rgb: BufferedImage, quality: Float): Array[Byte] =
    val baos = ByteArrayOutputStream()
    val writers = ImageIO.getImageWritersByFormatName("jpeg").nn
    if !writers.hasNext then throw IllegalStateException("JPEG image encoder unavailable")
    val writer = writers.next().nn
    try
      val ios = ImageIO.createImageOutputStream(baos).nn
      Using.resource(ios): out =>
        writer.setOutput(out)
        val param = writer.getDefaultWriteParam.nn
        if param.canWriteCompressed then
          param.setCompressionMode(ImageWriteParam.MODE_EXPLICIT)
          param.setCompressionQuality(quality)
        writer.write(null, IIOImage(rgb, null, null), param)
      baos.toByteArray.nn
    finally writer.dispose()

  /** Encode `img` within [[MaxBinaryBytes]], preferring PNG for lossless sources when small enough
    * and falling back to JPEG compression and progressive downscaling when needed. */
  private def compress(img: BufferedImage, preferPng: Boolean): (String, Array[Byte], Int, Int) =
    val pngAttempt = Option.when(preferPng)(encodePng(img)).filter(_.length <= MaxBinaryBytes)
      .map(bytes => ("image/png", bytes, img.getWidth, img.getHeight))
    pngAttempt.getOrElse:
      var current = flattenAlpha(img)
      var attempts = 0
      var encoded: Option[(String, Array[Byte], Int, Int)] = None
      while attempts < 5 && encoded.isEmpty do
        encoded = JpegQualities.iterator
          .map(q => encodeJpeg(current, q))
          .find(_.length <= MaxBinaryBytes)
          .map(bytes => ("image/jpeg", bytes, current.getWidth, current.getHeight))
        if encoded.isEmpty then
          val nextEdge = (current.getWidth.max(current.getHeight) * 3 / 4).max(256)
          if nextEdge >= current.getWidth.max(current.getHeight) then attempts = 5
          else
            current = flattenAlpha(scaleToFit(current, nextEdge))
            attempts += 1
      encoded.getOrElse(
        throw IllegalArgumentException(
          s"Could not compress image under the ${formatBytes(MaxBinaryBytes.toLong)} limit"
        )
      )

  /** Parse width and height from a WebP container (`VP8 `, `VP8L`, or `VP8X` chunk). */
  private[llm] def webpDimensions(bytes: Array[Byte]): Option[(Int, Int)] =
    def u8(i: Int): Int = bytes(i) & 0xff
    def u16le(i: Int): Int = u8(i) | (u8(i + 1) << 8)
    def u24le(i: Int): Int = u8(i) | (u8(i + 1) << 8) | (u8(i + 2) << 16)
    if bytes.length < 25 then None
    else
      val chunk = String(bytes, 12, 4, UTF_8)
      chunk match
        case "VP8X" if bytes.length >= 30 =>
          val w = u24le(24) + 1
          val h = u24le(27) + 1
          Option.when(w > 0 && h > 0)((w, h))
        case "VP8L" if bytes.length >= 25 && u8(20) == 0x2f =>
          val b0 = u8(21)
          val b1 = u8(22)
          val b2 = u8(23)
          val b3 = u8(24)
          val bits = b0 | (b1 << 8) | (b2 << 16) | (b3 << 24)
          val w = (bits & 0x3fff) + 1
          val h = ((bits >>> 14) & 0x3fff) + 1
          Option.when(w > 0 && h > 0)((w, h))
        case "VP8 " if bytes.length >= 30 && u8(23) == 0x9d && u8(24) == 0x01 && u8(25) == 0x2a =>
          val w = u16le(26) & 0x3fff
          val h = u16le(28) & 0x3fff
          Option.when(w > 0 && h > 0)((w, h))
        case _ => None

  /** PNG bytes of a prepared image for terminal display: PNG as is, JPEG and GIF (first frame)
    * transcoded; `None` for WebP, which ImageIO cannot decode, or on any decoding failure. */
  def pngBytes(img: ImageInput): Option[Array[Byte]] =
    try
      val bytes = Base64.getDecoder.nn.decode(img.data).nn
      if img.mediaType == "image/png" then Some(bytes)
      else if img.mediaType == "image/webp" then None
      else
        ensureHeadless()
        Option(ImageIO.read(ByteArrayInputStream(bytes))).map(encodePng)
    catch case NonFatal(_) => None

  /** Strip control characters and clamp label length for display and placeholders. */
  def sanitizeLabel(label: String): String =
    val clean = label.filter(c => c >= ' ' && c != 0x7f).trim
    if clean.length <= 120 then clean else clean.take(119) + "…"

  /** Human-readable byte size (`842 B`, `142 KB`, `1.4 MB`). */
  def formatBytes(bytes: Long): String =
    if bytes < 1024L then s"$bytes B"
    else if bytes < 1024L * 1024L then f"${bytes / 1024.0}%.0f KB"
    else f"${bytes / (1024.0 * 1024.0)}%.1f MB"

  /** Whether a filename or path has a recognized image extension. */
  def hasImageExtension(path: Path): Boolean =
    val name = Option(path.getFileName).map(_.toString).getOrElse("")
    val dot = name.lastIndexOf('.')
    dot > 0 && dot < name.length - 1 && ImageExtensions.contains(name.substring(dot + 1).nn.toLowerCase(Locale.ROOT))

  /** Parse a single path argument as typed or dragged into `/image <path>` (handling surrounding
    * quotes, `file://` URIs, and POSIX backslash-escaped spaces). */
  def parsePathArg(raw: String, cwd: Path): Path =
    val tokens = tokenizePaths(raw)
    val token = if tokens.size == 1 then tokens.head else unquoteSingle(raw)
    resolveToken(token, cwd)

  /** Detect whether a pasted terminal string consists solely of one or more existing local image
    * file paths (as terminals deliver on drag-and-drop). Returns `None` for normal prose or
    * non-image files so ordinary pastes are never misclassified. */
  def parsePastedPaths(text: String, cwd: Path): Option[List[Path]] =
    val trimmed = text.trim
    if trimmed.isEmpty || trimmed.length > 4096 || trimmed.linesIterator.size > MaxImagesPerMessage then None
    else
      val tokens = tokenizePaths(trimmed)
      if tokens.isEmpty || tokens.size > MaxImagesPerMessage then None
      else
        val resolved = tokens.flatMap: tok =>
          try
            val p = resolveToken(tok, cwd)
            if hasImageExtension(p) && Files.isRegularFile(p) then Some(p) else None
          catch case NonFatal(_) => None
        Option.when(resolved.size == tokens.size)(resolved)

  private def unquoteSingle(raw: String): String = TextFiles.unquote(raw)

  private def resolveToken(token: String, cwd: Path): Path =
    val cleaned =
      if token.regionMatches(true, 0, "file://", 0, 7) then
        val uri = URI(token)
        if Option(uri.getScheme).exists(_.equalsIgnoreCase("file")) then Path.of(uri).nn.toString
        else URLDecoder.decode(token.drop(7), UTF_8).nn
      else token
    val parsed = PlatformPath.parse(cleaned)
    val abs = if parsed.isAbsolute then parsed else cwd / parsed
    abs.toAbsolutePath.nn.normalize.nn

  /** Split whitespace-separated path tokens, respecting `'...'`, `"..."`, and POSIX `\ ` escapes. */
  private[llm] def tokenizePaths(text: String): List[String] =
    val out = List.newBuilder[String]
    val cur = StringBuilder()
    var i = 0
    var quote: Char = 0
    var hasToken = false
    while i < text.length do
      val c = text.charAt(i)
      if quote != 0 then
        if c == quote then quote = 0
        else if quote == '"' && c == '\\' && !Platform.isWindows && i + 1 < text.length then
          val next = text.charAt(i + 1)
          if next == '"' || next == '\\' || next == '$' || next == '`' then
            cur.append(next)
            i += 1
          else cur.append(c)
        else cur.append(c)
      else if c == '\'' || c == '"' then
        quote = c
        hasToken = true
      else if c == '\\' && !Platform.isWindows && i + 1 < text.length then
        cur.append(text.charAt(i + 1))
        hasToken = true
        i += 1
      else if Character.isWhitespace(c) then
        if hasToken then
          out += cur.toString
          cur.clear()
          hasToken = false
      else
        cur.append(c)
        hasToken = true
      i += 1
    if quote != 0 then Nil // unclosed quote -> not a clean path paste
    else
      if hasToken then out += cur.toString
      out.result().filter(_.nonEmpty)
