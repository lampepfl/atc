package atc.llm

import atc.TestEnv

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.file.Files
import java.util.Base64
import javax.imageio.ImageIO

/** Tests for [[Images]] format detection, auto-resizing, compression, validation, and path parsing. */
class ImagesSuite extends munit.FunSuite:
  private def makeImage(width: Int, height: Int, format: String, withAlpha: Boolean = false): Array[Byte] =
    System.setProperty("java.awt.headless", "true")
    val imgType = if withAlpha then BufferedImage.TYPE_INT_ARGB else BufferedImage.TYPE_INT_RGB
    val img = BufferedImage(width, height, imgType)
    val g = img.createGraphics().nn
    try
      g.setColor(if withAlpha then Color(20, 120, 220, 180) else Color(40, 140, 200))
      g.fillRect(0, 0, width, height)
      g.setColor(Color.WHITE)
      g.drawLine(0, 0, width - 1, height - 1)
    finally g.dispose()
    val out = ByteArrayOutputStream()
    assert(ImageIO.write(img, format, out), s"failed to encode $format")
    out.toByteArray.nn

  /** Minimal valid lossless WebP (VP8L) carrying exact `width` x `height` header fields. */
  private def makeVp8lWebp(width: Int, height: Int): Array[Byte] =
    val bits = ((width - 1) & 0x3fff) | (((height - 1) & 0x3fff) << 14)
    val out = new Array[Byte](28)
    System.arraycopy("RIFF".getBytes, 0, out, 0, 4)
    out(4) = 20 // RIFF payload size
    System.arraycopy("WEBP".getBytes, 0, out, 8, 4)
    System.arraycopy("VP8L".getBytes, 0, out, 12, 4)
    out(16) = 8 // chunk size
    out(20) = 0x2f // VP8L signature
    out(21) = (bits & 0xff).toByte
    out(22) = ((bits >>> 8) & 0xff).toByte
    out(23) = ((bits >>> 16) & 0xff).toByte
    out(24) = ((bits >>> 24) & 0xff).toByte
    out

  test("detects supported image formats from magic bytes and rejects non-images"):
    assertEquals(Images.detectMediaType(makeImage(4, 4, "png")), Some("image/png"))
    assertEquals(Images.detectMediaType(makeImage(4, 4, "jpeg")), Some("image/jpeg"))
    assertEquals(Images.detectMediaType(makeImage(4, 4, "gif")), Some("image/gif"))
    assertEquals(Images.detectMediaType(makeImage(4, 4, "bmp")), Some("image/bmp"))
    assertEquals(Images.detectMediaType(makeVp8lWebp(32, 24)), Some("image/webp"))
    assertEquals(Images.detectMediaType(Array[Byte]('I', 'I', 42, 0, 8, 0, 0, 0)), Some("image/tiff"))
    assertEquals(Images.detectMediaType("hello world".getBytes), None)
    assertEquals(Images.detectMediaType(Array.emptyByteArray), None)

  test("preserves small PNG/JPEG/WebP verbatim and records accurate dimensions and token estimates"):
    val png = makeImage(300, 150, "png", withAlpha = true)
    val prepared = Images.prepare(png, "ui.png")
    assertEquals(prepared.mediaType, "image/png")
    assertEquals(prepared.width, 300)
    assertEquals(prepared.height, 150)
    assertEquals(prepared.byteSize, png.length)
    assertEquals(prepared.data, Base64.getEncoder.nn.encodeToString(png))
    assertEquals(prepared.dataUri, s"data:image/png;base64,${prepared.data}")
    assertEquals(prepared.placeholder, "[image: ui.png, image/png, 300x150]")
    assertEquals(prepared.estimatedTokens, 85L) // (300*150)/750 = 60 -> clamped to 85

    val webp = makeVp8lWebp(1200, 900)
    val prepWebp = Images.prepare(webp, "hero.webp")
    assertEquals(prepWebp.mediaType, "image/webp")
    assertEquals(prepWebp.width, 1200)
    assertEquals(prepWebp.height, 900)
    assertEquals(prepWebp.estimatedTokens, 1440L)

  test("auto-resizes oversized images proportionally to MaxDimension and transcodes BMP to PNG"):
    val big = makeImage(3136, 1568, "png")
    val resized = Images.prepare(big, "wide.png")
    assertEquals(resized.mediaType, "image/png")
    assertEquals(resized.width, Images.MaxDimension)
    assertEquals(resized.height, Images.MaxDimension / 2)
    assert(resized.byteSize <= Images.MaxBinaryBytes)

    val bmp = makeImage(64, 48, "bmp")
    val transcoded = Images.prepare(bmp, "clip.bmp")
    assertEquals(transcoded.mediaType, "image/png")
    assertEquals(transcoded.width, 64)
    assertEquals(transcoded.height, 48)

  test("rejects decompression-bomb headers before allocating full pixel buffers"):
    // Take a valid small PNG and patch IHDR width/height to 100000 x 100000.
    val png = makeImage(4, 4, "png").clone()
    val buf = ByteBuffer.wrap(png).nn
    buf.putInt(16, 100000)
    buf.putInt(20, 100000)
    val err = intercept[IllegalArgumentException](Images.prepare(png, "bomb.png"))
    assert(err.getMessage.nn.contains("maximum pixel limit"), err.getMessage)

  test("fromBase64 accepts raw base64 and data URIs while validating real magic bytes"):
    val png = makeImage(16, 16, "png")
    val b64 = Base64.getEncoder.nn.encodeToString(png).nn
    val raw = Images.fromBase64(b64, "raw.png")
    val uri = Images.fromBase64(s"data:image/png;base64,$b64", "uri.png")
    assertEquals(raw.data, b64)
    assertEquals(uri.data, b64)
    assertEquals(uri.width, 16)

    // Spoofed MIME header carrying plain text must be rejected by magic-byte check.
    val spoofed = s"data:image/png;base64,${Base64.getEncoder.nn.encodeToString("not an image".getBytes)}"
    val err = intercept[IllegalArgumentException](Images.fromBase64(spoofed, "fake.png"))
    assert(err.getMessage.nn.contains("Unsupported image format"), err.getMessage)

  test("fromFile validates regular files and parsePastedPaths detects dragged image paths safely"):
    val dir = TestEnv.tempDir("atc-images")
    val img1 = dir.resolve("my shot.png").nn
    val img2 = dir.resolve("second.jpg").nn
    val code = dir.resolve("Main.scala").nn
    Files.write(img1, makeImage(20, 10, "png"))
    Files.write(img2, makeImage(10, 20, "jpeg"))
    Files.writeString(code, "object Main")

    val loaded = Images.fromFile(img1)
    assertEquals(loaded.label, "my shot.png")
    assertEquals(loaded.width, 20)
    assertEquals(loaded.height, 10)

    intercept[IllegalArgumentException](Images.fromFile(dir))

    // Single quoted path, file:// URI, and multi-file drag-and-drop all resolve cleanly.
    assertEquals(Images.parsePastedPaths(s"'${img1.toString}' ", dir), Some(List(img1.toAbsolutePath.nn.normalize.nn)))
    assertEquals(Images.parsePastedPaths(img1.toUri.toString, dir), Some(List(img1.toAbsolutePath.nn.normalize.nn)))
    assertEquals(
      Images.parsePastedPaths(s"'${img1.toString}' '${img2.toString}'", dir),
      Some(List(img1.toAbsolutePath.nn.normalize.nn, img2.toAbsolutePath.nn.normalize.nn)),
    )
    // Non-image files, missing files, and normal prose are never mistaken for image drops.
    assertEquals(Images.parsePastedPaths(code.toString, dir), None)
    assertEquals(Images.parsePastedPaths(s"'${img1.toString}' '${code.toString}'", dir), None)
    assertEquals(Images.parsePastedPaths("please check my shot.png for bugs", dir), None)
    assertEquals(Images.parsePastedPaths(dir.resolve("missing.png").toString, dir), None)

  test("EchoModel includes user and tool-result image placeholders in replies"):
    val img = Images.prepare(makeImage(8, 8, "png"), "icon.png")
    val echo = EchoModel("echo")
    val userReply = echo.complete("sys", List(Msg.User("check", List(img))), Nil, StreamSink(_ => ()), () => false)
    assertEquals(userReply.text, "echo: check ([image: icon.png, image/png, 8x8])")
    val imageOnly = echo.complete("sys", List(Msg.User("", List(img))), Nil, StreamSink(_ => ()), () => false)
    assertEquals(imageOnly.text, "echo: [image: icon.png, image/png, 8x8]")
    val toolReply = echo.complete(
      "sys",
      List(Msg.ToolResults(List(ToolResult("c1", "ok", isError = false, images = List(img))))),
      Nil,
      StreamSink(_ => ()),
      () => false,
    )
    assert(toolReply.text.contains("[image: icon.png, image/png, 8x8]"), toolReply.text)
