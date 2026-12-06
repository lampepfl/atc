package atc

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.{ByteArrayOutputStream, InputStream, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import javax.imageio.ImageIO

/** Thread-safe in-memory byte pipe. Unlike `PipedInputStream`, it does not fail
  * when a writing thread terminates, and multiple threads may push chunks safely. */
final class TestPipe:
  private val chunks = LinkedBlockingQueue[Array[Byte]]()
  private val eofSentinel = new Array[Byte](0)
  private var current: Array[Byte] = eofSentinel
  private var position: Int = 0
  private var ended: Boolean = false

  val out: OutputStream = new OutputStream:
    override def write(b: Int): Unit = write(Array(b.toByte), 0, 1)
    override def write(b: Array[Byte], off: Int, len: Int): Unit =
      if len > 0 then chunks.put(b.slice(off, off + len))
    override def close(): Unit = chunks.put(eofSentinel)

  val in: InputStream = new InputStream:
    private def ensureChunk(): Boolean =
      if ended then false
      else if position < current.length then true
      else
        val next = chunks.take()
        if next eq eofSentinel then
          ended = true
          false
        else
          current = next
          position = 0
          true

    override def read(): Int =
      if !ensureChunk() then -1
      else
        val b = current(position) & 0xff
        position += 1
        b

    override def read(b: Array[Byte], off: Int, len: Int): Int =
      if len == 0 then 0
      else if !ensureChunk() then -1
      else
        val n = math.min(len, current.length - position)
        System.arraycopy(current, position, b, off, n)
        position += n
        n

  def writeLine(line: String): Unit = out.write((line + "\n").getBytes(UTF_8))

  def close(): Unit = out.close()

/** Synthetic raster images for image attachment, clipboard, and protocol tests. */
object TestImages:
  /** Encode a simple raster image in `format` (e.g. `"png"`, `"jpeg"`, `"gif"`, `"bmp"`). */
  def encode(width: Int, height: Int, format: String = "png", withAlpha: Boolean = false): Array[Byte] =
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
    require(ImageIO.write(img, format, out), s"failed to encode $format")
    out.toByteArray.nn

  def pngBytes(width: Int = 8, height: Int = 6, withAlpha: Boolean = false): Array[Byte] =
    encode(width, height, "png", withAlpha)

/** Shared polling utilities that avoid colliding with `munit.Assertions.eventually`. */
object TestHelpers:
  /** Poll `condition` until it holds, failing with a descriptive message after `timeoutMs`. */
  def eventually(what: String, timeoutMs: Long = 5000L, pollMs: Long = 10L)(condition: => Boolean)(using
    munit.Location
  ): Unit =
    val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(timeoutMs)
    while !condition && System.nanoTime() < deadline do Thread.sleep(pollMs)
    if !condition then munit.Assertions.fail(s"timed out waiting for $what")
