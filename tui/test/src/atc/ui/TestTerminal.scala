package atc.ui

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

/** A terminal for the ui suites: keys come from [[send]], and what it is told to show goes to
  * `output`. A `plain` one reads lines from the same input. */
final class TestTerminal(
  @volatile var size: (Int, Int),
  output: ByteArrayOutputStream,
  val plain: Boolean = false,
  override val hasScrollRegion: Boolean = true,
  reflows: Boolean = true,
) extends ByteTerminal, AutoCloseable:
  override def reflowsOnResize: Boolean = !plain && reflows
  private val keys = LinkedBlockingQueue[Int]()
  @volatile private var ended = false
  private val screen = Utf8Output(output)

  /** Type `text` as UTF-8 bytes sent by a terminal. */
  def send(text: String): Unit = sendBytes(text.getBytes(UTF_8))
  /** Enqueue raw unsigned bytes directly (useful for testing malformed UTF-8 sequences). */
  def sendBytes(bytes: Array[Byte]): Unit = bytes.foreach(byte => keys.put(byte & 0xff))
  /** Signal end of input. */
  def end(): Unit = keys.put(Terminal.Eof)

  private var pushedReadLineByte = -1

  protected def nextByte(timeoutMillis: Long): Int =
    if pushedReadLineByte >= 0 then
      val b = pushedReadLineByte
      pushedReadLineByte = -1
      b
    else if ended then Terminal.Eof
    else
      val key = Option(keys.poll(timeoutMillis, TimeUnit.MILLISECONDS)).fold(Terminal.Expired)(identity)
      if key == Terminal.Eof then ended = true
      key

  override def readLine(): Option[String] =
    val buf = ByteArrayOutputStream()
    var last = 0
    var reading = true
    while reading do
      val b = nextByte(5000L)
      if b < 0 || b == '\r' || b == '\n' then
        last = b
        reading = false
      else buf.write(b)
    if last == '\r' then
      val after = nextByte(50L)
      if after >= 0 && after != '\n' then pushedReadLineByte = after
    if buf.size == 0 && last < 0 then None
    else Some(String(buf.toByteArray, UTF_8))

  override def readLine(stop: () => Boolean): Option[String] =
    val buf = ByteArrayOutputStream()
    var last = 0
    var reading = true
    while reading && !stop() do
      val b = nextByte(100L)
      if b == Terminal.Expired then ()
      else if b < 0 || b == '\r' || b == '\n' then
        last = b
        reading = false
      else buf.write(b)
    if reading then None
    else
      if last == '\r' then
        val after = nextByte(50L)
        if after >= 0 && after != '\n' then pushedReadLineByte = after
      if buf.size == 0 && last < 0 then None
      else Some(String(buf.toByteArray, UTF_8))

  val unicode: Boolean = true
  def write(text: String): Unit = screen.write(text)
  def flush(): Unit = screen.flush()
  def close(): Unit = end()

object TestTerminal:
  /** A terminal on which `input` is typed and nothing after it. */
  def apply(
    width: Int = 80,
    height: Int = 24,
    input: String = "",
    output: ByteArrayOutputStream = ByteArrayOutputStream(),
    plain: Boolean = false,
  ): TestTerminal =
    val terminal = open(width, height, output, plain)
    terminal.send(input)
    terminal.end()
    terminal

  /** A terminal whose user types later. */
  def open(
    width: Int = 80,
    height: Int = 24,
    output: ByteArrayOutputStream = ByteArrayOutputStream(),
    plain: Boolean = false,
    reflows: Boolean = true,
  ): TestTerminal = new TestTerminal((width, height), output, plain, reflows = reflows)

  /** A screen with Unicode glyphs on a terminal `width` columns wide. */
  def screen(width: Int = 80, output: ByteArrayOutputStream = ByteArrayOutputStream()): Screen =
    Screen(apply(width, output = output), Glyphs.unicode)
