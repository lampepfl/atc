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
) extends ByteTerminal, AutoCloseable:
  private val keys = LinkedBlockingQueue[Int]()
  @volatile private var ended = false
  private val screen = Utf8Output(output)

  /** Type `text`, as the bytes a terminal sends. */
  def send(text: String): Unit = text.getBytes(UTF_8).foreach(byte => keys.put(byte & 0xff))
  /** Nothing more will be typed: reads see the end of the input. */
  def end(): Unit = keys.put(Terminal.Eof)

  protected def nextByte(timeoutMillis: Long): Int =
    if ended then Terminal.Eof
    else
      val key = Option(keys.poll(timeoutMillis, TimeUnit.MILLISECONDS)).fold(Terminal.Expired)(identity)
      if key == Terminal.Eof then ended = true
      key

  override def readLine(): Option[String] =
    val bytes = Iterator.continually(nextByte(5000L)).takeWhile(byte => byte >= 0 && byte != '\r' && byte != '\n')
    val line = String(bytes.map(_.toByte).toArray, UTF_8)
    Option.unless(line.isEmpty && ended)(line)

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
  ): TestTerminal = new TestTerminal((width, height), output, plain)

  /** A screen with Unicode glyphs on a terminal `width` columns wide. */
  def screen(width: Int = 80, output: ByteArrayOutputStream = ByteArrayOutputStream()): Screen =
    Screen(apply(width, output = output), Glyphs.unicode)
