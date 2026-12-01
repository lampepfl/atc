package atc.host

import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.{Charset, CharsetDecoder, CodingErrorAction, StandardCharsets}

/** Incrementally decodes output bytes, preserving characters split across writes.
  * Defaults to UTF-8 and detects a leading UTF-8 or UTF-16 BOM. Malformed input
  * becomes replacement text; `finish()` flushes an incomplete final sequence.
  * Not thread-safe: one drain thread feeds each sink. */
final class TextSink(sink: String => Unit):
  private var decoder: CharsetDecoder | Null = null
  private var undecided: Array[Byte] = Array.empty
  /** Bytes of an incomplete character, waiting for the next write. */
  private var leftover: Array[Byte] = Array.empty

  def write(b: Array[Byte], off: Int, len: Int): Unit =
    if len > 0 then feed(java.util.Arrays.copyOfRange(b, off, off + len), endOfInput = false)

  /** Emit what an incomplete trailing sequence decodes to; the sink stays usable. */
  def finish(): Unit =
    feed(Array.emptyByteArray, endOfInput = true)
    leftover = Array.empty
    Option(decoder).foreach(_.reset())

  private def feed(bytes: Array[Byte], endOfInput: Boolean): Unit =
    var input = bytes
    if decoder == null then
      if bytes.isEmpty && undecided.isEmpty && endOfInput then return
      undecided ++= bytes
      TextSink.Boms.find((bom, _) => startsWith(undecided, bom)) match
        case Some((bom, charset)) =>
          decoder = newDecoder(charset)
          input = undecided.drop(bom.length)
          undecided = Array.empty
        case None if !endOfInput && TextSink.Boms.exists((bom, _) => startsWith(bom, undecided)) => return
        case None =>
          decoder = newDecoder(StandardCharsets.UTF_8)
          input = undecided
          undecided = Array.empty
    val in = ByteBuffer.wrap(leftover ++ input)
    decode(in, endOfInput)
    leftover = new Array[Byte](in.remaining)
    in.get(leftover)

  private def startsWith(value: Array[Byte], prefix: Array[Byte]): Boolean =
    value.length >= prefix.length && prefix.indices.forall(index => value(index) == prefix(index))

  private def newDecoder(charset: Charset): CharsetDecoder =
    charset.newDecoder().nn
      .onMalformedInput(CodingErrorAction.REPLACE).nn
      .onUnmappableCharacter(CodingErrorAction.REPLACE).nn

  private def decode(in: ByteBuffer, endOfInput: Boolean): Unit =
    val current = decoder.nn
    val capacity = math.min(in.remaining.toLong * 2L + 4L, Int.MaxValue.toLong).toInt
    val out = CharBuffer.allocate(capacity)
    current.decode(in, out, endOfInput)
    if endOfInput then current.flush(out)
    out.flip()
    if out.hasRemaining then sink(out.toString)

object TextSink:
  private val Boms = List(
    Array(0xef.toByte, 0xbb.toByte, 0xbf.toByte) -> StandardCharsets.UTF_8,
    Array(0xff.toByte, 0xfe.toByte) -> StandardCharsets.UTF_16LE,
    Array(0xfe.toByte, 0xff.toByte) -> StandardCharsets.UTF_16BE,
  )
