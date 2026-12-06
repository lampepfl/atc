package atc.host

import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.{Charset, CharsetDecoder, CoderResult, CodingErrorAction, StandardCharsets}

/** Incrementally decodes output bytes, preserving characters split across writes.
  * Defaults to UTF-8 and detects a leading UTF-8 or UTF-16 BOM. Malformed input
  * becomes replacement text; `finish()` flushes an incomplete final sequence.
  * Not thread-safe: one drain thread feeds each sink. */
final class TextSink(sink: String => Unit):
  private var decoder: CharsetDecoder | Null = null
  private var undecided: Array[Byte] = Array.emptyByteArray
  /** Bytes of an incomplete character, waiting for the next write. */
  private var leftover: Array[Byte] = Array.emptyByteArray
  private val scratch: CharBuffer = CharBuffer.allocate(TextSink.ScratchChars).nn

  def write(b: Array[Byte], off: Int, len: Int): Unit =
    if len > 0 then
      if decoder != null && leftover.isEmpty then
        feedBuffer(ByteBuffer.wrap(b, off, len).nn, endOfInput = false)
      else feedBytes(b, off, len, endOfInput = false)

  /** Emit what an incomplete trailing sequence decodes to; the sink stays usable. */
  def finish(): Unit =
    feedBytes(Array.emptyByteArray, 0, 0, endOfInput = true)
    leftover = Array.emptyByteArray
    Option(decoder).foreach(_.reset())

  private def feedBytes(b: Array[Byte], off: Int, len: Int, endOfInput: Boolean): Unit =
    if decoder == null then
      if !(len == 0 && undecided.isEmpty && endOfInput) then
        if len > 0 then
          val combined = new Array[Byte](undecided.length + len)
          System.arraycopy(undecided, 0, combined, 0, undecided.length)
          System.arraycopy(b, off, combined, undecided.length, len)
          undecided = combined
        TextSink.Boms.find((bom, _) => startsWith(undecided, bom)) match
          case Some((bom, charset)) =>
            decoder = newDecoder(charset)
            val bytes = undecided
            undecided = Array.emptyByteArray
            feedBuffer(ByteBuffer.wrap(bytes, bom.length, bytes.length - bom.length).nn, endOfInput)
          case None if !endOfInput && TextSink.Boms.exists((bom, _) => startsWith(bom, undecided)) => ()
          case None =>
            decoder = newDecoder(StandardCharsets.UTF_8)
            val bytes = undecided
            undecided = Array.emptyByteArray
            feedBuffer(ByteBuffer.wrap(bytes).nn, endOfInput)
    else if leftover.isEmpty then feedBuffer(ByteBuffer.wrap(b, off, len).nn, endOfInput)
    else if len == 0 then
      val bytes = leftover
      leftover = Array.emptyByteArray
      feedBuffer(ByteBuffer.wrap(bytes).nn, endOfInput)
    else
      val combined = new Array[Byte](leftover.length + len)
      System.arraycopy(leftover, 0, combined, 0, leftover.length)
      System.arraycopy(b, off, combined, leftover.length, len)
      leftover = Array.emptyByteArray
      feedBuffer(ByteBuffer.wrap(combined).nn, endOfInput)

  private def feedBuffer(in: ByteBuffer, endOfInput: Boolean): Unit =
    decode(in, endOfInput)
    val remaining = in.remaining
    if remaining == 0 then leftover = Array.emptyByteArray
    else
      val rest = new Array[Byte](remaining)
      in.get(rest)
      leftover = rest

  private def startsWith(value: Array[Byte], prefix: Array[Byte]): Boolean =
    value.length >= prefix.length && prefix.indices.forall(index => value(index) == prefix(index))

  private def newDecoder(charset: Charset): CharsetDecoder =
    charset.newDecoder().nn
      .onMalformedInput(CodingErrorAction.REPLACE).nn
      .onUnmappableCharacter(CodingErrorAction.REPLACE).nn

  private def decode(in: ByteBuffer, endOfInput: Boolean): Unit =
    val current = decoder.nn
    var result: CoderResult = CoderResult.OVERFLOW.nn
    while result.isOverflow do
      scratch.clear()
      result = current.decode(in, scratch, endOfInput).nn
      scratch.flip()
      if scratch.hasRemaining then sink(scratch.toString)
    if endOfInput then
      var flushResult: CoderResult = CoderResult.OVERFLOW.nn
      while flushResult.isOverflow do
        scratch.clear()
        flushResult = current.flush(scratch).nn
        scratch.flip()
        if scratch.hasRemaining then sink(scratch.toString)

object TextSink:
  private val ScratchChars = 8192
  private val Boms = List(
    Array(0xef.toByte, 0xbb.toByte, 0xbf.toByte) -> StandardCharsets.UTF_8,
    Array(0xff.toByte, 0xfe.toByte) -> StandardCharsets.UTF_16LE,
    Array(0xfe.toByte, 0xff.toByte) -> StandardCharsets.UTF_16BE,
  )
