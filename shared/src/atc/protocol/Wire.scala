package atc.protocol

import scala.util.control.NonFatal

/** JSON codecs of the client protocol. A message is one JSON object per line whose `type`
  * names it. An optional field that is absent is left out; one without a default is
  * written as `null`, which the VS Code client relies on. */
object Wire extends upickle.AttributeTagged:
  override def tagName: String = "type"

  /** The `type` of a message, when it has one. */
  def typeOf(message: ujson.Value): Option[String] =
    message.objOpt.flatMap(_.get(tagName)).flatMap(_.strOpt)

  def encode(event: ServerEvent): ujson.Obj = writeJs(event).asInstanceOf[ujson.Obj]
  def encode(message: ClientMessage): ujson.Obj = writeJs(message).asInstanceOf[ujson.Obj]

  /** Decode one line sent by the server. `Left` says why it could not be read: a newer
    * server may send event types this client does not know, which it must skip. */
  def decodeEvent(line: String): Either[String, ServerEvent] =
    try Right(read[ServerEvent](ujson.read(line)))
    catch case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString))
