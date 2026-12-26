package atc.protocol

import scala.util.control.NonFatal

/** JSON codecs for the client protocol. Each message is one JSON object per line tagged by
  * `type`. Because `upickle.AttributeTagged` omits any field equal to its Scala default value,
  * optional fields with defaults are omitted when absent, required wire fields must not define
  * defaults, and non-defaulted `Option` fields serialize as `null` (which the VS Code client
  * relies on). */
object Wire extends upickle.AttributeTagged:
  override def tagName: String = "type"

  def encode(event: ServerEvent): ujson.Obj = writeJs(event).asInstanceOf[ujson.Obj]
  def encode(message: ClientMessage): ujson.Obj = writeJs(message).asInstanceOf[ujson.Obj]

  /** Decode one JSONL line from the server. Returns `Left` with the reason on failure; a newer
    * server may emit event types this client does not know, which the caller skips. */
  def decodeEvent(line: String): Either[String, ServerEvent] =
    try Right(read[ServerEvent](line))
    catch case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString))
