package atc.protocol

import upickle.implicits.key

import Wire.ReadWriter

/** What a client asks of the server. The server reads these leniently, field by field
  * (`ServerTransport`): a missing field counts as empty, and an unknown answer to a
  * permission request denies it. This model lists the messages the terminal client sends;
  * `vscode/src/protocol.ts` has the ones for the extension's panels as well.
  *
  * An action sent with a `requestId` is answered with `RequestDone` once it is over. */
sealed trait ClientMessage derives ReadWriter

object ClientMessage:
  @key("prompt") final case class Prompt(
    text: String,
    images: Option[List[ImageAttachment]] = None,
    requestId: Option[String] = None,
  ) extends ClientMessage
  @key("steer") final case class Steer(text: String) extends ClientMessage
  @key("cancel") final case class Cancel() extends ClientMessage
  @key("run_scala") final case class RunScala(code: String, requestId: Option[String] = None) extends ClientMessage
  @key("command") final case class Command(line: String, requestId: Option[String] = None) extends ClientMessage
  @key("get_state") final case class GetState(requestId: Option[String] = None) extends ClientMessage
  /** Keep monitors from starting turns until the user's next request. */
  @key("hold_monitors") final case class HoldMonitors() extends ClientMessage
  @key("quit") final case class Quit() extends ClientMessage

  @key("complete") final case class Complete(requestId: String, words: List[String]) extends ClientMessage
  /** Read images for a prompt from `paths`, the clipboard, or the files a pasted `text` names.
    * The server reads them because it knows which files are classified. */
  @key("load_images") final case class LoadImages(
    requestId: String,
    paths: List[String] = Nil,
    text: Option[String] = None,
    clipboard: Boolean = false,
    allowClassified: Boolean = false,
  ) extends ClientMessage

  /** `decision`: `allow_once`, `allow_session`, `allow_always`, `deny` or `revise`. */
  @key("permission_response") final case class PermissionResponse(
    id: String,
    decision: String,
    instructions: Option[String] = None,
  ) extends ClientMessage
  @key("skill_response") final case class SkillResponse(
    id: String,
    decision: String,
    instructions: Option[String] = None,
  ) extends ClientMessage
  @key("ask_response") final case class AskResponse(id: String, answer: Option[String], remember: Boolean = false)
      extends ClientMessage
  @key("continue_response") final case class ContinueResponse(id: String, allow: Boolean) extends ClientMessage
  /** `choice`: `trust`, `without` or `quit`. */
  @key("trust_response") final case class TrustResponse(id: String, choice: String) extends ClientMessage
  /** The rows chosen in a menu, or ticked in one with several; `None` when it was left. */
  @key("menu_response") final case class MenuResponse(id: String, selected: Option[List[Int]]) extends ClientMessage
  @key("confirm_response") final case class ConfirmResponse(id: String, yes: Boolean) extends ClientMessage
  @key("input_response") final case class InputResponse(id: String, text: Option[String]) extends ClientMessage
