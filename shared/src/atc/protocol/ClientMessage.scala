package atc.protocol

import upickle.implicits.key

import Wire.ReadWriter

/** Messages sent from a client to the server. The server decodes these leniently, field by field
  * (`ServerTransport`): missing fields default to empty, and an unknown answer to a permission
  * request denies it. This hierarchy defines the messages sent by the terminal client;
  * `vscode/src/protocol.ts` also includes the extension's panel messages.
  *
  * Tracked actions (`Prompt`, `RunScala`, `Command`, `GetState`) sent with a `requestId` receive
  * a matching `RequestDone` once they (and any turns they trigger) finish; `Complete` and
  * `LoadImages` reply with `Completions` and `ImagesLoaded` respectively. */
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
  /** Prevent background monitors from starting new turns until the next user request. */
  @key("hold_monitors") final case class HoldMonitors() extends ClientMessage
  @key("quit") final case class Quit() extends ClientMessage

  @key("complete") final case class Complete(requestId: String, words: List[String]) extends ClientMessage
  /** Load images for a prompt from `paths`, the clipboard, or file paths pasted in `text`.
    * Performed on the server so classified-file policy checks are enforced consistently. */
  @key("load_images") final case class LoadImages(
    requestId: String,
    paths: List[String] = Nil,
    text: Option[String] = None,
    clipboard: Boolean = false,
    allowClassified: Boolean = false,
    /** When true, `paths` are literal filesystem paths (e.g. CLI `-i`), not shell-escaped text. */
    literal: Boolean = false,
  ) extends ClientMessage

  /** `decision`: `allow_once`, `allow_session`, `allow_always`, `deny`, `revise`, or `timed_out`.
    * For network permission requests, `hosts` may supply user-edited/narrowed URL or host patterns. */
  @key("permission_response") final case class PermissionResponse(
    id: String,
    decision: String,
    instructions: Option[String] = None,
    hosts: Option[List[String]] = None,
  ) extends ClientMessage
  @key("skill_response") final case class SkillResponse(
    id: String,
    decision: String,
    instructions: Option[String] = None,
  ) extends ClientMessage
  @key("ask_response") final case class AskResponse(id: String, answer: Option[String], remember: Boolean = false)
      extends ClientMessage
  @key("continue_response") final case class ContinueResponse(id: String, allow: Boolean) extends ClientMessage
  /** `choice`: `trust`, `without`, or `quit`. */
  @key("trust_response") final case class TrustResponse(id: String, choice: String) extends ClientMessage
  /** Selected row indices (single or multi-select), or `None` if the menu was dismissed. */
  @key("menu_response") final case class MenuResponse(id: String, selected: Option[List[Int]]) extends ClientMessage
  @key("confirm_response") final case class ConfirmResponse(id: String, yes: Boolean) extends ClientMessage
  @key("input_response") final case class InputResponse(id: String, text: Option[String]) extends ClientMessage
