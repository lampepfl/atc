package atc.agent

import atc.TextFiles
import atc.concurrent.StateRef
import atc.llm.{ImageInput, Msg, ToolCall, ToolResult}

/** Stores conversation history and pending notes, and repairs incomplete
  * message sequences after failed or interrupted rounds. */
private[agent] final class Conversation:
  import Conversation.*

  private val state = StateRef(State())

  def history: List[Msg] = state.get.messages.toList

  /** The first user request of the conversation and up to [[RecentRequests]] recent ones. */
  def userRequests: List[String] = state.get.requests.toList

  def notes: List[String] = state.get.pendingNotes

  private def remember(requests: Vector[String], input: String, images: List[ImageInput]): Vector[String] =
    val entry =
      if input.nonEmpty then input
      else images.map(_.placeholder).mkString(" ")
    if entry.isEmpty then requests
    else
      val next = requests :+ TextFiles.takeChars(entry, MaxRequestChars)
      if next.size > RecentRequests + 1 then next.take(1) ++ next.takeRight(RecentRequests)
      else next

  def queueNote(note: String): Unit =
    state.update(s => s.copy(pendingNotes = s.pendingNotes :+ note))

  def beginTurn(input: String, images: List[ImageInput] = Nil): Unit =
    state.update: s =>
      val nextRequests = remember(s.requests, input, images)
      val message = AgentMessages.userMessage(s.pendingNotes, input)
      val nextMessages =
        if message.nonEmpty || images.nonEmpty then
          s.messages.lastOption match
            case Some(_: Msg.ToolResults | _: Msg.Continuation | _: Msg.User | _: Msg.Monitor) =>
              s.messages :+ Msg.Assistant(AgentMessages.pausedForUpdate, Nil, None) :+ Msg.User(message, images)
            case _ => s.messages :+ Msg.User(message, images)
        else s.messages
      State(nextMessages, Nil, nextRequests)

  def append(message: Msg): Unit =
    state.update(s => s.copy(messages = s.messages :+ message))

  /** Add a user correction only after pending tool calls have matching results. */
  def steer(input: String, images: List[ImageInput] = Nil): Unit =
    state.update: s =>
      val nextRequests = remember(s.requests, input, images)
      val nextMessages = s.messages.lastOption match
        case Some(Msg.User(text, prevImages)) =>
          s.messages.init :+ Msg.User(
            List(text, input).filter(_.nonEmpty).mkString("\n\n"),
            prevImages ++ images,
          )
        case Some(_: Msg.ToolResults | _: Msg.Continuation | _: Msg.Monitor) =>
          s.messages :+ Msg.Assistant(AgentMessages.pausedForUpdate, Nil, None) :+ Msg.User(input, images)
        case _ => s.messages :+ Msg.User(input, images)
      s.copy(messages = nextMessages, requests = nextRequests)

  /** Deliver a monitor's message as a distinct [[Msg.Monitor]] turn so untrusted monitor
    * output never fuses into a real [[Msg.User]] message or feeds next-input prediction. */
  def deliver(message: String): Unit =
    state.update: s =>
      val nextMessages = s.messages.lastOption match
        case Some(Msg.Monitor(prev)) =>
          s.messages.init :+ Msg.Monitor(List(prev, message).filter(_.nonEmpty).mkString("\n\n"))
        case Some(_: Msg.ToolResults | _: Msg.Continuation | _: Msg.User) =>
          s.messages :+ Msg.Assistant(AgentMessages.pausedForMonitor, Nil, None) :+ Msg.Monitor(message)
        case _ => s.messages :+ Msg.Monitor(message)
      s.copy(messages = nextMessages)

  /** Replace only what the model will see after context fitting. */
  def useHistory(history: List[Msg]): Unit =
    state.update(s => s.copy(messages = history.toVector))

  def clear(): Unit = state.set(State())

  def restore(history: List[Msg], queued: List[String], inputs: List[String]): Unit =
    state.set(State(history.toVector, queued, inputs.toVector))

  /** Close whichever protocol edge a failed or cancelled round left open, since providers
    * reject consecutive user messages and tool requests without matching results. Pending
    * tool requests each get an error result holding `marker`; a trailing user message,
    * monitor message, or continuation gets `marker` as an assistant message. A history that
    * already ends with an assistant message or tool results needs no repair, and another
    * assistant message would be invalid. */
  def repairAfter(marker: String): Unit =
    state.update: s =>
      s.messages.lastOption match
        case Some(Msg.Assistant(_, calls, _)) if calls.nonEmpty =>
          s.copy(messages =
            s.messages :+ Msg.ToolResults(calls.map(call => ToolResult(call.id, marker, isError = true)))
          )
        case Some(Msg.User(_, _) | Msg.Continuation(_) | Msg.Monitor(_)) =>
          s.copy(messages = s.messages :+ Msg.Assistant(marker, Nil, None))
        case _ => s

  /** Close an interrupted user/tool-result edge. A round paused by the provider
    * already ends with an assistant message, and a second one would break the role
    * alternation that neutral replays require. */
  def interrupt(): Unit =
    state.update: s =>
      s.messages.lastOption match
        case None | Some(_: Msg.Assistant) => s
        case Some(_) => s.copy(messages = s.messages :+ Msg.Assistant(AgentMessages.interrupted, Nil, None))

private[agent] object Conversation:
  /** Reject an unpairable batch before any call runs or enters a saved session. */
  def checkedCallIds(calls: List[ToolCall]): Set[String] =
    val ids = calls.iterator.map(_.id).toSet
    if ids.exists(_.isBlank) then throw IllegalArgumentException("A tool call is missing its ID.")
    if ids.size != calls.size then throw IllegalArgumentException("A tool batch contains duplicate tool call IDs.")
    ids

  /** Recent user requests kept besides the first one. */
  val RecentRequests = 8

  /** Characters kept of each remembered user request. */
  val MaxRequestChars = 8000

  private final case class State(
    messages: Vector[Msg] = Vector.empty,
    pendingNotes: List[String] = Nil,
    requests: Vector[String] = Vector.empty,
  )
