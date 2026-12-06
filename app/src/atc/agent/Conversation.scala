package atc.agent

import atc.TextFiles
import atc.llm.{ImageInput, Msg, ToolResult}

/** Stores conversation history and pending notes, and repairs incomplete
  * message sequences after failed or interrupted rounds. */
private[agent] final class Conversation:
  import Conversation.*

  private var messages: Vector[Msg] = Vector.empty
  private var pendingNotes: List[String] = Nil
  private var requests = Vector.empty[String]

  def history: List[Msg] = synchronized(messages.toList)

  /** The first user request of the conversation and up to [[RecentRequests]] recent ones. */
  def userRequests: List[String] = synchronized(requests.toList)

  def notes: List[String] = synchronized(pendingNotes)

  private def remember(input: String, images: List[ImageInput]): Unit =
    val entry =
      if input.nonEmpty then input
      else images.map(_.placeholder).mkString(" ")
    if entry.nonEmpty then
      requests :+= TextFiles.takeChars(entry, MaxRequestChars)
      if requests.size > RecentRequests + 1 then requests = requests.take(1) ++ requests.takeRight(RecentRequests)

  def queueNote(note: String): Unit = synchronized:
    pendingNotes :+= note

  def beginTurn(input: String, images: List[ImageInput] = Nil): Unit = synchronized:
    remember(input, images)
    val message = AgentMessages.userMessage(pendingNotes, input)
    pendingNotes = Nil
    if message.nonEmpty || images.nonEmpty then
      messages.lastOption match
        case Some(_: Msg.ToolResults | _: Msg.Continuation | _: Msg.User | _: Msg.Monitor) =>
          append(Msg.Assistant(AgentMessages.pausedForUpdate, Nil, None))
          append(Msg.User(message, images))
        case _ => append(Msg.User(message, images))

  def append(message: Msg): Unit = synchronized:
    messages :+= message

  /** Add a user correction only after pending tool calls have matching results. */
  def steer(input: String, images: List[ImageInput] = Nil): Unit = synchronized:
    remember(input, images)
    messages.lastOption match
      case Some(Msg.User(text, prevImages)) =>
        messages = messages.init :+ Msg.User(
          List(text, input).filter(_.nonEmpty).mkString("\n\n"),
          prevImages ++ images,
        )
      case Some(_: Msg.ToolResults | _: Msg.Continuation | _: Msg.Monitor) =>
        append(Msg.Assistant(AgentMessages.pausedForUpdate, Nil, None))
        append(Msg.User(input, images))
      case _ => append(Msg.User(input, images))

  /** Deliver a monitor's message as a distinct [[Msg.Monitor]] turn so untrusted monitor
    * output never fuses into a real [[Msg.User]] message or feeds next-input prediction. */
  def deliver(message: String): Unit = synchronized:
    messages.lastOption match
      case Some(Msg.Monitor(prev)) =>
        messages = messages.init :+ Msg.Monitor(List(prev, message).filter(_.nonEmpty).mkString("\n\n"))
      case Some(_: Msg.ToolResults | _: Msg.Continuation | _: Msg.User) =>
        append(Msg.Assistant(AgentMessages.pausedForMonitor, Nil, None))
        append(Msg.Monitor(message))
      case _ => append(Msg.Monitor(message))

  /** Replace only what the model will see after context fitting. */
  def useHistory(history: List[Msg]): Unit = synchronized:
    messages = history.toVector

  def clear(): Unit = synchronized:
    messages = Vector.empty
    pendingNotes = Nil
    requests = Vector.empty

  def restore(history: List[Msg], queued: List[String], inputs: List[String]): Unit = synchronized:
    messages = history.toVector
    pendingNotes = queued
    requests = inputs.toVector

  /** Close whichever protocol edge a failed or cancelled round left open, since providers
    * reject consecutive user messages and tool requests without matching results. Pending
    * tool requests each get an error result holding `marker`; a trailing user message,
    * monitor message, or continuation gets `marker` as an assistant message. A history that
    * already ends with an assistant message or tool results needs no repair, and another
    * assistant message would be invalid. */
  def repairAfter(marker: String): Unit = synchronized:
    messages.lastOption match
      case Some(Msg.Assistant(_, calls, _)) if calls.nonEmpty =>
        append(Msg.ToolResults(calls.map(call => ToolResult(call.id, marker, isError = true))))
      case Some(Msg.User(_, _) | Msg.Continuation(_) | Msg.Monitor(_)) =>
        append(Msg.Assistant(marker, Nil, None))
      case _ => ()

  /** Close an interrupted user/tool-result edge. A round paused by the provider
    * already ends with an assistant message, and a second one would break the role
    * alternation that neutral replays require. */
  def interrupt(): Unit = synchronized:
    messages.lastOption match
      case None | Some(_: Msg.Assistant) => ()
      case Some(_) => append(Msg.Assistant(AgentMessages.interrupted, Nil, None))

private[agent] object Conversation:
  /** Recent user requests kept besides the first one. */
  val RecentRequests = 8

  /** Characters kept of each remembered user request. */
  val MaxRequestChars = 8000
