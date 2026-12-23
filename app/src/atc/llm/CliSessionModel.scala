package atc.llm

import atc.Debug
import atc.concurrent.StateRef
import atc.config.ModelSpec

import java.util.concurrent.atomic.AtomicLong

/** Shared session lifecycle for CLI-backed model adapters (`claude`, `agy`):
  * reuses one running subprocess while successive turns extend its seen history with the
  * same setup (system prompt, tools, effort, webSearch), and starts a fresh process seeded
  * with a formatted transcript otherwise. */
private[llm] abstract class CliSessionModel[H <: CliSessionModel.SessionHandle](
  spec: ModelSpec,
  knownEfforts: List[String],
) extends SpecModel(spec, knownEfforts):
  import CliSessionModel.*

  /** Human-readable CLI label used in debug logs (e.g. `"Claude Code"`, `"Antigravity"`). */
  protected def sessionLabel: String

  /** Error message when [[complete]] is called after [[close]]. */
  protected def closedMessage: String

  /** Spawn and initialize a fresh CLI session handle. */
  protected def startSession(system: String, tools: List[ToolSpec], thinking: Boolean): H

  /** The most UTF-8 bytes one prompt may hold, for CLIs that silently cut longer ones. */
  protected def promptLimit: Option[Int] = None

  /** Optional hook executed inside [[ModelRequest.withResource]] right before sending the prompt. */
  protected def beforePrompt(handle: H, fresh: Boolean): Unit = ()

  /** Stream one response from `handle` until tool calls arrive or the turn ends. */
  protected def readResponse(
    handle: H,
    sink: StreamSink,
    cancelled: () => Boolean,
    native: Option[NativeTurn],
    fromToolResults: Boolean,
  ): Completion

  /** A CLI session handle and the immutable conversation state it holds. */
  private final case class Session(
    handle: H,
    setup: Setup,
    seen: List[Msg] = Nil,
    reply: Option[Turn] = None,
    pending: List[String] = Nil,
  )

  private final case class Lifecycle(session: Option[Session] = None, closed: Boolean = false)

  private val lifecycle = StateRef(Lifecycle())

  private[llm] def hasHealthySession: Boolean = lifecycle.get.session.exists(_.handle.isHealthy)

  override def close(): Unit =
    val current = lifecycle.modify(lc => (Lifecycle(None, closed = true), lc.session))
    current.foreach(_.handle.close())

  private def end(ending: Option[H]): Unit =
    val toClose = lifecycle.modify: lc =>
      if lc.session.exists(s => ending.exists(_ eq s.handle)) then (lc.copy(session = None), lc.session.map(_.handle))
      else (lc, ending)
    toClose.foreach(_.close())

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    if cancelled() then throw CancelledException()
    val setup = Setup(system, tools, effort, webSearch)
    val currentLc = lifecycle.get
    if currentLc.closed then throw IllegalStateException(closedMessage)
    val continued = currentLc.session.filter(_.setup == setup).flatMap(s => continuation(s, history).map(s -> _))
    val (active, input, fresh) = continued match
      case Some((s, in)) => (s, in, false)
      case None =>
        Debug.log(s"$ref: new $sessionLabel session for ${history.size} messages")
        end(lifecycle.get.session.map(_.handle))
        val started = Session(startSession(system, tools, thinking = true), setup)
        // Published first, so that `close` or the next session ends it if interrupted below.
        val (rejected, displaced) = lifecycle.modify: lc =>
          if lc.closed then (lc, (true, None))
          else (lc.copy(session = Some(started)), (false, lc.session.map(_.handle)))
        displaced.foreach(_.close())
        if rejected then
          started.handle.close()
          throw IllegalStateException(closedMessage)
        val (text, images) = Providers.transcriptWithImages(history, promptLimit)
        (started, Input.Prompt(text, images), true)
    val guard = Providers.CancelGuard(() => end(Some(active.handle)))
    var completed = false
    try
      val completion = ModelRequest.withResource(guard): _ =>
        beforePrompt(active.handle, fresh)
        input match
          case Input.Prompt(text, images) => active.handle.prompt(text, images)
          case Input.Results(results) => results.foreach(active.handle.answer)
        val turn = Turn(Turns.incrementAndGet())
        val fromToolResults = input match
          case _: Input.Results => true
          case _: Input.Prompt => false
        val result = readResponse(
          active.handle,
          sink,
          cancelled,
          Some(NativeTurn(providerKey, ref, turn)),
          fromToolResults = fromToolResults,
        )
        lifecycle.update: lc =>
          lc.session match
            case Some(s) if s.handle eq active.handle =>
              lc.copy(session = Some(s.copy(seen = history, reply = Some(turn), pending = result.toolCalls.map(_.id))))
            case _ => lc
        guard.finished = true
        result
      completed = true
      completion
    finally if !completed then end(Some(active.handle))

  /** What `history` adds to what `s` has seen, when that is something the CLI can continue with:
    * the results of the calls it waits on, or the next user message after a finished answer. */
  private def continuation(s: Session, history: List[Msg]): Option[Input] =
    val seen = s.seen.length
    if !s.handle.isHealthy || seen == 0 || history.length <= seen + 1 || !history.startsWith(s.seen) then None
    else
      history(seen) match
        case Msg.Assistant(_, _, native) if s.reply.exists(r => replay[Turn](native).contains(r)) =>
          history.drop(seen + 1) match
            case List(Msg.ToolResults(results))
                if s.pending.nonEmpty && results.size == s.pending.size &&
                  results.map(_.callId).toSet == s.pending.toSet && s.handle.canAnswer(s.pending) =>
              Some(Input.Results(results))
            case added if s.pending.isEmpty && added.forall(_.userText.isDefined) =>
              Some(Input.Prompt(
                Providers.fitPrompt(added.flatMap(_.userText).filter(_.nonEmpty).mkString("\n\n"), promptLimit),
                added.flatMap(_.userImages),
              ))
            case _ => None
        case _ => None

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    val handle = startSession(system.getOrElse(Providers.DefaultInstructions), Nil, thinking)
    try
      handle.prompt(Providers.fitPrompt(prompt, promptLimit))
      val completion = readResponse(handle, StreamSink(_ => ()), () => false, None, fromToolResults = false)
      Reply(completion.text, completion.usage)
    finally handle.close()

private[llm] object CliSessionModel:
  /** Marks an assistant turn a CLI session produced; the payload of its [[NativeTurn]]. */
  final case class Turn(id: Long)
  private val Turns = AtomicLong()

  /** What a CLI process was started with. */
  final case class Setup(system: String, tools: List[ToolSpec], effort: Option[String], webSearch: Boolean)

  /** What a request sends to its session. */
  enum Input:
    case Prompt(text: String, images: List[ImageInput])
    case Results(results: List[ToolResult])

  /** Handle to one running CLI session (process + optional protocol session id). */
  trait SessionHandle extends AutoCloseable:
    def isHealthy: Boolean
    def canAnswer(callIds: List[String]): Boolean = true
    def prompt(text: String, images: List[ImageInput] = Nil): Unit
    def answer(result: ToolResult): Unit
