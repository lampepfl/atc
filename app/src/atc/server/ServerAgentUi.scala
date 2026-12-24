package atc.server

import atc.agent.{AgentUI, StreamRate}
import atc.concurrent.Locks.withLock
import atc.llm.ImageInput
import atc.protocol.ServerEvent
import atc.sandbox.ExecutionResult

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.locks.ReentrantLock

/** Bridges [[AgentUI]] streaming callbacks to server protocol JSONL events. */
private[server] final class ServerAgentUi(
  emit: ServerEvent => Unit,
  nextToolId: AtomicInteger,
  streamRate: StreamRate = StreamRate(),
) extends AgentUI:
  // Cancellation can end the stream on the turn thread while a provider callback is finishing.
  private val streamLock = ReentrantLock()
  @volatile private var currentToolId: Int = 0
  @volatile var onToolCompleted: () => Unit = () => ()
  @volatile var onConfirmMoreToolCalls: (Int, Int) => Boolean = (_, _) => false

  def startUserRun(code: String): Unit =
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(ServerProtocol.toolStart(id, "/run", code, Nil))

  override def assistantDelta(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then emit(ServerEvent.Delta(text, streamRate.record(text)))
  override def assistantNote(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then streamRate.reset()
    emit(ServerEvent.Note(text))
  override def assistantEnd(): Unit = streamLock.withLock:
    streamRate.reset()
    emit(ServerEvent.AssistantEnd())
  override def thinkingDelta(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then emit(ServerEvent.Thinking(text, streamRate.record(text)))
  override def toolStart(code: String, texts: List[(String, String)]): Unit =
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(ServerProtocol.toolStart(id, "run_scala", code, texts))
  override def toolEnd(result: ExecutionResult, millis: Long): Unit =
    emit(ServerProtocol.toolEnd(currentToolId, result, millis))
    onToolCompleted()
  override def status(text: String): Unit =
    emit(ServerEvent.Status(text))
  override def warn(text: String): Unit =
    emit(ServerEvent.Warn(text))
  override def info(text: String): Unit =
    emit(ServerEvent.Info(text))
  override def inputAccepted(text: String): Unit =
    emit(ServerProtocol.inputAccepted(text))
  override def inputAccepted(text: String, images: List[ImageInput]): Unit =
    emit(ServerProtocol.inputAccepted(text, images))
  override def monitorMessage(text: String): Unit =
    emit(ServerEvent.MonitorMessage(text))
  override def confirmMoreToolCalls(used: Int, budget: Int): Boolean =
    onConfirmMoreToolCalls(used, budget)
