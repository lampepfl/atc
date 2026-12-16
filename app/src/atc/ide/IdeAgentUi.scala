package atc.ide

import atc.agent.{AgentUI, StreamRate}
import atc.concurrent.Locks.withLock
import atc.llm.ImageInput
import atc.sandbox.ExecutionResult

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.locks.ReentrantLock

/** Bridges [[AgentUI]] streaming callbacks to IDE protocol JSONL events. */
private[ide] final class IdeAgentUi(
  emit: ujson.Obj => Unit,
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
    emit(IdeProtocol.toolStart(id, "/run", code, Nil))

  override def assistantDelta(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then emit(IdeProtocol.delta(text, streamRate.record(text)))
  override def assistantNote(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then streamRate.reset()
    emit(IdeProtocol.note(text))
  override def assistantEnd(): Unit = streamLock.withLock:
    streamRate.reset()
    emit(IdeProtocol.assistantEnd())
  override def thinkingDelta(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then emit(IdeProtocol.thinking(text, streamRate.record(text)))
  override def toolStart(code: String, texts: List[(String, String)]): Unit =
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(IdeProtocol.toolStart(id, "run_scala", code, texts))
  override def toolEnd(result: ExecutionResult, millis: Long): Unit =
    emit(IdeProtocol.toolEnd(currentToolId, result.copy(output = result.replText), millis))
    onToolCompleted()
  override def status(text: String): Unit =
    emit(IdeProtocol.status(text))
  override def warn(text: String): Unit =
    emit(IdeProtocol.warn(text))
  override def info(text: String): Unit =
    emit(IdeProtocol.info(text))
  override def inputAccepted(text: String): Unit =
    emit(IdeProtocol.inputAccepted(text))
  override def inputAccepted(text: String, images: List[ImageInput]): Unit =
    emit(IdeProtocol.inputAccepted(text, images))
  override def monitorMessage(text: String): Unit =
    emit(IdeProtocol.monitorMessage(text))
  override def confirmMoreToolCalls(used: Int, budget: Int): Boolean =
    onConfirmMoreToolCalls(used, budget)
