package atc.agent

import atc.llm.ImageInput
import atc.sandbox.ExecutionResult

/** Terminal callbacks for streaming agent turns and tool execution. */
trait AgentUI:
  def assistantDelta(text: String): Unit
  /** Out-of-band status note during streaming (such as `"web search"`); empty string marks a paragraph break. */
  def assistantNote(text: String): Unit
  def assistantEnd(): Unit
  /** Incremental reasoning delta when streamed by the provider. */
  def thinkingDelta(text: String): Unit
  /** Signal the start of a `run_scala` invocation with its source code and named `texts`. */
  def toolStart(code: String, texts: List[(String, String)]): Unit
  /** Signal completion of a `run_scala` invocation; `millis` excludes user wait time. */
  def toolEnd(result: ExecutionResult, millis: Long): Unit
  def status(text: String): Unit
  def warn(text: String): Unit
  /** Routine informational notice (e.g. healthy automatic compaction). Defaults to [[warn]]
    * for minimal/recording implementations while interactive UIs render it without a warning icon. */
  def info(text: String): Unit = warn(text)
  /** Notify that queued mid-turn steering input entered the conversation at a tool boundary. */
  def inputAccepted(text: String): Unit = ()
  /** Notify that queued mid-turn steering input (possibly with images) entered the conversation. */
  def inputAccepted(text: String, images: List[ImageInput]): Unit =
    val display =
      if images.isEmpty then text
      else List(text, images.map(_.placeholder).mkString(" ")).filter(_.nonEmpty).mkString(" ")
    inputAccepted(display)
  /** Notify that a background monitor message was appended to the conversation. */
  def monitorMessage(text: String): Unit = ()
  /** Prompt the user to extend the per-turn tool-call budget by another `budget` calls
    * after `used` calls have already executed. */
  def confirmMoreToolCalls(used: Int, budget: Int): Boolean = false
