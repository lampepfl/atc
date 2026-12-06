package atc.sandbox

import atc.llm.ImageInput
import atc.perms.Mode

/** What one evaluation of agent code produced.
  * `replOutput` holds the REPL-only portion (compiler diagnostics, echoed values, traces)
  * without agent prints; `None` means `output` contains no separately streamed prints. */
final case class ExecutionResult(
  success: Boolean,
  output: String,
  error: Option[String] = None,
  images: List[ImageInput] = Nil,
  replOutput: Option[String] = None,
):
  /** REPL output without agent prints, defaulting to `output` when prints were not split out. */
  def replText: String = replOutput.getOrElse(output)

  /** What the agent gets to see. */
  def render: String =
    val parts = List(
      Some(output).filter(_.nonEmpty),
      error.map(e => s"ERROR: $e"),
    ).flatten
    if parts.nonEmpty then parts.mkString("\n")
    else if success then "(no output)"
    else "(failed, no output)"

object ExecutionResult:
  /** A run that failed with `error` before producing output. */
  def failed(error: String): ExecutionResult = ExecutionResult(false, "", Some(error))

  private val hostFrame = """^\s+at (atc\.|java\.|jdk\.|scala\.|dotty\.|sun\.).*$""".r
  private[sandbox] val ElidedFrame = """^\.\.\. \d+ (more|elided)$""".r

  /** Drop stack frames that point into the host or the runtime from a trace the REPL
    * renders; frames in agent code (`rs$line$N`) are kept because they locate the
    * failing line. Printed output is never passed here. */
  def trimStackFrames(text: String): String =
    if !text.contains("at ") && !text.contains("... ") then text // ordinary output: no frame to drop
    else
      text.linesIterator
        .filterNot: l =>
          hostFrame.matches(l) ||
            (l.nonEmpty && Character.isWhitespace(l.charAt(0)) && ElidedFrame.matches(l.stripLeading))
        .mkString("\n")

/** Wall-clock accounting for the execution timeout: time spent waiting for the
  * user (permission prompts, questions) or for a command the agent runs does not
  * count. Pauses nest: the clock runs again when the outermost one ends. */
final class ExecutionClock:
  private var pausedNanos: Long = 0L
  /** Timestamp when the outermost active pause began (valid only while `depth > 0`). */
  private var pauseStart: Long = 0L
  private var depth: Int = 0

  def pause(): Unit = synchronized:
    if depth == 0 then pauseStart = System.nanoTime()
    depth += 1

  def resume(): Unit = synchronized:
    if depth > 0 then
      depth -= 1
      if depth == 0 then pausedNanos += System.nanoTime() - pauseStart

  /** Nanoseconds spent paused since the last `reset()`, including an open pause. */
  def paused: Long = synchronized(pausedNanos + (if depth > 0 then System.nanoTime() - pauseStart else 0L))

  def reset(): Unit = synchronized:
    pausedNanos = 0L
    pauseStart = 0L
    depth = 0

final case class SandboxConfig(
  safeMode: Boolean = true,
  /** Which capabilities the preamble hands to the agent (see `ReplSession.preambleChunks`). */
  mode: Mode = Mode.Full,
  executionTimeoutMs: Option[Long] = Some(300000L),
  /** Longest rendering of a top-level definition's value the REPL echoes
    * (`val x: T = ...`); longer values are cut. Printed output is unaffected. */
  maxEchoChars: Int = 2000,
)
