package atc.sandbox

import atc.concurrent.StateRef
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

  /** Bounded prefix rendering of `atc.lib.Json` for `CappedRendering` (which lives in `dotty.tools.repl`). */
  def renderJsonPrefix(value: atc.lib.Json, maxChars: Int): String =
    atc.lib.JsonCodec.renderPrefix(value, maxChars)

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
  private val state = StateRef(ExecutionClock.State())

  def pause(): Unit =
    state.update: s =>
      if s.depth == 0 then s.copy(pauseStart = System.nanoTime(), depth = 1)
      else s.copy(depth = s.depth + 1)

  def resume(): Unit =
    state.update: s =>
      if s.depth <= 0 then s
      else if s.depth == 1 then s.copy(pausedNanos = s.pausedNanos + (System.nanoTime() - s.pauseStart), depth = 0)
      else s.copy(depth = s.depth - 1)

  /** Nanoseconds spent paused since the last `reset()`, including an open pause. */
  def paused: Long =
    val s = state.get
    s.pausedNanos + (if s.depth > 0 then System.nanoTime() - s.pauseStart else 0L)

  def reset(): Unit = state.set(ExecutionClock.State())

object ExecutionClock:
  private final case class State(pausedNanos: Long = 0L, pauseStart: Long = 0L, depth: Int = 0)

final case class SandboxConfig(
  safeMode: Boolean = true,
  /** Which capabilities the preamble hands to the agent (see `ReplSession.preambleChunks`). */
  mode: Mode = Mode.Full,
  executionTimeoutMs: Option[Long] = Some(300000L),
  /** Longest rendering of a top-level definition's value the REPL echoes
    * (`val x: T = ...`); longer values are cut. Printed output is unaffected. */
  maxEchoChars: Int = 2000,
)
