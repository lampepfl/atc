package atc

import atc.agent.{AgentUI, ContextManager, TurnOutcome}
import atc.concurrent.Locks.withLock
import atc.host.FileChange
import atc.llm.TokenUsage
import atc.sandbox.ExecutionResult

import java.io.PrintStream
import java.util.concurrent.locks.ReentrantLock

/** Emits newline-delimited JSON (`JSONL`) events to `out` for non-interactive
  * `--output json` runs (`atc -p "..." --output json`). Keeps `stdout` strictly
  * machine-readable so pipelines and CI scripts can consume events with `jq`. */
private[atc] final class JsonReporter(out: PrintStream) extends AgentUI:
  private val lock = ReentrantLock()
  private val answer = StringBuilder()
  private var roundNeedsSeparator = false

  private def emit(obj: ujson.Obj): Unit = lock.withLock:
    out.println(ujson.write(obj))
    out.flush()

  def start(version: String, model: String, mode: String, cwd: String): Unit =
    emit(ujson.Obj("type" -> "start", "version" -> version, "model" -> model, "mode" -> mode, "cwd" -> cwd))

  override def assistantDelta(text: String): Unit =
    if text.nonEmpty then
      lock.withLock:
        if roundNeedsSeparator && answer.nonEmpty then answer.append("\n\n")
        roundNeedsSeparator = false
        answer.append(text)
        emit(ujson.Obj("type" -> "delta", "text" -> text))

  override def assistantNote(text: String): Unit =
    if text.nonEmpty then emit(ujson.Obj("type" -> "note", "text" -> text))

  override def assistantEnd(): Unit = lock.withLock:
    if answer.nonEmpty then roundNeedsSeparator = true

  override def thinkingDelta(text: String): Unit =
    if text.nonEmpty then emit(ujson.Obj("type" -> "thinking", "delta" -> text))

  override def toolStart(code: String, texts: List[(String, String)]): Unit =
    emit(ujson.Obj(
      "type" -> "tool_start",
      "code" -> code,
      "texts" -> ujson.Arr.from(texts.map(_._1)),
    ))

  override def toolEnd(result: ExecutionResult, millis: Long): Unit =
    val obj = ujson.Obj(
      "type" -> "tool_end",
      "success" -> result.success,
      "millis" -> ujson.Num(millis.toDouble),
      "output" -> result.output,
    )
    result.error.foreach(err => obj("error") = err)
    emit(obj)

  def fileChanged(change: FileChange): Unit =
    emit(ujson.Obj("type" -> "file_changed", "path" -> change.path, "summary" -> change.summary))

  override def status(text: String): Unit =
    emit(ujson.Obj("type" -> "status", "text" -> text))

  override def warn(text: String): Unit =
    emit(ujson.Obj("type" -> "warn", "message" -> text))

  override def info(text: String): Unit =
    emit(ujson.Obj("type" -> "info", "message" -> text))

  def error(message: String): Unit =
    emit(ujson.Obj("type" -> "error", "message" -> message))

  private def outcomeWireName(outcome: TurnOutcome): String = outcome match
    case TurnOutcome.Finished => "finished"
    case TurnOutcome.Interrupted => "interrupted"
    case TurnOutcome.Blocked => "blocked"
    case TurnOutcome.LimitReached => "limitreached"
    case TurnOutcome.Failed => "failed"

  def result(
    outcome: TurnOutcome,
    durationSeconds: Double,
    toolCalls: Int,
    usage: TokenUsage,
    context: ContextManager.ContextUsage,
  ): Unit = lock.withLock:
    val text = answer.toString
    val ctx = ujson.Obj("tokens" -> ujson.Num(context.tokens.toDouble))
    context.window.foreach(w => ctx("window") = w)
    emit(ujson.Obj(
      "type" -> "result",
      "outcome" -> outcomeWireName(outcome),
      "exitCode" -> outcome.exitCode,
      "text" -> text,
      "durationSeconds" -> durationSeconds,
      "toolCalls" -> toolCalls,
      "usage" -> ujson.Obj(
        "input" -> ujson.Num(usage.input.toDouble),
        "output" -> ujson.Num(usage.output.toDouble),
        "cacheRead" -> ujson.Num(usage.cacheRead.toDouble),
      ),
      "context" -> ctx,
    ))
