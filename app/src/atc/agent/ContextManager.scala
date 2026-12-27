package atc.agent

import atc.llm.{ChatModel, Msg, NativeTurn, ToolCall}

import scala.annotation.tailrec

/** Estimates context usage, calibrates estimates against provider token counts,
  * and removes older exchanges when necessary. Call [[beginTurn]] once per user
  * turn to reset the overflow warning. */
final class ContextManager:
  import ContextManager.*

  @volatile private var tokenCalibration = 1.0
  private var contextDropped = 0
  private var contextOverflowWarned = false

  /** Start a user turn. Context overflow is advisory and may be reported once
    * again on a later turn if it remains unresolved. */
  def beginTurn(): Unit = contextOverflowWarned = false

  /** Clear conversation-derived accounting. */
  def reset(): Unit =
    tokenCalibration = 1.0
    contextDropped = 0
    contextOverflowWarned = false

  /** A new model may use a different tokenizer. Conversation/drop accounting
    * remains valid, but calibration learned from the old model does not. */
  def modelChanged(): Unit = tokenCalibration = 1.0

  /** The ratio of the provider's token count to the estimate for the last calibrated
    * request; multiplying an estimate by it predicts the provider's count. */
  def calibration: Double = tokenCalibration

  /** Correct the character-based estimate with the prompt count reported by a
    * completed provider request. Small counts are too noisy to be useful. */
  def calibrate(inputTokens: Long, estimatedInput: Long): Unit =
    if inputTokens >= CalibrationMinTokens && estimatedInput > 0 then
      tokenCalibration = (inputTokens.toDouble / estimatedInput).max(0.25).min(8.0)

  /** Estimate what the next request would use without changing history. */
  def contextUsage(fixedTokens: Long, history: List[Msg], model: ModelContext): ContextUsage =
    val raw = fixedTokens + history.iterator.map(estimateFor(_, model)).sum
    ContextUsage((raw * tokenCalibration).round, model.contextWindow)

  /** Detailed breakdown of the next request's context estimate: fixed overhead vs history,
    * calibration factor, output reserve, and total tokens. */
  def contextBreakdown(fixedTokens: Long, history: List[Msg], model: ModelContext): ContextBreakdown =
    val historyRaw = history.iterator.map(estimateFor(_, model)).sum
    val fixed = (fixedTokens * tokenCalibration).round
    val total = ((fixedTokens + historyRaw) * tokenCalibration).round
    val hist = (total - fixed).max(0L)
    val reserve = model.contextWindow.map(w => outputReserve(w, model.maxOutputTokens))
    ContextBreakdown(total, fixed, hist, model.contextWindow, reserve, tokenCalibration)

  /** Uncalibrated token budget reserved for recent verbatim exchanges during compaction. */
  def compactionBudget(fixedTokens: Long, model: ModelContext, keepRatio: Double): Long =
    model.contextWindow.fold(0L): window =>
      val allowance = inputAllowance(window, model.maxOutputTokens)
      val usableHistory = ((allowance.toDouble / tokenCalibration).toLong - fixedTokens).max(0L)
      (usableHistory.toDouble * keepRatio).toLong

  /** Check whether a compaction request fits within `model`'s input allowance.
    * Returns `Right(())` if it fits (or if `model` has no configured window), or
    * `Left(message)` naming the required tokens and allowance when it would overflow. */
  def transcriptFits(promptTokens: Long, transcriptTokens: Long, model: ModelContext): Either[String, Unit] =
    model.contextWindow match
      case None => Right(())
      case Some(window) =>
        val allowance = inputAllowance(window, model.maxOutputTokens)
        val needed = ((promptTokens + transcriptTokens) * tokenCalibration).round
        if needed <= allowance then Right(())
        else
          Left(
            s"the transcript to summarize (about ${atc.ui.Format.count(needed)} tokens) exceeds the ${model.alias} " +
              s"input allowance (${atc.ui.Format.count(allowance.max(0L))}); run /compact with a model that has a larger context " +
              "window, or start over with /new"
          )

  /** Whether automatic compaction should trigger given `usage`, `model`, `threshold`, and `retryAt`.
    * Compares against `min(window * threshold, inputAllowance)` so thresholds above the input
    * allowance still trigger compaction before ordinary trimming cuts history. */
  def shouldAutoCompact(
    usage: ContextUsage,
    model: ModelContext,
    threshold: Double,
    retryAt: Long,
  ): Boolean =
    threshold > 0 && usage.tokens >= retryAt && usage.window.exists: window =>
      val allowance = inputAllowance(window, model.maxOutputTokens)
      allowance > 0 &&
      usage.tokens.toDouble >= (window.toDouble * threshold).min(allowance.toDouble)

  /** Fit history to the model's input allowance. The result holds the history to send,
    * the uncalibrated estimate of that request, to pass to [[calibrate]] once the provider
    * has counted it, and warnings for the user. When messages are dropped, the first one
    * left starts with a cut notice giving the conversation's total of dropped messages,
    * followed by the `retained` task context, for which room is reserved. */
  def prepare(fixedTokens: Long, history: List[Msg], model: ModelContext, retained: => String): Preparation =
    // Serializing task state and recent requests is only necessary on overflow.
    lazy val taskContext = retained
    // A maxTokens larger than the window leaves no room at all and raises the
    // warning below, which names both settings.
    val allowance = model.contextWindow.map: window =>
      Allowance(window, outputReserve(window, model.maxOutputTokens), inputAllowance(window, model.maxOutputTokens))
    val sizes = history.map(estimateFor(_, model))
    val historyTokens = sizes.sum
    val (fitted, dropped) = allowance match
      case Some(a) =>
        val budget = (a.input / tokenCalibration).toLong - fixedTokens
        if historyTokens <= budget then (history, 0)
        else
          // A cut rewrites the first message and so every cached prefix after it. Cutting to
          // part of the budget leaves room for the next rounds before another cut.
          val target = ((budget - estimateTokens(taskContext)) * CutTarget).toLong
          fitWithSizes(history, sizes, historyTokens, target)
      case None => (history, 0)
    contextDropped += dropped
    val preparedHistory = fitted match
      case Msg.User(text, images) :: rest if dropped > 0 =>
        val notes =
          if taskContext.isEmpty then ""
          else s"\n\n[retained task context; current user instructions take precedence]\n$taskContext"
        Msg.User(s"${AgentMessages.contextCutNotice(contextDropped)}$notes\n\n$text", images) :: rest
      case other => other

    // The estimate of what will actually be sent, for the overflow check and calibration.
    val preparedHistoryTokens =
      if dropped == 0 then historyTokens
      else
        val kept = sizes.drop(dropped)
        preparedHistory match
          case head :: _ if kept.nonEmpty => kept.tail.sum + estimateFor(head, model)
          case _ => preparedHistory.map(estimateFor(_, model)).sum
    val estimatedInput = fixedTokens + preparedHistoryTokens
    val calibratedInput = (estimatedInput * tokenCalibration).round

    val droppedWarning =
      allowance.filter(_ => dropped > 0).map(a => AgentMessages.contextDroppedWarning(model.alias, a.window, dropped))
    val overflowWarning =
      allowance.filter(a => calibratedInput > a.input && !contextOverflowWarned).map: a =>
        contextOverflowWarned = true
        val cause =
          if (fixedTokens * tokenCalibration).round > a.input then AgentMessages.ContextOverflowCause.FixedPrompt
          else AgentMessages.ContextOverflowCause.RetainedExchange
        AgentMessages.contextOverflowWarning(
          model.alias,
          a.window,
          cause,
          calibratedInput,
          a.input,
          a.reserve,
          model.maxOutputTokens,
        )

    Preparation(preparedHistory, estimatedInput, droppedWarning.toList ++ overflowWarning)

object ContextManager:
  /** Minimum fraction (`1 / OutputReserveDivisor`) of the window reserved for the answer. */
  val OutputReserveDivisor = 8L

  /** Leave room for the configured answer and at least one eighth of the window. */
  def outputReserve(
    window: Int,
    maxOutputTokens: Option[Int]
  ): Long = (window.toLong / OutputReserveDivisor).max(maxOutputTokens.fold(0L)(_.toLong))

  /** What a request may use of the window: everything but the [[outputReserve]]. Every
    * request, compaction included, is measured against it. */
  def inputAllowance(window: Int, maxOutputTokens: Option[Int]): Long =
    window.toLong - outputReserve(window, maxOutputTokens)

  /** The share of the history budget a cut leaves, so that cuts are rare and caches last. */
  val CutTarget = 0.75

  /** Below this many prompt tokens a completion is not used to calibrate the estimator. */
  val CalibrationMinTokens = 200L

  final case class ModelContext(
    alias: String,
    providerKey: String,
    ref: String,
    contextWindow: Option[Int] = None,
    maxOutputTokens: Option[Int] = None,
  )

  object ModelContext:
    def from(model: ChatModel): ModelContext =
      ModelContext(model.alias, model.providerKey, model.ref, model.contextWindow, model.maxOutputTokens)

  final case class ContextUsage(tokens: Long, window: Option[Int])

  final case class ContextBreakdown(
    tokens: Long,
    fixedTokens: Long,
    historyTokens: Long,
    window: Option[Int],
    outputReserve: Option[Long],
    calibration: Double,
  )

  /** A model's window, the part reserved for the answer, and what is left for the request. */
  private final case class Allowance(window: Int, reserve: Long, input: Long)

  final case class Preparation(history: List[Msg], estimatedInput: Long, warnings: List[String])

  private[agent] inline val CharsPerToken = StreamRate.CharsPerToken

  /** A rough token count: about four characters per token, corrected at run
    * time by [[ContextManager]]'s calibration against provider counts. */
  inline def estimateTokens(text: String): Long = (text.length.toLong + CharsPerToken - 1) / CharsPerToken

  /** Estimate a neutral message, including per-message framing. */
  def estimateTokens(msg: Msg): Long = estimateTokens(msg, replayed = _ => true)

  /** Model-aware estimate: native replay data from another model is not sent. */
  def estimateTokens(msg: Msg, providerKey: String, modelRef: String): Long =
    estimateTokens(msg, replayed = _.isFor(providerKey, modelRef))

  private def estimateFor(msg: Msg, model: ModelContext): Long =
    estimateTokens(msg, model.providerKey, model.ref)

  private def estimateTokens(msg: Msg, replayed: NativeTurn => Boolean): Long = msg match
    case Msg.User(text, images) => estimateTokens(text) + images.map(_.estimatedTokens).sum + 4
    case Msg.Continuation(text) => estimateTokens(text) + 4
    case Msg.Monitor(text) => estimateTokens(text) + 4
    case Msg.Assistant(text, calls, native) => estimateAssistantTokens(text, calls, native.filter(replayed))
    case Msg.ToolResults(results) =>
      results.map(result => estimateTokens(result.output) + result.images.map(_.estimatedTokens).sum + 12).sum + 4

  private def estimateAssistantTokens(
    text: String,
    calls: List[ToolCall],
    native: Option[NativeTurn],
  ): Long =
    val neutral = estimateTokens(text) + calls.map(call => estimateTokens(call.arguments) + 12).sum
    // A request contains either the exact native payload or the neutral
    // text/calls, never both. The larger estimate is conservative without
    // double-counting every assistant turn.
    neutral.max(native.map(turn => (turn.payloadChars + 3L) / 4).getOrElse(0L)) + 4

  /** Preserve the largest suffix of whole user exchanges within the budget.
    * When `keepLatest` is set, the latest exchange survives even if it exceeds
    * the budget. Continuations and tool results never introduce a boundary. */
  def splitForCompaction(
    history: List[Msg],
    budget: Long,
    estimate: Msg => Long = ContextManager.estimateTokens,
    keepLatest: Boolean = false,
  ): (List[Msg], List[Msg]) =
    val sizes = history.map(estimate)
    history.splitAt(cutIndex(history, sizes, sizes.sum, budget, keepLatest))

  /** Cut history to an estimated token budget by dropping whole exchanges
    * from the front. A cut starts at a real user message, and the last real
    * user message plus everything following it is always retained. Linear in
    * the history length, estimating each message once. */
  def fitToContext(
    history: List[Msg],
    budget: Long,
    estimate: Msg => Long = ContextManager.estimateTokens,
  ): (List[Msg], Int) =
    val sizes = history.map(estimate)
    fitWithSizes(history, sizes, sizes.sum, budget)

  private def fitWithSizes(history: List[Msg], sizes: List[Long], total: Long, budget: Long): (List[Msg], Int) =
    val start = if total <= budget then 0 else cutIndex(history, sizes, total, budget, keepLatest = true)
    (history.drop(start), start)

  /** Find the first user boundary whose suffix fits. If none fits, keep the
    * final exchange for ordinary trimming and any inputs still awaiting delivery. */
  private def cutIndex(history: List[Msg], sizes: List[Long], total: Long, budget: Long, keepLatest: Boolean): Int =
    @tailrec
    def scan(messages: List[Msg], sizes: List[Long], remaining: Long, index: Int, lastUser: Int): Int =
      messages match
        case Nil => if keepLatest then lastUser else index
        case (_: Msg.User) :: rest =>
          if remaining <= budget then index
          else scan(rest, sizes.tail, remaining - sizes.head, index + 1, index)
        case _ :: rest => scan(rest, sizes.tail, remaining - sizes.head, index + 1, lastUser)
    scan(history, sizes, total, 0, 0)
