package atc.agent

import scala.collection.mutable.ArrayDeque

/** Live output tokens per second, estimated from streamed reasoning and reply text.
  * Providers can batch several tokens in a delta or split one across deltas. Sample
  * cumulative character counts at most four times a second over a two-second window.
  * The first arrival is the baseline, excluding the wait for the model to start. */
private[atc] final class StreamRate(nanoTime: () => Long = () => System.nanoTime()):
  private val interval = 250_000_000L
  private val window = 2_000_000_000L
  private val samples = ArrayDeque.empty[(time: Long, chars: Long)]
  private var chars = 0L
  private var rate = Option.empty[Long]

  /** Returns a new reading only when a sample is due. */
  def record(delta: String): Option[Long] =
    if delta.isEmpty then None
    else
      chars += delta.length
      val now = nanoTime()
      if samples.nonEmpty && now - samples.last.time < interval then None
      else
        samples.removeHeadWhile(s => now - s.time >= window)
        rate = samples.headOption.map: first =>
          val tokens = (chars - first.chars).toDouble / StreamRate.CharsPerToken
          (tokens * 1e9 / (now - first.time)).round
        samples.append((now, chars))
        rate

  /** A stalled stream ages out even when no more deltas arrive. */
  def current: Option[Long] = rate.filter(_ => nanoTime() - samples.last.time < window)

  def reset(): Unit =
    samples.clear()
    chars = 0L
    rate = None

private[atc] object StreamRate:
  /** The estimate of a token's length that context accounting uses too. */
  inline val CharsPerToken = 4
