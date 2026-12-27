// The REPL's `Rendering` is `private[repl]`, so a subclass has to live in its
// package. This is the only file outside `atc.*`; keep it minimal.
package dotty.tools.repl

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Denotations.Denotation
import dotty.tools.dotc.reporting.{Diagnostic, NoExplanation}
import dotty.vendored.fansi

/** REPL value renderer that mirrors the stock renderer while truncating outputs
  * beyond `maxChars`. Agent snippets frequently bind whole files or command outputs
  * to top-level `val`s; echoing them verbatim duplicates printed output and wastes
  * context tokens.
  *
  * Also tracks whether an evaluation threw an uncaught exception: the REPL reports
  * uncaught exceptions as ordinary rendered text via [[renderError]], making this
  * the single authoritative hook to detect evaluation failure. */
final class CappedRendering(parent: Option[ClassLoader], maxChars: Int) extends Rendering(parent):
  /** True if an uncaught exception was rendered since the last [[resetThrew]]. */
  @volatile var threw: Boolean = false
  def resetThrew(): Unit = threw = false

  /** Render an uncaught snippet exception with host and runtime stack frames stripped.
    * Only REPL-rendered traces are trimmed; text printed by the snippet stays verbatim. */
  override def renderError(thr: Throwable, d: Denotation)(using Context): Diagnostic =
    threw = true
    val diag = super.renderError(thr, d)
    Diagnostic(NoExplanation(atc.sandbox.ExecutionResult.trimStackFrames(diag.message)), diag.pos, diag.level)

  private def truncated(kept: String, omitted: Int): fansi.Str =
    fansi.Str(s"$kept… [$omitted more characters not shown; println the value to see all]")

  override def replStringOf(value: Object, prefixLength: Int)(using Context): fansi.Str =
    // Avoid materializing a huge `fansi.Str` (which allocates a parallel Long array) for large values.
    value match
      case s: String if s.length > maxChars =>
        val slice = atc.TextFiles.takeChars(s, (maxChars + 2).min(s.length))
        val rendered = super.replStringOf(slice, prefixLength).plainText
        val kept = atc.TextFiles.takeChars(rendered, maxChars)
        val omitted = (rendered.length - kept.length) + (s.length - slice.length)
        truncated(kept, omitted)
      case j: atc.lib.Json =>
        val prefix = atc.sandbox.ExecutionResult.renderJsonPrefix(j, maxChars + 1)
        if prefix.length <= maxChars then fansi.Str(prefix)
        else
          val kept = atc.TextFiles.takeChars(prefix, maxChars)
          fansi.Str(s"$kept… [truncated; println the value to see all]")
      case _ =>
        val full = super.replStringOf(value, prefixLength)
        if full.length <= maxChars then full
        else
          val text = full.plainText // same length as `full`
          val kept = atc.TextFiles.takeChars(text, maxChars)
          truncated(kept, text.length - kept.length)
