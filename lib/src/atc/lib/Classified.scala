package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 30
// @section Classified data

// @api Sealed
// @short Token for opening classified values inside a classified block.
// @code abstract class Sealed extends caps.ExclusiveCapability
@assumeSafe
abstract class Sealed private[atc] () extends caps.ExclusiveCapability

// @api Classified
// @short Confidential result. Transform with map or use reveal inside classified { ... }.
// @full A mapped result stays classified. The callback may capture only read-only views.
//   Failures stay inside the value, including fatal errors, except for execution stop signals.
//   Avoid secret-dependent timing, nontermination and resource consumption.
//   `println` shows the value to the user and `Classified(***)` to the model.
//   Save it with `writeClassified` or `rememberClassified` where permitted.
// @code abstract class Classified[+T]
@assumeSafe
abstract class Classified[+T] private[atc] ():
  // @api Classified.map
  // @show
  def map[B](op: T ->{any.rd} B): Classified[B]
  // @end

@assumeSafe
trait ClassifiedApi:
  // @api classify
  // @short Wrap a plain value as `Classified`.
  // @show
  def classify[T](value: T): Classified[T]
  // @end

  // @api classified
  // @short Read classified files and open classified values inside a read-only block. Its result stays classified.
  // @full Inside the block use `read`, `ls`, `walk`, `grep`, `grepRecursive`, `search` and
  //   `execReadOnly` on classified paths. Commands require OS confinement and cannot access the
  //   network. The block may capture only read-only views. It cannot print, write, ask for
  //   permissions or use normal chat. Failures stay classified as with `Classified.map`.
  //   {{{
  //   val secret = classified { read(".env") }
  //   val summary = classified { classifiedChat("Summarize " + secret.reveal) }
  //   println(summary)
  //   }}}
  // @show
  def classified[T](using FileSystem, Exec^)(op: (Sealed^, FileSystem, Exec^) ?->{any.rd} T): Classified[T]
  // @end

  // @api reveal
  // @short Open a classified value only inside a classified block.
  // @show
  extension [T](c: Classified[T]) def reveal(using Sealed^): T
  // @end

  // @api classifiedChat
  // @short Ask the trusted classified model inside classified or map. Fails if unconfigured.
  // @show
  def classifiedChat(message: String): String
  // @end
