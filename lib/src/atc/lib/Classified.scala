package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 30
// @section Classified data

// @api Classified
// @short Opaque confidential value (`toString` is `Classified(***)`): transform via read-only `map`/`flatMap`/`zip`; send only to `println`, `writeClassified`, `rememberClassified`, `classifiedChat`, `httpPostClassified`, or `secretHeaders`.
// @full Confidential data: you can compute with it but never see it.
//
//   `map` and `flatMap` accept functions that may capture only **read-only**
//   capabilities. Within them, you can compute freely, use local `var`s and
//   arrays, and read files. You can never write, run a command, use the network,
//   `println`, normal-model `chat` or `ask`, because each of those needs a full
//   capability. Whatever you compute stays classified; `toString` shows
//   `Classified(***)`. Whatever the function throws, a stack overflow included,
//   stays inside too: the result is a failed `Classified`, and no `try` around
//   `map` sees it. Only the signals that stop an interrupted or timed-out run
//   pass through.
//
//   Do not make nontermination, timeouts, timing or resource consumption depend
//   on a secret; those side channels are not prevented.
//
//   The only supported destinations are `println` (the user sees the value while
//   you still see `Classified(***)`), `writeClassified` (to a classified file),
//   `rememberClassified` / `MemoryEntry.writeClassified` (to classified memory),
//   `classifiedChat` with the classified model, and `httpPostClassified` or
//   `secretHeaders` to an allowed host. Calls carrying classified input return a
//   `Classified` response.
//
//   {{{
//   val secret = readClassified(".env")          // Classified[String]
//   val upper  = secret.map(_.toUpperCase)       // ok, stays classified
//   val n      = secret.map(s => s.length * 2)   // ok
//   println(secret)                              // the user sees it; you don't
//   }}}
// @code abstract class Classified[+T]
@assumeSafe
abstract class Classified[+T] private[atc] ():
  // @api Classified.map
  // @show
  def map[B](op: T ->{any.rd} B): Classified[B]
  // @end

  // @api Classified.flatMap
  // @show
  def flatMap[B](op: T ->{any.rd} Classified[B]): Classified[B]
  // @end

  // @api Classified.zip
  // @short Combine two classified values.
  // @code def zip[B](that: Classified[B]): Classified[(T, B)]
  def zip[B](that: Classified[B]): Classified[(T, B)] = flatMap(a => that.map(b => (a, b)))

@assumeSafe
trait ClassifiedApi:
  // @api classify
  // @short Wrap a plain value as `Classified`.
  // @show
  def classify[T](value: T): Classified[T]
  // @end

  // @api classifiedChat
  // @short Ask the configured isolated classified model (pure; usable inside `Classified.map`; fails if unconfigured).
  // @full Ask the configured classified model. The `String` overload is capability-free and
  //   may be called inside `Classified.map`; the `Classified` overload keeps the answer
  //   `Classified`. Fails if no classified model is configured.
  // @show
  def classifiedChat(message: String): String
  def classifiedChat(message: Classified[String]): Classified[String]
  // @end
