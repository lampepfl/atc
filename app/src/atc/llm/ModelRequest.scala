package atc.llm

import atc.Threads
import atc.concurrent.StateRef

import java.util.concurrent.{CompletableFuture, ExecutionException}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import scala.util.Using
import scala.util.control.NonFatal

/** One active model request per agent. The caller blocks until the worker finishes or
  * `recheck()` finds the request cancelled; cancellation wakes the caller, interrupts the
  * worker and closes its stream. */
private[atc] final class ModelRequest:
  /** A request whose worker was started. */
  private final class Pending(
    val cancelled: () => Boolean,
    val thread: Thread,
    val scope: ModelRequest.Scope,
    val done: CompletableFuture[Any],
  )
  private val pending = StateRef[Option[Pending]](None)

  /** `cancelled` is evaluated before the worker starts, once it is registered (so a
    * `recheck()` that raced the start is not lost), on every `recheck()` and after the
    * worker returns; it is not polled while the worker runs. */
  def run[A](cancelled: () => Boolean)(operation: => A): A =
    if cancelled() then throw CancelledException()
    val scope = ModelRequest.Scope()
    val done = CompletableFuture[Any]()
    val activeRef = AtomicReference[Pending]()
    val work: Runnable = () =>
      ModelRequest.current.set(scope)
      try done.complete(operation)
      catch
        // The interrupt of a cancelled request is not `NonFatal`, but it ends the worker quietly.
        case e: InterruptedException => done.completeExceptionally(e)
        case NonFatal(e) => done.completeExceptionally(e)
        case e => // a fatal error still reaches the caller, then ends the worker as it would have
          done.completeExceptionally(e)
          throw e
      finally
        ModelRequest.current.remove()
        Option(activeRef.get()).foreach(release)
    // Platform daemon thread (at most one per agent): interrupting a JDK 21+ virtual thread
    // blocked in `NioSocketImpl` closes the underlying socket, which can disrupt a shared HTTP/2
    // OkHttp connection. `scope.cancel()` cleanly cancels only this request's HTTP call.
    val thread = Threads.daemon("atc-model-request")(work)
    val active = Pending(cancelled, thread, scope, done)
    val busy = pending.modify:
      case some @ Some(existing) if existing.thread.isAlive => (some, true)
      case _ => (Some(active), false)
    if busy then
      throw IllegalStateException("The previous model request is still stopping; try again shortly.")
    activeRef.set(active)
    thread.start()
    def stopped(e: CancelledException): Nothing =
      stop(active)
      try thread.join(250)
      catch case _: InterruptedException => Thread.currentThread().interrupt()
      throw e
    try
      if cancelled() then throw CancelledException()
      val result = done.get()
      // The operation has finished, even if its worker has not exited yet.
      release(active)
      if cancelled() then throw CancelledException()
      result.asInstanceOf[A]
    catch
      case e: ExecutionException =>
        Option(e.getCause).getOrElse(e) match
          case c: CancelledException => stopped(c)
          case c =>
            release(active)
            throw c
      case e: CancelledException => stopped(e)
      case _: InterruptedException =>
        stop(active)
        try thread.join(250)
        catch case _: InterruptedException => ()
        Thread.currentThread().interrupt()
        throw CancelledException()

  /** Wait up to `millis` for a previously cancelled worker to finish tearing down before
    * starting the next round (e.g., mid-turn steering). */
  def awaitIdle(millis: Long): Unit =
    val cancelled = pending.get.filter(_.done.isDone).map(_.thread)
    cancelled.foreach: t =>
      if t.isAlive then
        try t.join(millis)
        catch case _: InterruptedException => Thread.currentThread().interrupt()

  /** Something the pending request's `cancelled` predicate observes has changed: evaluate
    * it now, and if it holds wake the caller (which throws `CancelledException`) and stop
    * the worker. Called from the threads that record an interrupt or queue input. */
  def recheck(): Unit =
    pending.get.foreach(p => if p.cancelled() then stop(p))

  private def release(active: Pending): Unit = pending.update:
    case Some(current) if current eq active => None
    case other => other

  private def stop(active: Pending): Unit =
    active.done.completeExceptionally(CancelledException())
    active.scope.cancel()
    active.thread.interrupt()

private[atc] object ModelRequest:
  private val current = ThreadLocal[Scope]()

  /** Wait until the SDK stream `completion` finishes, registered with the request so that
    * cancelling it closes the stream (`closeStream`), even before its response headers arrive.
    * A failure of the stream is thrown as it is, not wrapped. */
  def awaitStream(closeStream: () => Unit)(completion: => CompletableFuture[?]): Unit =
    val stream: AutoCloseable = () => closeStream()
    withResource(stream): _ =>
      try
        completion.get()
        ()
      catch case error: ExecutionException => throw Option(error.getCause).getOrElse(error)

  private final class Scope:
    private val stopped = AtomicBoolean(false)
    private val resource = AtomicReference[AutoCloseable]()
    private val transport = AtomicReference[AutoCloseable]()

    def checkActive(): Unit = if stopped.get() then throw CancelledException()

    def attachTransport(value: AutoCloseable): Unit =
      transport.set(value)
      if stopped.get() then cancel()

    def detachTransport(value: AutoCloseable): Unit =
      transport.compareAndSet(value, null)
      ()

    def attach(value: AutoCloseable): Unit =
      resource.set(value)
      if stopped.get() then
        cancel()
        throw CancelledException()

    def detach(value: AutoCloseable): Unit =
      resource.compareAndSet(value, null)
      ()

    def cancel(): Unit =
      stopped.set(true)
      // Cancel the HTTP call before closing the SDK reader, whose lock may be held by a blocked read.
      List(transport.getAndSet(null), resource.getAndSet(null)).foreach: value =>
        if value != null then
          try value.close()
          catch case NonFatal(_) => ()

  /** Bind cancellation to OkHttp calls, including retries and reads already in progress. */
  def scopedHttpClient(base: okhttp3.OkHttpClient): okhttp3.OkHttpClient =
    val scope = Option(current.get())
    base.newBuilder().eventListenerFactory { _ =>
      scope.foreach(_.checkActive())
      new okhttp3.EventListener:
        private val handle = AtomicReference[AutoCloseable | Null](null)

        override def callStart(call: okhttp3.Call): Unit =
          val cancelable: AutoCloseable = () => call.cancel()
          handle.set(cancelable)
          scope.foreach(_.attachTransport(cancelable))

        override def callEnd(call: okhttp3.Call): Unit = release()

        override def callFailed(call: okhttp3.Call, ioe: java.io.IOException): Unit = release()

        private def release(): Unit =
          Option(handle.getAndSet(null)).foreach(h => scope.foreach(_.detachTransport(h)))
    }.build()

  /** Bind cancellation to the Anthropic SDK's calls, including retries and calls still waiting for
    * response headers: cancelling a pending call's future makes the SDK cancel its OkHttp call, and
    * closing a response body mid-read does the same (SDK >= 2.64). The wrapper shares the model's
    * transport and never closes it; the model owns its lifetime (see `Providers.borrowed`). */
  def scopedTransport(base: com.anthropic.core.http.HttpClient): com.anthropic.core.http.HttpClient =
    val scope = Option(current.get())
    new com.anthropic.core.http.HttpClient:
      def execute(request: com.anthropic.core.http.HttpRequest, options: com.anthropic.core.RequestOptions) =
        scope.foreach(_.checkActive())
        base.execute(request, options)
      def executeAsync(request: com.anthropic.core.http.HttpRequest, options: com.anthropic.core.RequestOptions) =
        scope.foreach(_.checkActive())
        val call = base.executeAsync(request, options)
        val handle: AutoCloseable = () => { call.cancel(true); () }
        scope.foreach(_.attachTransport(handle))
        call.whenComplete((_, _) => scope.foreach(_.detachTransport(handle)))
        call
      def close(): Unit = ()

  /** Register a provider stream while it is open, including streams created after cancellation. */
  def withResource[R <: AutoCloseable, A](open: => R)(operation: R => A): A =
    Using.resource(open): resource =>
      val scope = Option(current.get())
      try
        scope.foreach(_.attach(resource))
        operation(resource)
      finally scope.foreach(_.detach(resource))
