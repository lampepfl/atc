package atc

import java.util.concurrent.{ExecutorService, Executors, ThreadFactory}
import scala.annotation.nowarn

private[atc] object Threads:
  /** A daemon platform thread named `name` that runs `work`; the caller starts it.
    * Use for CPU-bound work (such as Scala compilation) that relies on platform stack sizing. */
  def daemon(name: String)(work: Runnable): Thread =
    val thread = Thread(work, name)
    thread.setDaemon(true)
    thread

  /** Start a named Java 21 virtual thread running `work`. Virtual threads are always daemons. */
  def startVirtual(name: String)(work: Runnable): Thread =
    Thread.ofVirtual().name(name).start(work)

  /** Thread factory producing sequentially named virtual threads (`<prefix>-1`, `<prefix>-2`, ...). */
  def virtualFactory(prefix: String): ThreadFactory =
    Thread.ofVirtual().name(s"$prefix-", 1L).factory()

  /** Unbounded thread-per-task executor backed by named virtual threads (for blocking I/O). */
  def virtualExecutor(prefix: String): ExecutorService =
    Executors.newThreadPerTaskExecutor(virtualFactory(prefix))

  /** Whether `t` is a JVM `ThreadDeath` thrown by Dotty's REPL interrupt instrumentation.
    * `ThreadDeath` is deprecated in JDK 20+, so this check centralizes the suppression. */
  @nowarn("cat=deprecation")
  def isThreadDeath(t: Throwable): Boolean = t.isInstanceOf[ThreadDeath]

  /** Whether `t` is an evaluation stop signal (`ThreadDeath` or `InterruptedException`). */
  def isStopSignal(t: Throwable): Boolean = isThreadDeath(t) || t.isInstanceOf[InterruptedException]
