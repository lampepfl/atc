package atc.llm

import atc.{Debug, Threads}
import atc.concurrent.Locks.withLock

import java.io.{BufferedReader, IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{CompletableFuture, ExecutionException, TimeUnit, TimeoutException}
import java.util.concurrent.locks.ReentrantLock
import scala.util.Using
import scala.util.control.NonFatal

/** Shared newline-delimited JSON stdio transport helpers for CLI-backed adapters. */
private[llm] object NdjsonTransport:
  def exited(label: String, diagnostics: () => String): IOException =
    IOException(s"$label exited${diagnostics().trim.linesIterator.toList.lastOption.fold("")(": " + _)}")

  def send(out: OutputStream, lock: ReentrantLock, message: ujson.Value, onError: => IOException): Unit = lock.withLock:
    try
      out.write((ujson.write(message) + "\n").getBytes(UTF_8))
      out.flush()
    catch case _: IOException => throw onError

  def awaitReply[A](future: CompletableFuture[A], timeoutSeconds: Long, onTimeout: => IOException): A =
    try future.get(timeoutSeconds, TimeUnit.SECONDS)
    catch
      case e: ExecutionException => throw Option(e.getCause).getOrElse(e)
      case _: TimeoutException => throw onTimeout

  def startReader(
    threadName: String,
    logTag: String,
    in: InputStream,
    isEnded: () => Boolean,
    onMessage: ujson.Value => Unit,
    onFinish: () => Unit,
  ): Unit =
    val _ = Threads.startVirtual(threadName): () =>
      try
        Using.resource(BufferedReader(InputStreamReader(in, UTF_8))): reader =>
          Iterator.continually(reader.readLine()).takeWhile(_ != null).map(_.nn).filter(_.trim.nonEmpty).foreach:
            text =>
              try onMessage(ujson.read(text))
              catch case NonFatal(e) => Debug.log(s"$logTag: unreadable message ${text.take(200)}: ${Debug.message(e)}")
      catch case NonFatal(e) => if !isEnded() then Debug.log(s"$logTag: reading failed: ${Debug.message(e)}")
      finally onFinish()
