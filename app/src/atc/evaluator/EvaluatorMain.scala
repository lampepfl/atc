package atc.evaluator

import atc.perms.Mode
import atc.sandbox.{ReplSession, SandboxConfig}

import java.io.{FileDescriptor, FileOutputStream}
import java.util.concurrent.ConcurrentHashMap

/** The evaluator process: the compiler, the REPL and the agent's code, with the agent API
  * implemented by calls to the host over stdin and stdout. It holds no keys and, under the
  * OS sandbox the host starts it in, can read only the JDK and ATC's own classes. */
object EvaluatorMain:
  def main(args: Array[String]): Unit =
    val channelOut = FileOutputStream(FileDescriptor.out)
    // Nothing else may write to the channel: stray prints go to stderr.
    System.setOut(System.err)
    channelOut.write(Channel.Greeting)
    channelOut.flush()
    // Evaluator threads run the Scala compiler and REPL: give them the 4 MiB stack size.
    val channel = Channel("evaluator", System.in.nn, channelOut, conversationTag = 1, stackBytes = 4L << 20)
    val host = RemoteHost(channel)
    @volatile var session: ReplSession | Null = null
    @volatile var evaluating = -1L
    // Remember cancellations that arrive while a conversation is active (before `evaluating = conv`).
    val cancelledConvs = ConcurrentHashMap.newKeySet[java.lang.Long]().nn
    channel.onCancel = conversation =>
      if channel.hasConversation(conversation) then
        if cancelledConvs.size > 256 then cancelledConvs.removeIf(c => !channel.hasConversation(c.longValue))
        cancelledConvs.add(conversation)
      val current = session
      if current != null && conversation == evaluating then current.interrupt()
    // The host is gone: nothing is left to serve.
    channel.onClose = () => Runtime.getRuntime.nn.halt(0)
    channel.handler = (method, payload) =>
      val d = Decoder(payload)
      method match
        case Rpc.Init =>
          // The host owns the deadline, including pauses for commands and user input.
          val config = SandboxConfig(d.bool(), Mode.valueOf(d.string()), None, d.int())
          // Keep the eval conversation bound on ReplSession's `atc-repl-eval` worker thread
          // so agent RPCs stay on the evaluation's conversation and receive cancellation.
          val created = ReplSession(
            config,
            host,
            wrapWorker = body =>
              val conv = channel.currentConversation
              () => conv.fold(body())(c => channel.withConversation(c)(body())),
          )
          created.init()
          session = created
          Array.emptyByteArray
        case Rpc.Eval =>
          val current = Option(session).getOrElse(throw IllegalStateException("no session"))
          val conv = channel.conversation
          evaluating = conv
          try
            val alreadyCancelled = cancelledConvs.remove(conv)
            if alreadyCancelled then current.interrupt()
            val result =
              current.run(d.string(), () => Thread.currentThread().isInterrupted || cancelledConvs.contains(conv))
            Encoder().bool(current.hasStuckWorker).bool(result.success).string(result.output)
              .optionalString(result.error).optionalString(result.replOutput).result
          finally
            evaluating = -1L
            cancelledConvs.remove(conv)
        case Rpc.ForgetMonitor =>
          host.forgetMonitor(d.long())
          Array.emptyByteArray
        case Rpc.Monitor =>
          val current = Option(session).getOrElse(throw IllegalStateException("no session"))
          if current.readyForMonitor() then host.runMonitor(d.long())
          Array.emptyByteArray
        case Rpc.Callback =>
          host.runCallback(d.long(), d.long())
          Array.emptyByteArray
        case Rpc.Print =>
          Option(session).foreach(_.recordAgentPrint(d.string()))
          Array.emptyByteArray
        case other => throw UnsupportedOperationException(s"unknown call $other")
    channel.start()
    Thread.currentThread().join()
