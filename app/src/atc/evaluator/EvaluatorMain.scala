package atc.evaluator

import atc.perms.Mode
import atc.sandbox.{ReplSession, SandboxConfig}

import java.io.{FileDescriptor, FileOutputStream}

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
    val channel = Channel("evaluator", System.in.nn, channelOut, conversationTag = 1)
    val host = RemoteHost(channel)
    @volatile var session: ReplSession | Null = null
    @volatile var evaluating = -1L
    // Only the host's cancellation of an evaluation stops the snippet; the channel has already
    // interrupted the thread serving the cancelled conversation.
    channel.onCancel = conversation =>
      val current = session
      if current != null && conversation == evaluating then current.interrupt()
    // The host is gone: nothing is left to serve.
    channel.onClose = () => Runtime.getRuntime.nn.halt(0)
    channel.handler = (method, payload) =>
      val d = Decoder(payload)
      method match
        case "init" =>
          // The host owns the deadline, including pauses for commands and user input.
          val config = SandboxConfig(d.bool(), Mode.valueOf(d.string()), None, d.int())
          val created = ReplSession(config, host)
          created.init()
          session = created
          Array.emptyByteArray
        case "eval" =>
          val current = Option(session).getOrElse(throw IllegalStateException("no session"))
          evaluating = channel.conversation
          try
            val result = current.run(d.string(), () => Thread.currentThread().isInterrupted)
            Encoder().bool(current.hasStuckWorker).bool(result.success).string(result.output)
              .optionalString(result.error).optionalString(result.replOutput).result
          finally evaluating = -1L
        case "forgetMonitor" =>
          host.forgetMonitor(d.long())
          Array.emptyByteArray
        case "monitor" =>
          val current = Option(session).getOrElse(throw IllegalStateException("no session"))
          if current.readyForMonitor() then host.runMonitor(d.long())
          Array.emptyByteArray
        case "callback" =>
          host.runCallback(d.long(), d.long())
          Array.emptyByteArray
        case "print" =>
          Option(session).foreach(_.recordAgentPrint(d.string()))
          Array.emptyByteArray
        case other => throw UnsupportedOperationException(s"unknown call $other")
    channel.start()
    Thread.currentThread().join()
