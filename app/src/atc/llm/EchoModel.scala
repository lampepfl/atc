package atc.llm

import java.util.concurrent.atomic.AtomicInteger

/** A local, key-less model for smoke tests and demos (`"api": "echo"`). It
  * replies with the user's text; a message of the form `run: <scala>` makes it
  * call `run_scala` with that code and then report the result. */
final class EchoModel(val alias: String, override val ref: String, override val contextWindow: Option[Int])
    extends ChatModel:
  /** An echo model that is its own reference (tests and smoke runs). */
  def this(alias: String) = this(alias, alias, None)

  val modelId = "echo"
  val providerKey = "echo"
  val webSearch = false
  private val counter = AtomicInteger()

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    if cancelled() then throw CancelledException()
    def reply(text: String, calls: List[ToolCall] = Nil): Completion =
      sink.text(text)
      Completion(
        text,
        calls,
        None,
        TokenUsage(1, 1),
        if calls.isEmpty then "end_turn" else "tool_use",
        CompletionStop.Complete,
      )
    history.lastOption match
      case Some(Msg.User(text, images)) =>
        runPayload(text) match
          case Some(code) =>
            val id = counter.incrementAndGet()
            reply(
              "Running that in the sandbox.",
              List(ToolCall(s"echo-$id", "run_scala", ujson.write(ujson.Obj("code" -> code))))
            )
          case None =>
            val imgSummary = images.map(_.placeholder).mkString(", ")
            val echoed =
              if images.isEmpty then s"echo: $text"
              else if text.isEmpty then s"echo: $imgSummary"
              else s"echo: $text ($imgSummary)"
            reply(echoed)
      case Some(Msg.Continuation(text)) => reply(s"echo: $text")
      case Some(Msg.Monitor(text)) => reply(s"echo: $text")
      case Some(Msg.ToolResults(results)) =>
        val rendered = results.map: r =>
          if r.images.isEmpty then r.output
          else List(r.output, r.images.map(_.placeholder).mkString("\n")).filter(_.nonEmpty).mkString("\n")
        reply("Result:\n" + rendered.mkString("\n"))
      case _ => Completion("", Nil, None, TokenUsage(), "end_turn", CompletionStop.Complete)

  /** The `run: <scala>` payload of a user message, if it has one. Agent notes
    * (`[sandbox notice] ...`) may be prepended to the text, so the marker is
    * looked for at the start of any line, not just the first. */
  private def runPayload(text: String): Option[String] =
    val lines = text.linesIterator.toList
    lines.indexWhere(_.trim.startsWith("run:")) match
      case -1 => None
      case i =>
        val code = (lines(i).trim.stripPrefix("run:") +: lines.drop(i + 1)).mkString("\n").trim
        Some(code).filter(_.nonEmpty)

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    Reply(s"echo: $prompt", TokenUsage(1, 1))
