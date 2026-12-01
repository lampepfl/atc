package atc.llm

import atc.{Debug, Threads}
import atc.config.{ModelSpec, Tokens}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import scala.annotation.tailrec
import scala.util.Using
import scala.util.control.NonFatal

/** Claude models through the user's own Claude Code CLI (`"api": "claude-code"`), signed in with a
  * Claude plan. The CLI runs in the stream-json mode of the Claude Agent SDK with its built-in tools,
  * settings files, CLAUDE.md, MCP servers and commands turned off, and ATC's tools offered as an
  * in-process MCP server. ATC never reads the CLI's credentials.
  *
  * The CLI runs its own agent loop; ATC's stays in charge. A response that calls tools is returned
  * as a completion while the CLI waits on its MCP calls, and the next [[complete]] answers them with
  * the results the agent produced. One CLI process serves a conversation while each request extends
  * the history the process has seen. Any other history (compaction, a context cut, an interrupt, a
  * model switch, a restored session), or another system prompt, tool list or effort, starts a new
  * process that is given the history as a transcript. */
final class ClaudeCodeModel(spec: ModelSpec, launch: List[String] => ClaudeCli.Process)
    extends SpecModel(spec, AnthropicModel.Efforts):
  def this(spec: ModelSpec) = this(spec, ClaudeCli.launch)

  import ClaudeCodeModel.*

  val providerKey: String = "claude-code"

  /** What a CLI process was started with. Web search is fixed by its command line. */
  private final case class Setup(system: String, tools: List[ToolSpec], effort: Option[String], webSearch: Boolean)

  /** A CLI process and the conversation it holds. */
  private final class Session(val cli: ClaudeCli, val setup: Setup):
    /** The history of the last request, which the CLI has seen. */
    var seen: List[Msg] = Nil
    /** Marks the assistant turn that answered it. */
    var reply: Option[Turn] = None
    /** Its tool calls, which the CLI is waiting on. */
    var pending: List[String] = Nil

  /** What a request sends to its session. */
  private enum Input:
    case Prompt(text: String)
    case Results(results: List[ToolResult])

  private var session: Option[Session] = None

  /** The window the CLI reported. A new session asks for it until the CLI has answered once. */
  @volatile private var reported: Option[Int] = None

  /** The configured window, else the one the CLI reports for this model (known once a
    * session has started; a listed model has it from the listing). */
  override def contextWindow: Option[Int] = super.contextWindow.orElse(reported)

  override def close(): Unit = end(synchronized(session))

  private def end(ending: Option[Session]): Unit =
    val toClose = synchronized:
      if session == ending then session = None
      ending
    toClose.foreach(_.cli.close())

  def complete(
    system: SystemPrompt,
    history: List[Msg],
    tools: List[ToolSpec],
    sink: StreamSink,
    cancelled: () => Boolean
  ): Completion =
    val setup = Setup(system, tools, effort, webSearch)
    val continued = synchronized(session.filter(_.setup == setup).flatMap(s => continuation(s, history).map(s -> _)))
    val (active, input, fresh) = continued match
      case Some((s, in)) => (s, in, false)
      case None =>
        Debug.log(s"$ref: new Claude Code session for ${history.size} messages")
        end(synchronized(session))
        val started = Session(start(system, tools, thinking = true), setup)
        // Published first, so that `close` or the next session ends it if interrupted below.
        synchronized { session = Some(started) }
        (started, Input.Prompt(transcript(history)), true)
    val guard = Guard(() => end(Some(active)))
    var completed = false
    try
      val completion = ModelRequest.withResource(guard): _ =>
        if fresh && settings.contextWindow.isEmpty && reported.isEmpty then
          reported = windowOf(_ => active.cli.contextWindow(), modelId).map(_.toInt)
        input match
          case Input.Prompt(text) => active.cli.prompt(text)
          case Input.Results(results) => results.foreach(active.cli.answer)
        val turn = Turn(Turns.incrementAndGet())
        val result = read(active.cli, sink, cancelled, Some(NativeTurn(providerKey, ref, turn)))
        synchronized:
          active.seen = history
          active.reply = Some(turn)
          active.pending = result.toolCalls.map(_.id)
        guard.finished = true
        result
      completed = true
      completion
    finally if !completed then end(Some(active))

  /** What `history` adds to what `s` has seen, when that is something the CLI can continue with:
    * the results of the calls it waits on, or the next user message after a finished answer. */
  private def continuation(s: Session, history: List[Msg]): Option[Input] =
    val seen = s.seen.length
    if seen == 0 || history.length <= seen + 1 || !history.startsWith(s.seen) then None
    else
      history(seen) match
        case Msg.Assistant(_, _, native) if s.reply.exists(r => replay[Turn](native).contains(r)) =>
          history.drop(seen + 1) match
            case List(Msg.ToolResults(results))
                if s.pending.nonEmpty && results.size == s.pending.size &&
                  results.map(_.callId).toSet == s.pending.toSet =>
              Some(Input.Results(results))
            case added if s.pending.isEmpty && added.forall(userText(_).isDefined) =>
              Some(Input.Prompt(added.flatMap(userText).mkString("\n\n")))
            case _ => None
        case _ => None

  /** Read one response: until it calls tools, or until the CLI's turn ends. */
  private def read(cli: ClaudeCli, sink: StreamSink, cancelled: () => Boolean, native: Option[NativeTurn])
    : Completion =
    val text = StringBuilder()
    var calls = List.newBuilder[ToolCall]
    var totalUsage = TokenUsage()
    var messageUsage = TokenUsage()
    var stop = "end_turn"
    var thought = 0

    def commitMessageUsage(): Unit =
      totalUsage = totalUsage + messageUsage
      messageUsage = TokenUsage()

    def done(toolCalls: List[ToolCall], reason: String): Completion =
      commitMessageUsage()
      Debug.log(s"$ref: stop=$reason calls=${toolCalls.size} thinking chars=$thought")
      Completion(text.toString, toolCalls, native, totalUsage, reason, CompletionStop.fromReason(reason))

    @tailrec
    def loop(): Completion =
      if cancelled() then throw CancelledException()
      val message = cli.next()
      // Subagent messages carry the id of the tool call that started them; there are none, but never mix them in.
      val main = SdkJson.field(message, "parent_tool_use_id").forall(_.isNull)
      SdkJson.strField(message, "type") match
        case Some("stream_event") if main =>
          val finished = SdkJson.field(message, "event").flatMap: event =>
            SdkJson.strField(event, "type") match
              case Some("message_start") =>
                commitMessageUsage()
                calls = List.newBuilder[ToolCall]
                SdkJson.field(event, "message").flatMap(SdkJson.field(_, "usage")).foreach: u =>
                  messageUsage = usageOf(u)
                None
              case Some("content_block_start") =>
                SdkJson.field(event, "content_block").foreach: block =>
                  SdkJson.strField(block, "type") match
                    case Some("text") => sink.note("") // a new text block
                    case Some("server_tool_use") => sink.note("web search")
                    case Some("tool_use")
                        if !SdkJson.strField(block, "name").exists(_.startsWith(ClaudeCli.ToolPrefix)) =>
                      sink.note("web search") // the CLI's own WebSearch, the only built-in tool it may have
                    case _ => ()
                None
              case Some("content_block_delta") =>
                SdkJson.field(event, "delta").foreach: delta =>
                  SdkJson.strField(delta, "type") match
                    case Some("text_delta") => SdkJson.strField(delta, "text").foreach(sink.text)
                    case Some("thinking_delta") =>
                      SdkJson.strField(delta, "thinking").foreach: t =>
                        thought += t.length
                        sink.thinking(t)
                    case _ => ()
                None
              case Some("message_delta") =>
                SdkJson.field(event, "delta").flatMap(SdkJson.strField(_, "stop_reason")).foreach(stop = _)
                SdkJson.field(event, "usage").foreach(u => messageUsage = mergeUsage(messageUsage, u))
                None
              case Some("message_stop") =>
                commitMessageUsage()
                val collected = calls.result()
                Option.when(collected.nonEmpty)(done(collected, stop))
              case _ => None
          finished match
            case Some(c) => c
            case None => loop()
        case Some("assistant") if main =>
          for
            msg <- SdkJson.field(message, "message")
            content <- SdkJson.arrField(msg, "content")
            block <- content
          do
            SdkJson.strField(block, "type") match
              case Some("text") => SdkJson.strField(block, "text").foreach(t => text.append(t))
              case Some("tool_use") =>
                for
                  name <- SdkJson.strField(block, "name").filter(_.startsWith(ClaudeCli.ToolPrefix))
                  id <- SdkJson.strField(block, "id")
                do
                  val input = SdkJson.field(block, "input").getOrElse(ujson.Obj())
                  calls += ToolCall(id, name.stripPrefix(ClaudeCli.ToolPrefix), ujson.write(input))
              case _ => ()
          loop()
        case Some("result") =>
          val failed = SdkJson.boolField(message, "is_error").getOrElse(false) ||
            !SdkJson.strField(message, "subtype").contains("success")
          if failed then
            val errors = SdkJson.arrField(message, "errors").map(_.flatMap(_.strOpt).mkString("; "))
              .filter(_.trim.nonEmpty)
            val why = SdkJson.trimmedField(message, "result")
              .orElse(errors)
              .orElse(SdkJson.strField(message, "subtype"))
              .getOrElse("the request failed")
            throw IOException(s"Claude Code: $why")
          SdkJson.strField(message, "stop_reason").foreach(stop = _)
          done(Nil, stop)
        case _ => loop()

    loop()

  def simple(system: Option[String], prompt: String, thinking: Boolean): Reply =
    val cli = start(system.getOrElse(Providers.DefaultInstructions), Nil, thinking)
    try
      cli.prompt(prompt)
      val completion = read(cli, StreamSink(_ => ()), () => false, None)
      Reply(completion.text, completion.usage)
    finally cli.close()

  /** The models Claude Code offers the signed-in account, from its `initialize` answer,
    * each with the context window the CLI gives it. Neither makes a model request. */
  private[atc] def listModels(): List[ModelSpec] =
    signedIn()
    val cli = ClaudeCli.start(launch(arguments(Nil, thinking = true)), Nil)
    try
      val answer = cli.initialize(Providers.DefaultInstructions)
      models(spec, answer, id => { cli.setModel(id); cli.contextWindow() })
    finally cli.close()

  /** Fail with what to do when Claude Code is signed in to nothing. */
  private def signedIn(): Unit =
    val process = launch(List("auth", "status"))
    val output = AtomicReference[String]("")
    val reader = Threads.daemon("atc-claude-auth-status"): () =>
      try
        Using.resource(process.output): in =>
          output.set(String(in.readAllBytes().nn, UTF_8))
      catch case NonFatal(_) => ()
    reader.start()
    try
      reader.join(Providers.ListTimeout.toMillis)
      if reader.isAlive then process.stop()
    finally process.stop()
    val loggedIn =
      try SdkJson.boolField(ujson.read(output.get()), "loggedIn")
      catch case NonFatal(_) => None
    if loggedIn.contains(false) then
      throw IOException("Claude Code is not signed in; run `claude auth login` in a terminal, then try again")

  private def start(system: String, tools: List[ToolSpec], thinking: Boolean): ClaudeCli =
    val cli = ClaudeCli.start(launch(arguments(tools, thinking)), tools)
    var initialized = false
    try
      cli.initialize(system)
      initialized = true
      cli
    finally if !initialized then cli.close()

  /** The CLI's command line. Only ATC's tools are allowed, without a prompt; anything else
    * that would ask is denied. The CLI asks the API to omit thinking text unless told
    * otherwise; `summarized` (a hidden flag) returns the most of it: a summary, or the full
    * text from models that give it, such as Haiku 4.5. */
  private def arguments(tools: List[ToolSpec], thinking: Boolean): List[String] =
    val builtIn = if searches(tools) then List("WebSearch") else Nil
    val allowed = builtIn ++ Option.when(tools.nonEmpty)(s"mcp__${ClaudeCli.Server}")
    val mcp = ujson.Obj("mcpServers" -> ujson.Obj(ClaudeCli.Server -> ujson.Obj(
      "type" -> "sdk",
      "name" -> ClaudeCli.Server,
    )))
    List(
      "-p",
      "--input-format=stream-json",
      "--output-format=stream-json",
      "--verbose",
      "--include-partial-messages",
      s"--tools=${builtIn.mkString(",")}",
      "--setting-sources=",
      "--strict-mcp-config",
      "--disable-slash-commands",
      "--no-session-persistence",
      "--no-chrome",
      "--permission-mode=dontAsk",
      "--permission-prompts=none",
    ) ++
      Option.when(tools.nonEmpty)(List("--mcp-config", ujson.write(mcp))).toList.flatten ++
      Option.when(allowed.nonEmpty)(s"--allowedTools=${allowed.mkString(",")}") ++
      Option.when(modelId.nonEmpty)(s"--model=$modelId") ++
      Option.when(thinking)(effort).flatten.map(e => s"--effort=$e") ++
      (if !thinking || settings.thinking.contains(false) then List("--thinking=disabled")
       else List("--thinking-display=summarized"))

private[atc] object ClaudeCodeModel:
  private val AllowedEfforts: Set[String] = AnthropicModel.Efforts.toSet

  /** Marks an assistant turn a CLI session produced; the payload of its [[NativeTurn]]. */
  final case class Turn(id: Long)
  private val Turns = AtomicLong()

  /** The window the CLI reports for `id`; `None` when it does not answer. */
  private def windowOf(window: String => Option[Long], id: String): Option[Tokens] =
    try window(id).flatMap(Tokens.from)
    catch
      case NonFatal(e) =>
        Debug.log(s"claude-code: no context window for $id: ${Debug.message(e)}")
        None

  /** Ends a CLI session when a cancelled request closes it before it finished. */
  private final class Guard(onCancel: () => Unit) extends AutoCloseable:
    @volatile var finished = false
    def close(): Unit = if !finished then onCancel()

  private def userText(m: Msg): Option[String] = m.userText

  /** `input` is the whole prompt, as for the Anthropic adapter. */
  private def usageOf(u: ujson.Value): TokenUsage =
    def count(key: String) = SdkJson.numField(u, key).fold(0L)(_.toLong)
    val cacheRead = count("cache_read_input_tokens")
    TokenUsage(
      count("input_tokens") + cacheRead + count("cache_creation_input_tokens"),
      count("output_tokens"),
      cacheRead,
    )

  /** Merge cumulative `message_delta` usage into the running `message_start` usage without double counting. */
  private def mergeUsage(current: TokenUsage, delta: ujson.Value): TokenUsage =
    val reported = usageOf(delta)
    val hasInput = SdkJson.numField(delta, "input_tokens").isDefined ||
      SdkJson.numField(delta, "cache_read_input_tokens").isDefined ||
      SdkJson.numField(delta, "cache_creation_input_tokens").isDefined
    TokenUsage(
      input = if hasInput then reported.input else current.input,
      output = reported.output.max(current.output),
      cacheRead = if hasInput then reported.cacheRead else current.cacheRead,
    )

  /** The first message of a new session: the request itself, or the history as a transcript
    * followed by the latest user message. */
  private[atc] def transcript(history: List[Msg]): String = history match
    case List(message) if userText(message).isDefined => userText(message).get
    case _ =>
      val latest = history.lastOption.flatMap(userText)
      val earlier = if latest.isDefined then history.init else history
      val entries = earlier.flatMap:
        case Msg.User(text) => List(s"[user]\n$text")
        case Msg.Continuation(text) => List(s"[user]\n$text")
        case Msg.Assistant(text, calls, _) =>
          Option.when(text.nonEmpty)(s"[assistant]\n$text").toList ++
            calls.map(c => s"[tool call ${c.name}, id ${c.id}]\n${c.arguments}")
        case Msg.ToolResults(results) =>
          results.map(r => s"[tool result, id ${r.callId}${if r.isError then ", error" else ""}]\n${r.output}")
      val ending = latest.fold("Continue from where the transcript ends.")(text => s"[user, the latest message]\n$text")
      (TranscriptIntro :: (entries :+ ending)).mkString("\n\n")

  private val TranscriptIntro =
    "This conversation continues from an earlier session, whose transcript follows. The tool calls in it " +
      "have run and their results are shown; do not run them again."

  /** The models of an `initialize` answer, as listed models of `spec`'s provider, with the
    * context window `window` reports for a model id. `default` stands for one of the others
    * and is left out. */
  private[atc] def models(spec: ModelSpec, answer: ujson.Value, window: String => Option[Long])
    : List[ModelSpec] =
    SdkJson.arrField(answer, "models").getOrElse(Nil).flatMap: m =>
      SdkJson.strField(m, "value").filter(v => v.nonEmpty && v != "default").map: id =>
        val efforts = SdkJson.arrField(m, "supportedEffortLevels")
          .flatMap(levels => Providers.validEfforts(levels.flatMap(_.strOpt), AllowedEfforts))
        val adaptive = SdkJson.boolField(m, "supportsAdaptiveThinking")
        spec.listed(
          id,
          spec.settings.copy(
            displayName = SdkJson.strField(m, "displayName").flatMap(Providers.singleLine),
            efforts = Some(efforts.getOrElse(Nil)),
            thinking = adaptive.filterNot(identity),
            contextWindow = spec.settings.contextWindow.orElse(windowOf(window, id)),
          ),
        )
