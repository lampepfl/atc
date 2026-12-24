package atc.agent

import atc.llm.{SdkJson, ToolCall, ToolResult, ToolSpec}
import atc.perms.{Decision, Policy}
import atc.sandbox.{ExecutionResult, SandboxSession}

/** Executes the tools exposed to the model. The agent loop owns when a tool may
  * run; a runner owns the tool-specific decoding and effects. */
private[atc] trait ToolRunner:
  def tools: List[ToolSpec]
  def run(call: ToolCall): ToolResult

/** Work done around each Scala tool call of a turn, such as recording the files it changes. */
private[atc] trait ToolCallHooks:
  def beforeCall(): Unit
  def afterCall(): Unit

private[atc] object ToolCallHooks:
  val None: ToolCallHooks = new ToolCallHooks:
    def beforeCall(): Unit = ()
    def afterCall(): Unit = ()

/** The model's Scala REPL tool, resolving the session on each call in case the evaluator stopped. */
private[atc] final class ScalaToolRunner(
  session: => SandboxSession,
  policy: Policy,
  ui: AgentUI,
  maxOutputChars: Int,
  cancelled: () => Boolean,
  hooks: ToolCallHooks = ToolCallHooks.None,
) extends ToolRunner:
  val tools: List[ToolSpec] = ScalaToolRunner.tools

  def run(call: ToolCall): ToolResult = call.name match
    case Prompts.ToolName => runScala(call)
    case other =>
      ToolResult(
        call.id,
        AgentMessages.unknownTool(other, Prompts.ToolName),
        isError = true
      )

  private def runScala(call: ToolCall): ToolResult =
    val arguments = SdkJson.parseObject(call.arguments)
    val code = arguments.value.get("code").flatMap(_.strOpt).getOrElse("")
    if code.trim.isEmpty then ToolResult(call.id, AgentMessages.missingCodeArgument, isError = true)
    else
      ScalaToolRunner.texts(arguments) match
        case Left(problem) => ToolResult(call.id, AgentMessages.badTextsArgument(problem), isError = true)
        case Right(texts) =>
          // Start the sandbox before opening the tool block so a launch failure or cancellation
          // never leaves an unclosed block in the terminal.
          val current = session
          ui.toolStart(code, texts)
          hooks.beforeCall()
          val (result, decisions) =
            try ScalaToolRunner.evaluate(current, policy, ui, code, texts.toMap, cancelled)
            finally hooks.afterCall()
          val rendered = ToolOutput.renderForModel(result, maxOutputChars, decisions, code)
          val needsReplan = decisions.exists:
            case (Decision.Revise(_), _) => true
            case _ => false
          ToolResult(
            call.id,
            rendered,
            isError = !result.success,
            needsReplan = needsReplan,
            images = result.images,
          )

private[atc] object ScalaToolRunner:
  /** Decode a saved call for display only, keeping malformed arguments visible. */
  def displayInput(call: ToolCall): (String, List[(String, String)]) =
    val args = SdkJson.parseObject(call.arguments)
    val code = args.value.get("code").flatMap(_.strOpt).getOrElse(call.arguments)
    (code, texts(args).getOrElse(Nil))

  /** The native Scala tool; other operations are library calls. */
  val tools: List[ToolSpec] =
    List(ToolSpec(Prompts.ToolName, Prompts.toolDescription, Prompts.toolParameters))

  /** The `texts` of a call's `arguments`, names to strings in the order sent; none when the
    * argument is absent. Left: what the argument was instead of an object of strings. */
  def texts(arguments: ujson.Obj): Either[String, List[(String, String)]] =
    arguments.value.get("texts") match
      case None | Some(ujson.Null) => Right(Nil)
      case Some(ujson.Obj(fields)) =>
        fields.toList.collectFirst { case (name, value) if value.strOpt.isEmpty => name } match
          case Some(name) => Left(s"the value of \"$name\" is not a string")
          case None => Right(fields.toList.map((name, value) => name -> value.str))
      case Some(_: ujson.Str) => Left("it is a string; send the object itself, not its JSON text")
      case Some(_: ujson.Arr) => Left("it is an array")
      case Some(_) => Left("it is a number or a boolean")

  /** Run `code` inside an open tool block (`ui.toolStart` already called): report the result
    * with the evaluation time, minus the time spent waiting for the user at prompts, and
    * return it with what the user decided at those prompts. Shared with the user's `/run`.
    * A stop that `cancelled` shows keeps the code from running. */
  def evaluate(
    session: SandboxSession,
    policy: Policy,
    ui: AgentUI,
    code: String,
    texts: Map[String, String],
    cancelled: () => Boolean,
  ): (ExecutionResult, List[(Decision, String)]) =
    val decisionsBefore = policy.decisionCount
    ui.status(AgentMessages.runningScalaStatus)
    val start = System.nanoTime()
    val result = session.run(code, texts, cancelled)
    val millis = ((System.nanoTime() - start - session.clock.paused) / 1_000_000L).max(0L)
    ui.toolEnd(result, millis)
    (result, policy.decisionsSince(decisionsBefore))
