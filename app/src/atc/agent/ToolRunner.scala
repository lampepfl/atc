package atc.agent

import atc.Debug
import atc.llm.{SdkJson, ToolCall, ToolResult, ToolSpec}
import atc.perms.{Decision, Policy}
import atc.sandbox.{ExecutionResult, ReplSession}

import scala.util.control.NonFatal

/** Executes the tools exposed to the model. The agent loop owns when a tool may
  * run; a runner owns the tool-specific decoding and effects. */
private[atc] trait ToolRunner:
  def tools: List[ToolSpec]
  def run(call: ToolCall): ToolResult

/** The model's Scala REPL tool, bound to the sandbox session for one turn. */
private[atc] final class ScalaToolRunner(
  session: => ReplSession,
  policy: Policy,
  ui: AgentUI,
  maxOutputChars: Int,
  cancelled: () => Boolean,
) extends ToolRunner:
  val tools: List[ToolSpec] = ScalaToolRunner.tools
  private lazy val repl = session

  def run(call: ToolCall): ToolResult = call.name match
    case Prompts.ToolName => runScala(call)
    case other =>
      ToolResult(
        call.id,
        AgentMessages.unknownTool(other, Prompts.ToolName),
        isError = true
      )

  private def runScala(call: ToolCall): ToolResult =
    ScalaToolRunner.parseArguments(call.arguments) match
      case Left(problem) => ToolResult(call.id, problem, isError = true)
      case Right(arguments) =>
        val unknown = arguments.value.keysIterator.filterNot(k => k == "code" || k == "texts").toList
        if unknown.nonEmpty then
          val names = unknown.map(k => s"'$k'").mkString(", ")
          ToolResult(
            call.id,
            s"Unexpected argument(s) $names for '${Prompts.ToolName}'; only 'code' and optional 'texts' are accepted.",
            isError = true,
          )
        else
          arguments.value.get("code") match
            case None | Some(ujson.Null) => ToolResult(call.id, AgentMessages.missingCodeArgument, isError = true)
            case Some(s: ujson.Str) if s.str.trim.isEmpty =>
              ToolResult(call.id, AgentMessages.missingCodeArgument, isError = true)
            case Some(s: ujson.Str) =>
              val code = s.str
              ScalaToolRunner.texts(arguments) match
                case Left(problem) => ToolResult(call.id, AgentMessages.badTextsArgument(problem), isError = true)
                case Right(texts) =>
                  // Start the sandbox before opening the tool block so a launch failure or cancellation
                  // never leaves an unclosed block in the terminal.
                  val current = repl
                  ui.toolStart(code, texts)
                  val (result, decisions) = ScalaToolRunner.evaluate(current, policy, ui, code, texts.toMap, cancelled)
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
            case Some(_) =>
              ToolResult(call.id, "The 'code' argument must be a string.", isError = true)

private[atc] object ScalaToolRunner:
  /** Strictly parse `run_scala` arguments so malformed JSON produces a clear diagnostic. */
  private[agent] def parseArguments(raw: String): Either[String, ujson.Obj] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Right(ujson.Obj())
    else
      try
        ujson.read(trimmed) match
          case obj: ujson.Obj => Right(obj)
          case _ => Left("Tool arguments must be a JSON object with a 'code' string and optional 'texts' map.")
      catch
        case NonFatal(e) =>
          Left(
            s"Invalid JSON in tool arguments (${Debug.message(e)}). Pass large or multi-line strings via the 'texts' argument."
          )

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
    session: ReplSession,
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
