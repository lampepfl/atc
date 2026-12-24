package atc.host

import atc.concurrent.Locks.withLock
import atc.concurrent.StateRef
import atc.lib.*

import java.util.concurrent.locks.ReentrantLock
import scala.util.{Failure, Success, Try}

/** User-visible output, questions, TODO state, and model interaction supplied
  * by [[Host]]. */
private[host] trait HostInteraction extends AgentPrinting:
  self: Host =>

  private val taskStateRef = StateRef(HostInteraction.TaskState())
  private val todoPublishLock = ReentrantLock()

  /** Serialize UI publication while reading the newest committed `taskStateRef` snapshot,
    * so concurrent `parallel` updates cannot display an older list over a newer commit. */
  private def publishTodos(): Unit = todoPublishLock.withLock:
    ui.showTodos(taskStateRef.get.todos)

  def setTaskNotes(value: TaskNotes)(using UserIO): Unit =
    if HostInteraction.length(value) > HostInteraction.MaxTaskNotesChars then
      throw IllegalArgumentException(
        s"Task notes exceed ${HostInteraction.MaxTaskNotesChars} characters; summarize completed work."
      )
    taskStateRef.update(_.copy(notes = value))

  def taskNotes(using UserIO): TaskNotes = taskStateRef.get.notes
  private[atc] def currentTaskNotes: TaskNotes = taskStateRef.get.notes
  private[atc] def currentTaskState: (TaskNotes, List[Todo]) =
    val s = taskStateRef.get
    (s.notes, s.todos)
  private[atc] def restoreTaskState(value: TaskNotes, todos: List[Todo]): Unit =
    taskStateRef.set(HostInteraction.TaskState(value, todos))

  /** Report a classified computation failure only through the user channel;
    * exposing the failure bit to the agent could reveal classified data. */
  private[host] def classifiedSinkFailed(operation: String): Unit =
    output.print(
      "",
      s"<$operation failed: the classified value is the result of a failed computation; its error is confidential>\n"
    )

  def help(name: String): String = atc.ApiReference.help(policy.mode, name)
  protected def printViews(agent: String, user: String): Unit = output.print(agent, user)

  def ask(question: String)(using UserIO): Option[String] = ui.askUser(question, Nil, false)
  def ask(question: String, options: List[String])(using UserIO): Option[String] =
    ui.askUser(question, options, false)
  def ask(question: String, options: List[String], multiple: Boolean)(using UserIO): Option[String] =
    ui.askUser(question, options, multiple)

  def setTodos(items: List[Todo])(using UserIO): Unit =
    taskStateRef.update(_.copy(todos = items))
    publishTodos()

  def todos(using UserIO): List[Todo] = taskStateRef.get.todos

  def markTodo(text: String, status: TodoStatus)(using UserIO): Unit =
    taskStateRef.update: current =>
      if !current.todos.exists(_.text == text) then
        throw IllegalArgumentException(
          s"No TODO item with text '$text'. Current: ${current.todos.map(_.text).mkString(", ")}"
        )
      current.copy(todos = current.todos.map(todo => if todo.text == text then todo.copy(status = status) else todo))
    publishTodos()

  private[atc] def currentTodos: List[Todo] = taskStateRef.get.todos

  def setTitle(title: String)(using UserIO): Unit = ui.setTitle(title)

  private[atc] def clearTodos(): Unit = taskStateRef.set(HostInteraction.TaskState())

  def classify[T](value: T): Classified[T] = ClassifiedImpl.wrap(value)

  /** The block runs in a sealed scope below the file system's (and retaining command/env
    * grants and `withEnv` variables from `ex`), closed with its processes at the end;
    * everything done in that scope stays classified (see `Policy.openSealedScope`).
    * Only stop signals escape a failed computation. */
  def classified[T](using
    fs: FileSystem,
    ex: Exec
  )(op: (Sealed, FileSystem, Exec) ?=> T)
    : Classified[T] =
    val fsScope = scopeOf(fs)
    val exScope = scopeOf(ex)
    val env = envOf(ex)
    policy.requireScopeOpen(fsScope)
    policy.requireScopeOpen(exScope)
    val id = policy.openSealedScope(fsScope, exScope)
    ClassifiedImpl(inScope(id)(scope =>
      ClassifiedImpl.attempt(op(using SealedImpl(scope), FileSystemImpl(scope, this), ExecImpl(scope, env = env)))
    ))

  extension [T](c: Classified[T])
    def reveal(using token: Sealed): T =
      policy.requireScopeOpen(scopeOf(token))
      if !ClassifiedImpl.running then
        throw SecurityException("Access denied: reveal may only be called inside an active classified block")
      ClassifiedImpl.unwrap(c).get

  def chat(message: String)(using UserIO): String = llm.chat(message)
  def classifiedChat(message: String): String = llm.classifiedChat(message)

private[atc] object HostInteraction:
  private[host] final case class TaskState(notes: TaskNotes = TaskNotes(), todos: List[Todo] = Nil)

  /** The most characters task notes may hold, counted over all their entries. */
  val MaxTaskNotesChars = 16000

  def length(notes: TaskNotes): Int =
    (notes.goal :: (notes.constraints ++ notes.completed ++ notes.remaining)).mkString("\n").length

/** Render in the JVM that owns the classified value, keeping failures out of model-visible output. */
private[atc] trait AgentPrinting:
  protected def printViews(agent: String, user: String): Unit
  private def agentView(value: Any): Any = value match
    case _: Classified[?] => "Classified(***)"
    case other => other

  /** Render something that came out of a classified computation for the user.
    *
    * The rendering itself is a classified sink: an agent-defined `toString` (or
    * even a custom `Throwable.getMessage`) runs on the secret and can throw an
    * exception containing it, or a fatal error or control throwable that depends
    * on it. Letting either escape would reach agent code. Rendering failures are
    * therefore turned into user-only text, as `map` keeps them, and the call
    * returns normally; only the stop signals propagate. */
  private def classifiedUserText(value: Try[Any]): String =
    def errorText(error: Throwable): String =
      ClassifiedImpl
        .attempt(Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.toString))
        .getOrElse("(error details could not be rendered)")

    value match
      case Success(plain) =>
        ClassifiedImpl.attempt(Option(String.valueOf(plain)).getOrElse("null")) match
          case Success(text) => text
          case Failure(error) => s"<classified rendering failed: ${errorText(error)}>"
      case Failure(error) => s"<classified error: ${errorText(error)}>"

  private def userView(value: Any): Any = value match
    case classified: Classified[?] =>
      // Always return an already-rendered String. In particular, do not hand an
      // agent-defined object to `String.valueOf`/`Formatter` outside this guard.
      classifiedUserText(ClassifiedImpl.unwrap(classified))
    case other => other

  private def emit(value: Any, suffix: String = ""): Unit = value match
    case _: Classified[?] =>
      printViews(String.valueOf(agentView(value)) + suffix, String.valueOf(userView(value)) + suffix)
    case other =>
      val rendered = String.valueOf(other) + suffix
      printViews(rendered, rendered)

  def println(value: Any)(using UserIO): Unit = emit(value, "\n")
  def println()(using UserIO): Unit = printViews("\n", "\n")
  def print(value: Any)(using UserIO): Unit = emit(value)
  def printf(format: String, args: Any*)(using UserIO): Unit =
    // Preserve the types of plain arguments for numeric and date conversions.
    val hasClassified = args.exists:
      case _: Classified[?] => true
      case _ => false
    if hasClassified then
      printViews(format.format(args.map(agentView)*), format.format(args.map(userView)*))
    else
      val rendered = format.format(args*)
      printViews(rendered, rendered)
