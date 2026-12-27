package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 90
// @section Output, user interaction and notes

// @api TodoStatus
// @code enum TodoStatus:
// @code   case Pending, InProgress, Done
@assumeSafe
enum TodoStatus:
  case Pending, InProgress, Done
@assumeSafe
object TodoStatus

// @api Todo
// @short One item of the plan shown to the user.
// @code case class Todo(text: String, status: TodoStatus = TodoStatus.Pending)
@assumeSafe
case class Todo(text: String, status: TodoStatus = TodoStatus.Pending)
@assumeSafe
object Todo

// @api TaskNotes
// @short Working notes retained across context cuts and saved sessions (never include classified content).
// @code case class TaskNotes(goal: String = "", constraints: List[String] = Nil, completed: List[String] = Nil, remaining: List[String] = Nil)
@assumeSafe
case class TaskNotes(goal: String = "", constraints: List[String] = Nil,
                     completed: List[String] = Nil, remaining: List[String] = Nil)
@assumeSafe
object TaskNotes

@assumeSafe
trait UserApi:
  // @api println
  // @short Print to the conversation (`Classified` values print in full for the user and as `Classified(***)` for you).
  // @code def println(x: Any = "")(using UserIO^): Unit
  def println(x: Any)(using UserIO^): Unit
  def println()(using UserIO^): Unit

  // @api print
  // @show
  def print(x: Any)(using UserIO^): Unit
  // @end

  // @api printf
  // @show
  def printf(fmt: String, args: Any*)(using UserIO^): Unit
  // @end

  // @api ask
  // @short Ask the user a question (`None` if declined); `multiple` joins selected `options` with `"; "` (use `request*` for permissions).
  // @full Ask the user and wait (`None` if they decline). Offer `options` for bounded
  //   choices; `multiple` joins selections with `; `. Use this for decisions or
  //   user-only facts, not permissions (use `request*`).
  // @code def ask(question: String, options: List[String] = Nil, multiple: Boolean = false)(using UserIO^): Option[String]
  def ask(question: String)(using UserIO^): Option[String]
  def ask(question: String, options: List[String])(using UserIO^): Option[String]
  def ask(question: String, options: List[String], multiple: Boolean)(using UserIO^): Option[String]

  // @api setTodos
  // @short Replace the TODO list shown to the user (up to 500 items, 2000 characters each).
  // @show
  def setTodos(items: List[Todo])(using UserIO^): Unit
  // @end

  // @api todos
  // @short Current TODO list.
  // @show
  def todos(using UserIO): List[Todo]
  // @end

  // @api markTodo
  // @short Update the status of the TODO item matching `text` exactly (throws if absent).
  // @show
  def markTodo(text: String, status: TodoStatus)(using UserIO^): Unit
  // @end

  // @api setTaskNotes
  // @short Update goal, constraints, completed work, and remaining steps for a multi-step task.
  // @show
  def setTaskNotes(notes: TaskNotes)(using UserIO^): Unit
  // @end

  // @api taskNotes
  // @show
  def taskNotes(using UserIO): TaskNotes
  // @end

  // @api setTitle
  // @short Name the user's terminal tab (and tmux window) for the session; `""` restores default.
  // @full Name the user's terminal tab `title` (a few words) for the session, as `/title` does;
  //   `""` gives it back its default name. Inside tmux it names the window too. Nothing
  //   changes where atc does not name the tab (a `-p` run, `terminalTitle` off).
  // @show
  def setTitle(title: String)(using UserIO^): Unit
  // @end

  // @api chat
  // @short Ask the untrusted normal model a one-shot question (never send secrets).
  // @show
  def chat(message: String)(using UserIO^): String
  // @end
