package atc.host

import atc.lib.Todo
import atc.llm.ImageInput
import atc.perms.Decision
import atc.skills.SkillWritePreview

// Host dependencies supplied by App or test implementations.

/** Output and event callbacks supplied to [[Host]] by [[atc.App]] or tests. */
trait HostOutput:
  /** Report a preview of a successful unclassified file mutation. */
  def fileChanged(change: FileChange): Unit = ()
  /** Emit output printed by agent code. `agentText` feeds back into the model's tool
    * result while `userText` displays in the terminal; they diverge only for classified
    * values (`Classified(***)` vs. the rendered secret). */
  def print(agentText: String, userText: String): Unit
  /** Notify the UI that a foreground `exec` call exceeded [[Processes.LiveAfterMs]]
    * and will begin streaming output via [[commandOutput]]. Display-only; the model
    * receives command output through `ProcessResult`. */
  def commandRunning(commandLine: String): Unit = ()
  def commandOutput(text: String): Unit = ()
  /** Execute `body` (an external command) while pausing the snippet's execution timeout,
    * since external commands enforce their own timeouts. */
  def whileCommandRuns[T](body: => T): T = body
  /** Display-only lifecycle notifications for background processes started via `spawn`. */
  def processStarted(id: Int, commandLine: String): Unit = ()
  def processInput(id: Int, text: String): Unit = ()
  def processExited(id: Int, exitCode: Int): Unit = ()
  /** Enqueue a message from background monitor `id` (either its `send` payload or a
    * tick failure report) for delivery to the agent. */
  def monitorMessage(id: Int, name: String, text: String): Unit = ()
  /** Display-only notification for a monitor side effect (such as a file edit or stop). */
  def monitorEvent(id: Int, text: String): Unit = ()
  /** Publish updated live spawned-process and monitor counts; invoked with no host locks held. */
  def backgroundChanged(processes: Int, monitors: Int): Unit = ()
  /** Notify the session that project skills changed on disk (e.g. after `createSkill`). */
  def skillsChanged(): Unit = ()
  /** Register images, by key, that the agent's Markdown reply in this turn may show
    * (`showImages`); whether the user interface can display them inline. */
  def imagesShared(images: Map[String, ImageInput]): Boolean = false

/** REPL coordination hook for background monitors. Because the REPL stop flag is shared
  * across threads running its classes, an interrupt leaves it raised until the next evaluation. */
trait MonitorRepl:
  /** Prepare for a monitor tick by clearing any stale stop flag left while no evaluation
    * is active. Returns `false` once the REPL has closed so the monitor stops. */
  def readyForMonitor(): Boolean

object MonitorRepl:
  /** Stand-in for hosts constructed without a REPL (direct unit tests). */
  val Unattached: MonitorRepl = () => true

/** One-shot LLM completion port backing `chat` and trusted `classifiedChat`. */
trait HostLlm:
  def chat(message: String): String
  def classifiedChat(message: String): String

/** Interactive UI callbacks invoked on behalf of agent code. */
trait HostUi:
  /** Prompt the user for input; returns `None` if declined or cancelled. */
  def askUser(question: String, options: List[String], multiple: Boolean): Option[String]
  def showTodos(items: List[Todo]): Unit
  /** Set the terminal tab title for the session; an empty string restores the default title. */
  def setTitle(title: String): Unit
  /** Ask the user to approve creating or updating a project skill, showing its full content
    * or diff preview. Never supports session-wide approval (`AllowOnce`, `Deny`, or `Revise`). */
  def confirmSkill(preview: SkillWritePreview): Decision = Decision.Deny
