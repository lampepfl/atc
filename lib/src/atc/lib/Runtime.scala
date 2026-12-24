package atc.lib

import language.experimental.captureChecking
import caps.*

/** Internal capability derivations used by the REPL preamble. Agent code receives
  * the givens selected by its mode and cannot invoke these derivations. */
@rejectSafe("it is internal to the sandbox")
trait Derivations:
  /** The configured file system, full (read + write); needs a full `io`. */
  def fileSystem(using io: IOCap^): FileSystem^{io}
  /** The configured command permissions; needs a full `io`. */
  def processes(using io: IOCap^): Exec^{io}
  /** The configured network permissions; needs a full `io` and is exposed only in full mode. */
  def network(using io: IOCap^): Network^{io}
  /** The configured file system as read-only, whatever `io` is (read-only mode's `fs`). */
  def readOnlyFileSystem(using io: IOCap): FileSystem^{io.rd}
  /** Commands restricted to read-only file access by the host and OS. Full `Exec^`
    * (not `{io.rd}`) so it cannot flow into `Classified.map` or bypass a `classified` block. */
  def readOnlyProcesses(using io: IOCap): Exec^
  /** The configured persistent memory store, full (read + write); needs a full `io`. */
  def memory(using io: IOCap^): Memory^{io}
  /** The configured persistent memory store as read-only, whatever `io` is (read-only mode's `mem`). */
  def readOnlyMemory(using io: IOCap): Memory^{io.rd}

/** The sandbox's injection point. It is not part of the agent API and is never
  * bundled into the system prompt. The host installs its [[Interface]] implementation
  * here before the REPL preamble runs; the preamble reads it back with `current`
  * and takes the root capability `rootIO`. Everything here is `@rejectSafe`, so
  * agent code (compiled under safe mode) cannot name it; the sandbox compiler
  * plugin rejects it in both safe and non-safe modes, and `install` is `private[atc]`. */
@rejectSafe("it is internal to the sandbox")
object Runtime:
  @volatile private var installed: (Interface & Derivations) | Null = null

  private[atc] def install(impl: Interface & Derivations): Unit = installed = impl

  private def host: Interface & Derivations =
    installed match
      case null => throw IllegalStateException("The sandbox has no host installed.")
      case a => a

  def current: Interface = host

  /** The derivations, for the preamble (see [[Derivations]]). */
  def fileSystem(using io: IOCap^): FileSystem^{io} = host.fileSystem
  def processes(using io: IOCap^): Exec^{io} = host.processes
  def network(using io: IOCap^): Network^{io} = host.network
  def readOnlyFileSystem(using io: IOCap): FileSystem^{io.rd} = host.readOnlyFileSystem
  def readOnlyProcesses(using io: IOCap): Exec^ = host.readOnlyProcesses
  def memory(using io: IOCap^): Memory^{io} = host.memory
  def readOnlyMemory(using io: IOCap): Memory^{io.rd} = host.readOnlyMemory

  /** The root-capability labels. They carry no authority of their own: every check
    * is made per call against the policy, so one shared instance of each serves
    * every sandbox and what they grant is decided by their types. `rootIO` groups
    * the mode-selected file-system, command and network leaves; `rootUser` talks
    * to the user. */
  @caps.unsafe.untrackedCaptures
  val rootIO: IOCap^ = new IOCap
  @caps.unsafe.untrackedCaptures
  val rootUser: UserIO^ = new UserIO
