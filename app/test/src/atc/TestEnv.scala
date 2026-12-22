package atc

import atc.host.*
import atc.lib.{Classified, Exec, FileSystem, IOCap, Memory, Network, Todo, UserIO}
import atc.memory.MemoryStore
import atc.perms.*
import atc.platform.PlatformPath
import atc.sandbox.{ReplSession, SandboxConfig}

import java.io.IOException
import java.nio.file.{Files, LinkOption, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable.ListBuffer
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** A recording test environment: a fresh temp root, a policy with a scripted
  * permission prompter, and a [[Host]] whose output, LLM calls, questions and
  * TODO updates are captured. Optionally opens sandbox REPL sessions on it.
  *
  * The `IOCap` for direct host calls is constructed here (its constructor is
  * `private[atc]`); it is only a label, so any instance will do. */
final class TestEnv(
  mkRules: Path => List[FileRule] = TestEnv.defaultRules,
  commands: List[String] = List("echo"),
  hosts: List[String] = Nil,
  prefix: String = "atc-test",
  denyCommands: List[String] = Nil,
  denyHosts: List[String] = Nil,
  environmentRules: List[EnvironmentRule] = Nil,
  denyEnv: List[String] = Nil,
  skills: () => List[atc.skills.Skill] = () => Nil,
  skillGlobalDir: Path = TestEnv.tempDir("atc-test-global"),
  reservedSkillNames: Set[String] = atc.commands.SlashCommand.reservedNames,
  memoryRules: List[MemoryRule] = TestEnv.defaultMemoryRules,
):
  val root: Path = TestEnv.tempDir(prefix).toRealPath().nn

  val prompter: ScriptedPrompter = ScriptedPrompter()
  export prompter.{decisions, decisions_=, defaultDecision, defaultDecision_=, onRequest, onRequest_=, requests}

  val policy: Policy =
    Policy(mkRules(root), commands, hosts, prompter, denyCommands, denyHosts, environmentRules, denyEnv, memoryRules)

  val memoryStore: MemoryStore = MemoryStore(skillGlobalDir, root)

  // ── recorded host interactions ──
  val agentOut: StringBuilder = StringBuilder()
  /** User-visible output; classified segments are wrapped as `<...>`. */
  val userOut: StringBuilder = StringBuilder()
  val chats: ListBuffer[String] = ListBuffer()
  val classifiedChats: ListBuffer[String] = ListBuffer()
  val questions: ListBuffer[(String, List[String], Boolean)] = ListBuffer()
  var answers: List[Option[String]] = Nil
  var shownTodos: List[Todo] = Nil
  /** The tab titles the agent set, in order. */
  val titles: ListBuffer[String] = ListBuffer()
  /** Skill creation/update proposals shown to the user, and scripted decisions for them. */
  val skillProposals: ListBuffer[atc.skills.SkillWritePreview] = ListBuffer()
  var skillDecisions: List[Decision] = Nil

  @volatile var session: Option[ReplSession] = None

  /** Commands that ran long enough to be shown live, and what they wrote while live. */
  val liveCommands: ListBuffer[String] = ListBuffer()
  val liveCommandOut: StringBuilder = StringBuilder()
  private val commandsWrappedCount = AtomicInteger(0)
  /** How many commands ran inside `whileCommandRuns` (the clock-pausing hook). */
  def commandsWrapped: Int = commandsWrappedCount.get()
  /** What the user was shown about spawned processes (started / input / exited). */
  val processEvents: ListBuffer[String] = ListBuffer()
  /** The previews of the file changes the host reported. */
  val fileChanges: ListBuffer[FileChange] = ListBuffer()
  /** What monitors sent the agent, as (id, name, text), and what they showed the user. */
  val monitorMessages: ListBuffer[(Int, String, String)] = ListBuffer()
  val monitorEvents: ListBuffer[(Int, String)] = ListBuffer()
  /** The live (processes, monitors) the host reported, in order. */
  val backgrounds: ListBuffer[(Int, Int)] = ListBuffer()
  /** The images registered for the agent's reply (`showImages`), and whether the UI claims to show them. */
  val sharedImages: ListBuffer[Map[String, atc.llm.ImageInput]] = ListBuffer()
  @volatile var imagesDisplayable: Boolean = true

  val output: HostOutput = new HostOutput:
    def print(agentText: String, userText: String): Unit = agentOut.synchronized:
      agentOut.append(agentText)
      session.foreach(_.printStream.print(agentText))
      userOut.append(if agentText == userText then userText else s"<$userText>")
    override def commandRunning(commandLine: String): Unit = liveCommands.synchronized(liveCommands += commandLine)
    override def whileCommandRuns[T](body: => T): T =
      commandsWrappedCount.incrementAndGet()
      // Mirror `App`: the time a command runs does not count against the
      // evaluation timeout of the snippet that launched it.
      session match
        case Some(s) =>
          s.clock.pause()
          try body
          finally s.clock.resume()
        case None => body
    override def processStarted(id: Int, commandLine: String): Unit =
      processEvents.synchronized(processEvents += s"p$id started: $commandLine")
    override def processInput(id: Int, text: String): Unit =
      processEvents.synchronized(processEvents += s"p$id < $text")
    override def processExited(id: Int, exitCode: Int): Unit =
      processEvents.synchronized(processEvents += s"p$id exited $exitCode")
    override def commandOutput(text: String): Unit = liveCommandOut.synchronized(liveCommandOut.append(text))
    override def fileChanged(change: FileChange): Unit = fileChanges.synchronized(fileChanges += change)
    override def monitorMessage(id: Int, name: String, text: String): Unit =
      monitorMessages.synchronized(monitorMessages += ((id, name, text)))
    override def monitorEvent(id: Int, text: String): Unit = monitorEvents.synchronized(monitorEvents += ((id, text)))
    override def backgroundChanged(processes: Int, monitors: Int): Unit =
      backgrounds.synchronized(backgrounds += ((processes, monitors)))
    override def imagesShared(images: Map[String, atc.llm.ImageInput]): Boolean =
      sharedImages.synchronized(sharedImages += images)
      imagesDisplayable

  val llm: HostLlm = new HostLlm:
    def chat(m: String): String =
      chats.synchronized(chats += m)
      s"normal:$m"
    def classifiedChat(m: String): String =
      classifiedChats.synchronized(classifiedChats += m)
      s"safe:$m"

  val ui: HostUi = new HostUi:
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
      questions.synchronized:
        questions += ((question, options, multiple))
        answers match
          case a :: rest =>
            answers = rest
            a
          case Nil => None
    def showTodos(items: List[Todo]): Unit = shownTodos = items
    def setTitle(title: String): Unit = titles.synchronized(titles += title)
    override def confirmSkill(preview: atc.skills.SkillWritePreview): Decision =
      skillProposals.synchronized:
        skillProposals += preview
        skillDecisions match
          case d :: rest =>
            skillDecisions = rest
            d
          case Nil => Decision.Deny

  val host: Host = Host(
    policy,
    root,
    output,
    llm,
    ui,
    skills = skills,
    skillProjectRoot = () => Some(root),
    skillGlobalDir = skillGlobalDir,
    reservedSkillNames = reservedSkillNames,
    memoryStoreOpt = Some(memoryStore),
  )

  /** Root capabilities for calling the host directly from tests. */
  given io: IOCap = new IOCap()
  given user: UserIO = new UserIO()
  given fs: FileSystem = host.fileSystem
  given mem: Memory = host.memory
  given ex: Exec = host.processes
  given net: Network = host.network

  // ── helpers ──
  def file(rel: String, content: String): Path =
    val p = root.resolve(rel).nn
    Option(p.getParent).foreach(Files.createDirectories(_))
    Files.writeString(p, content)
    p
  def dir(rel: String): Path = Files.createDirectories(root.resolve(rel)).nn
  def contents(rel: String): String = Files.readString(root.resolve(rel)).nn
  def existsOnDisk(rel: String): Boolean = Files.exists(root.resolve(rel))
  /** Relative to the root; listings already come relative when inside the root. */
  def rel(p: String): String =
    val path = Path.of(p)
    if path.isAbsolute then PlatformPath.portable(root.relativize(path)) else p.replace('\\', '/')

  /** A value quoted for interpolation into a sandbox Scala snippet. */
  def scalaString(value: Any): String = ScalaSource.stringLiteral(String.valueOf(value))

  def clearOutput(): Unit = agentOut.synchronized:
    agentOut.clear()
    userOut.clear()

  /** Reset recorded per-test state and revoke session grants so tests sharing one
    * `TestEnv` do not depend on execution order. */
  def reset(): Unit =
    clearOutput()
    prompter.reset()
    policy.sessionGrants.foreach(policy.revoke)
    chats.synchronized(chats.clear())
    classifiedChats.synchronized(classifiedChats.clear())
    questions.synchronized:
      questions.clear()
      answers = Nil
    shownTodos = Nil
    titles.synchronized(titles.clear())
    skillProposals.synchronized:
      skillProposals.clear()
      skillDecisions = Nil
    liveCommands.synchronized(liveCommands.clear())
    liveCommandOut.synchronized(liveCommandOut.clear())
    commandsWrappedCount.set(0)
    processEvents.synchronized(processEvents.clear())
    fileChanges.synchronized(fileChanges.clear())
    monitorMessages.synchronized(monitorMessages.clear())
    monitorEvents.synchronized(monitorEvents.clear())
    backgrounds.synchronized(backgrounds.clear())

  /** Open a sandbox session on this host (installs it as the sandbox API). */
  def newSession(
    safeMode: Boolean = true,
    timeoutMs: Option[Long] = Some(60000L),
    preambleOverride: Option[String] = None,
    mode: Mode = Mode.Full
  ): ReplSession =
    policy.mode = mode
    val s = ReplSession(SandboxConfig(safeMode, mode, timeoutMs), host, preambleOverride).init()
    session = Some(s)
    s

/** Answers permission requests with the scripted decisions in order and returns
  * `defaultDecision` once they run out. Every request is recorded. */
final class ScriptedPrompter(
  var decisions: List[Decision] = Nil,
  var defaultDecision: Decision = Decision.Deny,
) extends PermissionPrompter:
  val requests: ListBuffer[PermissionRequest] = ListBuffer()
  /** Called on every request before its decision (e.g. to simulate a slow user). */
  var onRequest: PermissionRequest => Unit = _ => ()

  def reset(): Unit = synchronized:
    requests.clear()
    decisions = Nil
    onRequest = _ => ()

  def ask(request: PermissionRequest): Decision =
    val hook = synchronized:
      requests += request
      onRequest
    hook(request)
    synchronized:
      decisions match
        case d :: rest =>
          decisions = rest
          d
        case Nil => defaultDecision

object TestEnv:
  /** The value of `c`, which tests may read and agent code never can. */
  def reveal[T](c: Classified[T]): T = ClassifiedImpl.unwrap(c).get

  private val tempDirs = ConcurrentLinkedQueue[Path]()
  java.lang.Runtime.getRuntime.nn.addShutdownHook(Thread(() => tempDirs.asScala.foreach(deleteTree)))

  /** A new temporary directory, deleted with its contents when the test JVM exits. */
  def tempDir(prefix: String): Path =
    val dir = Files.createTempDirectory(prefix).nn
    tempDirs.add(dir)
    dir

  /** Minimal no-op host wired with `policy` and `gitIgnore` (for suites that test host
    * behavior directly without needing a recording `TestEnv`). */
  def noopHost(root: Path, policy: Policy, gitIgnore: GitIgnore = GitIgnore.Disabled): Host =
    val output = new HostOutput:
      def print(agentText: String, userText: String): Unit = ()
    val llm = new HostLlm:
      def chat(m: String) = m
      def classifiedChat(m: String) = m
    val ui = new HostUi:
      def askUser(question: String, options: List[String], multiple: Boolean): Option[String] = None
      def showTodos(items: List[Todo]): Unit = ()
      def setTitle(title: String): Unit = ()
    Host(policy, root, output, llm, ui, gitIgnore)

  /** Delete `path` and whatever a directory holds. A link, or a Windows junction, which
    * reads as a directory that is also "other", is removed without being entered. */
  private[atc] def deleteTree(path: Path): Unit =
    val attributes =
      try Some(Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS).nn)
      catch case _: IOException => None
    for a <- attributes do
      if a.isDirectory && !a.isOther then
        try Using.resource(Files.list(path).nn)(_.iterator.nn.asScala.foreach(deleteTree))
        catch case _: IOException => ()
      try Files.deleteIfExists(path)
      catch case _: IOException => ()

  /** Create a symbolic link when the platform/account permits it. Ordinary
    * Windows users may not have Developer Mode or SeCreateSymbolicLinkPrivilege. */
  def trySymbolicLink(link: Path, target: Path): Boolean =
    try
      Files.createSymbolicLink(link, target)
      true
    catch case _: IOException | _: UnsupportedOperationException | _: SecurityException => false

  /** The working directory is writable; nothing else is accessible. */
  val defaultRules: Path => List[FileRule] = root => List(FileRule(PathPattern(".", root), Some(Access.Write), None))

  /** Project memory is writable, secrets/credentials/private/classified namespaces are classified,
    * and global memory requires explicit permission. */
  val defaultMemoryRules: List[MemoryRule] = List(
    MemoryRule(MemoryPattern("project"), Some(Access.Write), None),
    MemoryRule(MemoryPattern("secrets"), None, Some(true)),
    MemoryRule(MemoryPattern("credentials"), None, Some(true)),
    MemoryRule(MemoryPattern("private"), None, Some(true)),
    MemoryRule(MemoryPattern("classified"), None, Some(true)),
  )

  /** Writable cwd with a classified `secrets/` directory and the `.env` component pattern. */
  val withSecrets: Path => List[FileRule] = root =>
    List(
      FileRule(PathPattern(".", root), Some(Access.Write), None),
      FileRule(PathPattern("secrets", root), None, Some(true)),
      FileRule(PathPattern(".env", root), None, Some(true)),
    )

  /** A second temp directory outside any root, with one readable file. */
  def outsideDir(content: String = "outside"): Path =
    val d = tempDir("atc-outside").toRealPath().nn
    Files.writeString(d.resolve("o.txt"), content)
    d
