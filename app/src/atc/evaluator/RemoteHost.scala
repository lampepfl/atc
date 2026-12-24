package atc.evaluator

import atc.host.{AgentPrinting, ClassifiedImpl, Host, HostMonitors}
import atc.lib.*

import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.ConcurrentHashMap
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

// The agent API as the evaluator process implements it. Every effect is a call to the host,
// which checks it as it checks in-process calls; capabilities travel as the host's scope ids.
// Classified values, callback results and parallel tasks stay here.

private[evaluator] final class RemoteFileSystem(val scope: Long) extends FileSystem

/** `network` is the scope of the `Network` a `withNetwork` block derived it from. */
private[evaluator] final class RemoteExec(
  val scope: Long,
  val network: Option[Long],
  val env: Map[String, String] = Map.empty,
  val sealedBlock: Boolean = false,
) extends Exec

private[evaluator] final class RemoteNetwork(val scope: Long) extends Network

/** Token that opens classified values only while its enclosing `classified` block is active. */
private[evaluator] final class RemoteSealed extends Sealed:
  @volatile var open: Boolean = true

/** Raised in the host when a callback failed here; the original throwable stays here. */
private[evaluator] final class CallbackFailed extends RuntimeException("the callback failed in the evaluator")

private[evaluator] final class RemoteProcess(val id: Int, val commandLine: String, scope: Long, host: RemoteHost)
    extends Process:
  private def call(op: String)(args: Encoder => Unit): Decoder =
    host.channel.call(Rpc.ProcessPrefix + op) { e => e.long(scope).int(id); args(e) }
  private def call(op: String): Decoder = call(op)(_ => ())
  def isAlive: Boolean = call("isAlive").bool()
  def exitCode: Option[Int] = call("exitCode").optionalLong().map(_.toInt)
  def send(text: String): Unit = call("send")(_.string(text))
  def sendLine(line: String): Unit = call("sendLine")(_.string(line))
  def closeStdin(): Unit = call("closeStdin")
  def read(): String = call("read").string()
  def readErr(): String = call("readErr").string()
  def readUntil(regex: String, timeoutMs: Long): String =
    call("readUntil")(_.string(regex).long(timeoutMs)).string()
  def waitFor(timeoutMs: Long): Option[ProcessResult] =
    val d = call("waitFor")(_.long(timeoutMs))
    Option.when(d.bool())(ProcessResult(d.int(), d.string(), d.string()))
  def kill(): Unit = call("kill")
  override def toString: String = s"Process(p$id, \"$commandLine\")"

private[evaluator] final class RemoteHost(val channel: Channel) extends Interface, Derivations, AgentPrinting,
      RemoteMemoryApi:
  def help(name: String): String = call(Rpc.Help)(_.string(name)).string()
  def texts: Map[String, String] =
    val sent = call(Rpc.Texts)(_ => ()).stringMap()
    sent.withDefault: key =>
      val names =
        if sent.isEmpty then "this call sent no texts" else s"it sent ${sent.keys.toList.sorted.mkString(", ")}"
      throw java.util.NoSuchElementException(s"No text named \"$key\" in this call's texts; $names.")

  def setTitle(title: String)(using UserIO): Unit = call(Rpc.SetTitle)(_.string(title))
  def viewImage(path: String)(using fs: FileSystem, user: UserIO): Unit =
    if ClassifiedImpl.running then
      throw SecurityException("viewImage cannot be called inside a classified computation")
    call(Rpc.ViewImage)(_.long(scopeOf(fs)).string(path))
  def viewImage(bytes: Array[Byte], label: String)(using UserIO): Unit =
    if ClassifiedImpl.running then
      throw SecurityException("viewImage cannot be called inside a classified computation")
    call(Rpc.ViewBytes)(_.bytes(bytes).string(label))
  def readSkill(name: String): Option[Skill] =
    val d = call(Rpc.ReadSkill)(_.string(name))
    Option.when(d.bool())(d.skill())
  def searchSkill(): List[Skill] = searchSkill("")
  def searchSkill(query: String): List[Skill] =
    val d = call(Rpc.SearchSkill)(_.string(query))
    List.fill(d.count())(d.skill())
  def createSkill(skill: Skill)(using UserIO, FileSystem): String = createSkill(skill, "")
  def createSkill(skill: Skill, reason: String)(using user: UserIO, fs: FileSystem): String =
    call(Rpc.CreateSkill)(_.long(scopeOf(fs)).skill(skill).string(reason)).string()

  // A monitor's closure stays with its REPL. Scheduling, limits and delivery belong to the host.
  private val monitorTasks = ConcurrentHashMap[java.lang.Long, Monitor]()
  def addMonitor(name: String, schedule: Schedule)(using UserIO, IOCap)(create: () => Monitor): Int =
    // Validate schedule and monitor cap on the host before executing `create()`'s side effects.
    call(Rpc.CheckMonitor)(_.long(schedule.everyMs).long(schedule.delayMs).int(schedule.maxRuns))
    val id = callbackIds.incrementAndGet()
    monitorTasks.put(id, create())
    try
      call(Rpc.AddMonitor)(
        _.long(id).string(name).long(schedule.everyMs).long(schedule.delayMs).int(schedule.maxRuns)
      ).int()
    catch
      case e: Throwable =>
        monitorTasks.remove(id)
        throw e
  def runMonitor(id: Long): Unit =
    HostMonitors.current.set(1)
    try Option(monitorTasks.get(id)).foreach(_.run(text => call(Rpc.MonitorSend)(_.long(id).string(text))))
    finally HostMonitors.current.remove()
  def forgetMonitor(id: Long): Unit = monitorTasks.remove(id)
  def monitors(using UserIO): List[MonitorInfo] =
    val d = call(Rpc.Monitors)(_ => ())
    List.fill(d.count())(MonitorInfo(d.int(), d.string(), d.int(), d.optionalString()))
  def stopMonitor(id: Int)(using UserIO): Unit = call(Rpc.StopMonitor)(_.int(id))

  private val callbacks = ConcurrentHashMap[java.lang.Long, Long => Unit]()
  private val callbackIds = AtomicLong()

  private def call(method: String)(args: Encoder => Unit): Decoder = channel.call(method)(args)

  private def scopeOf(capability: AnyRef): Long = capability match
    case fs: RemoteFileSystem => fs.scope
    case ex: RemoteExec => ex.scope
    case net: RemoteNetwork => net.scope
    case other => throw SecurityException(s"Unknown capability implementation: ${other.getClass.getName}")

  private def execOf(capability: Exec): RemoteExec = capability match
    case ex: RemoteExec => ex
    case other => throw SecurityException(s"Unknown capability implementation: ${other.getClass.getName}")

  /** A failure, null, or oversized value goes as `bool(false)` without throwing to agent code,
    * preserving Classified failure-blindness across the channel frame limit. */
  private[evaluator] def encodeClassified(e: Encoder, content: Classified[String]): Unit =
    val encoded = ClassifiedImpl.attempt:
      ClassifiedImpl.unwrap(content) match
        case Success(value) =>
          val s = value.asInstanceOf[String | Null]
          if s == null then None
          else
            val bytes = s.getBytes(UTF_8)
            Option.when(bytes.length <= RemoteHost.MaxClassifiedPayloadBytes)(bytes)
        case Failure(_) => None
    encoded match
      case Success(Some(bytes)) => e.bool(true).bytes(bytes)
      case _ => e.bool(false)

  private def encodeOptions(e: Encoder, o: ExecOptions): Unit =
    e.string(o.workingDir).long(o.timeoutMs).string(o.stdin).stringMap(o.env)
  private def decodeResult(d: Decoder): ProcessResult = ProcessResult(d.int(), d.string(), d.string())
  private def decodeMatches(d: Decoder): List[GrepMatch] =
    List.fill(d.count())(GrepMatch(d.string(), d.int(), d.string()))
  private def encodeExec(e: Encoder, ex: Exec): Encoder =
    val remote = execOf(ex)
    e.long(remote.scope).optionalLong(remote.network).stringMap(remote.env)

  /** Call the host with a callback id and run `body` when the host calls back with the new
    * scope id. A failure in `body` stays here; the host sees only [[CallbackFailed]] so it
    * closes the scope cleanly and the original throwable is rethrown here. */
  private[evaluator] def withCallback[T](method: String)(args: Encoder => Unit)(body: Long => T): T =
    val id = callbackIds.incrementAndGet()
    var outcome: Try[T] = Failure(IllegalStateException(s"$method did not run its block"))
    callbacks.put(
      id,
      scope =>
        outcome =
          try Success(body(scope))
          catch
            case e: Throwable =>
              outcome = Failure(e)
              throw CallbackFailed(),
    )
    try
      call(method) { e => args(e); e.long(id) }
      outcome.get
    catch
      case e: RemoteFailure if e.className == classOf[CallbackFailed].getName => outcome.get
    finally callbacks.remove(id)

  /** Invoked by [[EvaluatorMain]] when the host calls back into a `request*` or `classified` block. */
  def runCallback(id: Long, scope: Long): Unit =
    val body = Option(callbacks.get(id)).getOrElse(throw IllegalStateException(s"no callback $id"))
    body(scope)

  // ── Derivations: base scope is always 0 ──
  def fileSystem(using IOCap): FileSystem = RemoteFileSystem(0)
  def readOnlyFileSystem(using IOCap): FileSystem = RemoteFileSystem(0)
  def processes(using IOCap): Exec = RemoteExec(0, None)
  def readOnlyProcesses(using IOCap): Exec = RemoteExec(0, None)
  def network(using IOCap): Network = RemoteNetwork(0)

  // ── files ──
  def requestFiles[T, C <: caps.CapSet](path: String)(using UserIO, FileSystem)(op: FileSystem ?=> T): T =
    requestFiles(path, Access.Read, "")(op)
  def requestFiles[T, C <: caps.CapSet](path: String, access: Access)(using
    UserIO,
    FileSystem
  )(
    op: FileSystem ?=> T
  ): T =
    requestFiles(path, access, "")(op)
  def requestFiles[T, C <: caps.CapSet](path: String, reason: String)(using
    UserIO,
    FileSystem
  )(
    op: FileSystem ?=> T
  ): T =
    requestFiles(path, Access.Read, reason)(op)
  def requestFiles[T, C <: caps.CapSet](path: String, access: Access, reason: String)(using
    user: UserIO,
    parent: FileSystem,
  )(op: FileSystem ?=> T): T =
    withCallback(Rpc.RequestFiles)(_.long(scopeOf(parent)).string(path).int(access.ordinal).string(reason)): scope =>
      op(using RemoteFileSystem(scope))

  def read(path: String)(using fs: FileSystem): String = call(Rpc.Read)(_.long(scopeOf(fs)).string(path)).string()
  def readLines(path: String)(using fs: FileSystem): List[String] =
    call(Rpc.ReadLines)(_.long(scopeOf(fs)).string(path)).strings()
  def readRange(path: String, from: Int, to: Int)(using fs: FileSystem): String =
    call(Rpc.ReadRange)(_.long(scopeOf(fs)).string(path).int(from).int(to)).string()
  def cat(path: String)(using fs: FileSystem, user: UserIO): Unit =
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: cat cannot print inside a classified computation")
    call(Rpc.Cat)(_.long(scopeOf(fs)).string(path).bool(false))
  def cat(path: String, from: Int, to: Int)(using fs: FileSystem, user: UserIO): Unit =
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: cat cannot print inside a classified computation")
    call(Rpc.Cat)(_.long(scopeOf(fs)).string(path).bool(true).int(from).int(to))
  def readBytes(path: String)(using fs: FileSystem): Array[Byte] =
    call(Rpc.ReadBytes)(_.long(scopeOf(fs)).string(path)).bytes()
  def write(path: String, content: String)(using fs: FileSystem): Unit =
    call(Rpc.Write)(_.long(scopeOf(fs)).string(path).string(content))
  def writeBytes(path: String, content: Array[Byte])(using fs: FileSystem): Unit =
    call(Rpc.WriteBytes)(_.long(scopeOf(fs)).string(path).bytes(content))
  def writeClassified(path: String, content: Classified[String])(using fs: FileSystem): Unit =
    call(Rpc.WriteClassified)(e => encodeClassified(e.long(scopeOf(fs)).string(path), content))
  def move(from: String, to: String)(using fs: FileSystem): Unit =
    call(Rpc.Move)(_.long(scopeOf(fs)).string(from).string(to))
  def copy(from: String, to: String)(using fs: FileSystem): Unit =
    call(Rpc.Copy)(_.long(scopeOf(fs)).string(from).string(to))
  def sed(path: String, pattern: String, replacement: String)(using fs: FileSystem): Int =
    call(Rpc.Sed)(_.long(scopeOf(fs)).string(path).string(pattern).string(replacement)).int()
  def replaceExact(path: String, oldText: String, newText: String)(using fs: FileSystem): Unit =
    call(Rpc.ReplaceExact)(_.long(scopeOf(fs)).string(path).string(oldText).string(newText))
  def replaceLines(path: String, from: Int, to: Int, replacement: String)(using fs: FileSystem): String =
    call(Rpc.ReplaceLines)(_.long(scopeOf(fs)).string(path).int(from).int(to).string(replacement)).string()
  def insertLines(path: String, afterLine: Int, content: String)(using fs: FileSystem): Unit =
    call(Rpc.InsertLines)(_.long(scopeOf(fs)).string(path).int(afterLine).string(content))
  def append(path: String, content: String)(using fs: FileSystem): Unit =
    call(Rpc.Append)(_.long(scopeOf(fs)).string(path).string(content))
  def exists(path: String)(using fs: FileSystem): Boolean = call(Rpc.Exists)(_.long(scopeOf(fs)).string(path)).bool()
  def isDirectory(path: String)(using fs: FileSystem): Boolean =
    call(Rpc.IsDirectory)(_.long(scopeOf(fs)).string(path)).bool()
  def mkdir(path: String)(using fs: FileSystem): Unit = call(Rpc.Mkdir)(_.long(scopeOf(fs)).string(path))
  def delete(path: String)(using fs: FileSystem): Unit = call(Rpc.Delete)(_.long(scopeOf(fs)).string(path))
  def ls(dir: String)(using fs: FileSystem): List[String] = call(Rpc.Ls)(_.long(scopeOf(fs)).string(dir)).strings()
  def walk(dir: String)(using fs: FileSystem): List[String] = call(Rpc.Walk)(_.long(scopeOf(fs)).string(dir)).strings()
  def grep(path: String, pattern: String)(using fs: FileSystem): List[GrepMatch] =
    decodeMatches(call(Rpc.Grep)(_.long(scopeOf(fs)).string(path).string(pattern)))
  def grepRecursive(dir: String, pattern: String)(using fs: FileSystem): List[GrepMatch] =
    decodeMatches(call(Rpc.GrepRecursive)(_.long(scopeOf(fs)).string(dir).string(pattern).optionalString(None)))
  def grepRecursive(dir: String, pattern: String, glob: String)(using fs: FileSystem): List[GrepMatch] =
    decodeMatches(call(Rpc.GrepRecursive)(_.long(scopeOf(fs)).string(dir).string(pattern).optionalString(Some(glob))))
  def search(dir: String, pattern: String, glob: String, options: SearchOptions)(using fs: FileSystem): SearchResult =
    val d = call(Rpc.Search)(
      _.long(scopeOf(fs)).string(dir).string(pattern).string(glob)
        .int(options.maxMatches).int(options.maxFiles).int(options.maxLinesPerFile)
        .int(options.maxLineChars).int(options.maxCharsPerFile)
    )
    SearchResult(decodeMatches(d), d.int(), d.bool())
  def find(dir: String, glob: String)(using fs: FileSystem): List[String] =
    call(Rpc.Find)(_.long(scopeOf(fs)).string(dir).string(glob)).strings()
  def quote(text: String): String = java.util.regex.Pattern.quote(text).nn
  def quoteReplacement(text: String): String = java.util.regex.Matcher.quoteReplacement(text).nn

  // ── commands ──
  def requestExec[T](commands: Iterable[String])(op: Exec ?=> T)(using UserIO, Exec): T =
    requestExec(commands, "")(op)
  def requestExec[T](commands: Iterable[String], reason: String)(op: Exec ?=> T)(using UserIO, Exec): T =
    requestExecWith(commands, reason, None)(op)
  def requestExec[T](commands: Iterable[String], env: Map[String, String])(op: Exec ?=> T)(using UserIO, Exec): T =
    requestExecWith(commands, "", Some(env))(op)
  def requestExec[T](commands: Iterable[String], reason: String, env: Map[String, String])(op: Exec ?=> T)(using
    UserIO,
    Exec,
  ): T =
    requestExecWith(commands, reason, Some(env))(op)
  private def requestExecWith[T](commands: Iterable[String], reason: String, env: Option[Map[String, String]])(
    op: Exec ?=> T
  )(using parent: Exec): T =
    val ex = execOf(parent)
    withCallback(Rpc.RequestExec) { e =>
      encodeExec(e, parent).strings(commands).string(reason).bool(env.isDefined)
      env.foreach(e.stringMap)
    }(scope => op(using RemoteExec(scope, ex.network, ex.env, ex.sealedBlock)))
  def withEnv[T](vars: Map[String, String])(using parent: Exec)(op: Exec ?=> T): T =
    val ex = execOf(parent)
    val env = call(Rpc.WithEnv)(e => encodeExec(e, parent).stringMap(vars)).stringMap()
    op(using RemoteExec(ex.scope, ex.network, env, ex.sealedBlock))
  def exec(command: String, args: Seq[String], workingDir: String)(using Exec, FileSystem): ProcessResult =
    exec(command, args, ExecOptions(workingDir = workingDir))
  def exec(command: String, options: ExecOptions)(using Exec, FileSystem): ProcessResult = exec(command, Nil, options)
  def exec(command: String)(using Exec, FileSystem): ProcessResult = exec(command, Nil, ExecOptions())
  def exec(command: String, args: Seq[String])(using Exec, FileSystem): ProcessResult =
    exec(command, args, ExecOptions())
  def exec(command: String, args: Seq[String], options: ExecOptions)(using ex: Exec, fs: FileSystem): ProcessResult =
    runCommand(Rpc.Exec, command, args, options, ex, fs)
  def execOutput(command: String, options: ExecOptions)(using Exec, FileSystem): String =
    execOutput(command, Nil, options)
  def execOutput(command: String)(using Exec, FileSystem): String = execOutput(command, Nil, ExecOptions())
  def execOutput(command: String, args: Seq[String])(using Exec, FileSystem): String =
    execOutput(command, args, ExecOptions())
  def execOutput(command: String, args: Seq[String], options: ExecOptions)(using ex: Exec, fs: FileSystem): String =
    checkClassifiedExec(ex)
    call(Rpc.ExecOutput) { e =>
      encodeExec(e, ex).long(scopeOf(fs)).string(command).strings(args); encodeOptions(e, options)
    }.string()
  def execReadOnly(command: String, options: ExecOptions)(using Exec, FileSystem): ProcessResult =
    execReadOnly(command, Nil, options)
  def execReadOnly(command: String)(using Exec, FileSystem): ProcessResult = execReadOnly(command, Nil, ExecOptions())
  def execReadOnly(command: String, args: Seq[String])(using Exec, FileSystem): ProcessResult =
    execReadOnly(command, args, ExecOptions())
  def execReadOnly(command: String, args: Seq[String], options: ExecOptions)(using
    ex: Exec,
    fs: FileSystem,
  ): ProcessResult =
    runCommand(Rpc.ExecReadOnly, command, args, options, ex, fs)
  private def checkClassifiedExec(ex: Exec): Unit =
    if ClassifiedImpl.running && !execOf(ex).sealedBlock then
      throw SecurityException(
        "Access denied: commands inside a classified computation must use the classified { ... } block's capabilities"
      )
  private def runCommand(
    method: String,
    line: String,
    args: Seq[String],
    options: ExecOptions,
    ex: Exec,
    fs: FileSystem,
  ) =
    checkClassifiedExec(ex)
    decodeResult(call(method) { e =>
      encodeExec(e, ex).long(scopeOf(fs)).string(line).strings(args)
      encodeOptions(e, options)
    })
  def spawn(command: String)(using ex: Exec, fs: FileSystem): Process = spawn(command, ExecOptions())
  def spawn(command: String, options: ExecOptions)(using ex: Exec, fs: FileSystem): Process =
    checkClassifiedExec(ex)
    val d = call(Rpc.Spawn) { e => encodeExec(e, ex).long(scopeOf(fs)).string(command); encodeOptions(e, options) }
    RemoteProcess(d.int(), d.string(), scopeOf(ex), this)
  def runningProcesses(using ex: Exec): List[Process] =
    val d = call(Rpc.RunningProcesses)(_.long(scopeOf(ex)))
    List.fill(d.count())(RemoteProcess(d.int(), d.string(), scopeOf(ex), this))
  def withNetwork[T](op: Exec ?=> T)(using ex: Exec, net: Network): T =
    call(Rpc.CheckWithNetwork)(_.long(scopeOf(ex)).long(scopeOf(net)))
    op(using RemoteExec(scopeOf(ex), Some(scopeOf(net)), execOf(ex).env, execOf(ex).sealedBlock))

  // ── network ──
  def requestNetwork[T](hosts: Iterable[String])(op: Network ?=> T)(using UserIO, Network): T =
    requestNetwork(hosts, "")(op)
  def requestNetwork[T](hosts: Iterable[String], reason: String)(op: Network ?=> T)(using
    user: UserIO,
    parent: Network,
  ): T =
    withCallback(Rpc.RequestNetwork)(_.long(scopeOf(parent)).strings(hosts).string(reason))(scope =>
      op(using RemoteNetwork(scope))
    )

  private def http(
    form: String,
    method: String,
    url: String,
    body: Option[String],
    contentType: Option[String],
    headers: Map[String, String],
    net: Network,
  ): Decoder =
    call(Rpc.Http) { e =>
      e.long(scopeOf(net)).string(form).string(method).string(url).optionalString(body).optionalString(contentType)
      e.stringMap(headers)
    }
  def httpGet(url: String)(using net: Network): String = http("get", "GET", url, None, None, Map(), net).string()
  def httpGet(url: String, headers: Map[String, String])(using net: Network): String =
    http("get", "GET", url, None, None, headers, net).string()
  def httpPost(url: String, body: String, headers: Map[String, String])(using Network): String =
    httpPost(url, body, "application/json", headers)
  def httpRequest(method: String, url: String, headers: Map[String, String])(using Network): HttpResponse =
    httpRequest(method, url, "", headers)
  def httpPost(url: String, body: String)(using net: Network): String =
    http("post", "POST", url, Some(body), None, Map(), net).string()
  def httpPost(url: String, body: String, contentType: String)(using net: Network): String =
    http("post", "POST", url, Some(body), Some(contentType), Map(), net).string()
  def httpPost(url: String, body: String, contentType: String, headers: Map[String, String])(using
    net: Network
  ): String =
    http("post", "POST", url, Some(body), Some(contentType), headers, net).string()
  def httpRequest(method: String, url: String)(using net: Network): HttpResponse =
    response(http("request", method, url, None, None, Map(), net))
  def httpRequest(method: String, url: String, body: String)(using net: Network): HttpResponse =
    response(http("request", method, url, Some(body), None, Map(), net))
  def httpRequest(method: String, url: String, body: String, headers: Map[String, String])(using
    net: Network
  ): HttpResponse =
    response(http("request", method, url, Some(body), None, headers, net))
  private def response(d: Decoder): HttpResponse = HttpResponse(d.int(), d.string())

  // ── concurrency: tasks are closures here; monitor ticks run sequentially on their conversation ──
  def parallel[A, C <: caps.CapSet](tasks: Seq[() => A]): List[A] =
    if HostMonitors.current.get() != 0 then tasks.toList.map(_())
    else Host.parallel(tasks)

  protected def printViews(agent: String, user: String): Unit =
    val boundedUser =
      if user.length <= RemoteHost.MaxPrintChars then user
      else user.take(RemoteHost.MaxPrintChars) + "... [truncated]"
    call(Rpc.Show)(_.string(agent).string(boundedUser))

  // ── the user ──
  def ask(question: String)(using UserIO): Option[String] = ask(question, Nil, false)
  def ask(question: String, options: List[String])(using UserIO): Option[String] = ask(question, options, false)
  def ask(question: String, options: List[String], multiple: Boolean)(using UserIO): Option[String] =
    call(Rpc.Ask)(_.string(question).strings(options).bool(multiple)).optionalString()
  def setTodos(items: List[Todo])(using UserIO): Unit =
    call(Rpc.SetTodos) { e => e.int(items.size); items.foreach(t => e.string(t.text).int(t.status.ordinal)) }
  def todos(using UserIO): List[Todo] =
    val d = call(Rpc.Todos)(_ => ())
    List.fill(d.count())(Todo(d.string(), d.enumValue(TodoStatus.values, "TodoStatus")))
  def markTodo(text: String, status: TodoStatus)(using UserIO): Unit =
    call(Rpc.MarkTodo)(_.string(text).int(status.ordinal))
  def setTaskNotes(notes: TaskNotes)(using UserIO): Unit =
    call(Rpc.SetTaskNotes)(
      _.string(notes.goal).strings(notes.constraints).strings(notes.completed).strings(notes.remaining)
    )
  def taskNotes(using UserIO): TaskNotes =
    val d = call(Rpc.TaskNotes)(_ => ())
    TaskNotes(d.string(), d.strings(), d.strings(), d.strings())

  def classify[T](value: T): Classified[T] = ClassifiedImpl(Success(value))

  // The block runs here; the host opens and closes its sealed scope, and the result stays here.
  def classified[T](using
    fs: FileSystem,
    ex: Exec,
  )(op: (Sealed, FileSystem, Exec) ?=> T)
    : Classified[T] =
    val fsScope = scopeOf(fs)
    val remoteEx = execOf(ex)
    ClassifiedImpl(ClassifiedImpl.attempt(
      withCallback(Rpc.Classified)(_.long(fsScope).long(remoteEx.scope).stringMap(remoteEx.env)): scope =>
        val token = RemoteSealed()
        try op(using token, RemoteFileSystem(scope), RemoteExec(scope, None, remoteEx.env, sealedBlock = true))
        finally token.open = false
    ))

  extension [T](c: Classified[T])
    def reveal(using token: Sealed): T =
      token match
        case r: RemoteSealed if r.open && ClassifiedImpl.running => ClassifiedImpl.unwrap(c).get
        case _: RemoteSealed =>
          throw SecurityException("Access denied: reveal may only be called inside an active classified block")
        case other => throw SecurityException(s"Unknown capability implementation: ${other.getClass.getName}")

  // ── models: the clients and their keys stay in the host ──
  def chat(message: String)(using UserIO): String = call(Rpc.Chat)(_.string(message)).string()
  def classifiedChat(message: String): String = call(Rpc.ClassifiedChat)(_.string(message)).string()

private[evaluator] object RemoteHost:
  /** Cap serialized classified payloads well below [[Channel.MaxFrameBytes]] so oversized
    * values degrade to a classified failure instead of throwing a plain frame-limit error. */
  val MaxClassifiedPayloadBytes: Int = 32 * 1024 * 1024
  /** Cap user-only print output well below [[Channel.MaxFrameBytes]] for the same reason. */
  val MaxPrintChars: Int = 4 * 1024 * 1024
