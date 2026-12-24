package atc.host

import atc.evaluator.{Channel, Decoder, Encoder, Rpc}
import atc.lib.*
import atc.perms.ScopeId

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger
import scala.util.Failure

/** The host side of the evaluator process: decodes each call, rebuilds the capabilities
  * from their scope ids and runs [[Host]], which checks the call exactly as it checks an
  * in-process one. Everything here is untrusted input: requests are refused while neither
  * an evaluation nor a monitor tick is active, a scope is honoured only while it is open,
  * a process handle only from a scope that may see it, and a callback is a nested call
  * back into the evaluator on the same conversation. */
private[atc] final class HostDispatch(
  host: Host,
  channel: Channel,
  isActive: () => Boolean = () => true,
):
  private given UserIO = atc.lib.Runtime.rootUser
  private def fs(scope: Long): FileSystem = FileSystemImpl(ScopeId.fromLong(scope), host)
  private def ex(scope: Long, network: Option[Long], env: Map[String, String] = Map.empty): Exec =
    ExecImpl(ScopeId.fromLong(scope), env = env, network = network.map(ScopeId.fromLong))
  private def net(scope: Long): Network = NetworkImpl(ScopeId.fromLong(scope))
  private def memory(d: Decoder): Memory = MemoryImpl(ScopeId.fromLong(d.long()), host)

  /** Handles of the processes the evaluator started or listed, by id. */
  private val processes = ConcurrentHashMap[Int, ProcessImpl]()
  private val activeMonitors = AtomicInteger()
  // A tick can call send from a parallel worker or directly on its own conversation.
  private val monitorSend = ConcurrentHashMap[java.lang.Long, String => Unit]()

  private def scopeOf(capability: Scoped): Long = capability.scope.toLong

  private def callback(id: Long, capability: Scoped): Unit =
    channel.call(Rpc.Callback)(_.long(id).long(scopeOf(capability)))
    ()

  private def classifiedIn(d: Decoder): Classified[String] =
    if d.bool() then ClassifiedImpl.wrap(d.string())
    else ClassifiedImpl(Failure(RuntimeException("the classified computation failed")))

  private def options(d: Decoder): ExecOptions = ExecOptions(d.string(), d.long(), d.string(), d.stringMap())

  private def matches(e: Encoder, found: List[GrepMatch]): Unit =
    e.int(found.size)
    found.foreach(m => e.string(m.file).int(m.lineNumber).string(m.line))

  private def result(e: Encoder, r: ProcessResult): Unit = e.int(r.exitCode).string(r.stdout).string(r.stderr)

  private def pruneProcesses(): Unit =
    processes.values.removeIf(p => !p.scopesOpen || !p.isAlive)

  private def process(d: Decoder): ProcessImpl =
    val caller = ScopeId.fromLong(d.long())
    val id = d.int()
    Option(processes.get(id)) match
      case None =>
        throw IllegalStateException("no such process is visible here (see runningProcesses)")
      case Some(p) if !p.scopesOpen =>
        processes.remove(id, p)
        throw SecurityException("Access denied: the permission scope that started this process has closed")
      case Some(p) if host.policy.sealedScope(caller) || !host.policy.scopeVisibleFrom(caller, p.scope) =>
        throw SecurityException("Access denied: this process is not visible from the current scope")
      case Some(p) => p

  private def remember(p: Process): ProcessImpl = p match
    case impl: ProcessImpl =>
      pruneProcesses()
      processes.put(impl.id, impl)
      impl
    case other => throw IllegalStateException(s"unexpected process ${other.getClass.getName}")

  /** Run `op` with the command capability the evaluator named, through `withNetwork` when it
    * carries a network scope, so that the mode and the scope are checked as in-process. */
  private def withExec[T](d: Decoder)(op: Exec => T): T =
    val scope = d.long()
    val network = d.optionalLong()
    val env = d.stringMap()
    given Exec = ex(scope, None)
    host.withEnv(env):
      network match
        case None => op(summon[Exec])
        case Some(id) =>
          given Network = net(id)
          host.withNetwork(op(summon[Exec]))

  private def unwrapped[T](value: Classified[T]): T = ClassifiedImpl.unwrap(value).get

  def handle(method: String, payload: Array[Byte]): Array[Byte] =
    if !isActive() && activeMonitors.get() == 0 then
      throw SecurityException(s"Access denied: unexpected evaluator RPC '$method' while idle")
    val d = Decoder(payload)
    val r = Encoder()
    method match
      case Rpc.Show | Rpc.Texts | Rpc.Help | Rpc.SetTitle | Rpc.ViewImage | Rpc.ViewBytes |
          Rpc.ReadSkill | Rpc.SearchSkill | Rpc.CreateSkill | Rpc.CheckMonitor | Rpc.AddMonitor |
          Rpc.MonitorSend | Rpc.Monitors | Rpc.StopMonitor | Rpc.Ask | Rpc.SetTodos | Rpc.Todos |
          Rpc.MarkTodo | Rpc.SetTaskNotes | Rpc.TaskNotes | Rpc.Chat | Rpc.ClassifiedChat =>
        handleUser(method, d, r)
      case Rpc.RequestMemory | Rpc.MemoryScope | Rpc.MemoryExists | Rpc.IsMemoryClassified |
          Rpc.Recall | Rpc.RecallClassified | Rpc.ListMemories | Rpc.ListClassifiedMemories |
          Rpc.SearchMemory | Rpc.SearchClassifiedMemory | Rpc.Remember | Rpc.RememberClassified | Rpc.Forget =>
        handleMemory(method, d, r)
      case Rpc.RequestFiles | Rpc.Classified | Rpc.WriteClassified | Rpc.Read | Rpc.ReadLines |
          Rpc.ReadRange | Rpc.Cat | Rpc.ReadBytes | Rpc.Write | Rpc.WriteBytes | Rpc.Move | Rpc.Copy |
          Rpc.Sed | Rpc.ReplaceExact | Rpc.ReplaceLines | Rpc.InsertLines | Rpc.Append | Rpc.Exists |
          Rpc.IsDirectory | Rpc.Mkdir | Rpc.Delete | Rpc.Ls | Rpc.Walk | Rpc.Grep | Rpc.GrepRecursive |
          Rpc.Search | Rpc.Find =>
        handleFiles(method, d, r)
      case Rpc.WithEnv | Rpc.CheckWithNetwork | Rpc.RequestExec | Rpc.Exec | Rpc.ExecReadOnly |
          Rpc.ExecOutput | Rpc.Spawn | Rpc.RunningProcesses =>
        handleExec(method, d, r)
      case m if m.startsWith(Rpc.ProcessPrefix) =>
        handleProcess(method, d, r)
      case Rpc.RequestNetwork | Rpc.Http =>
        handleNetwork(method, d, r)
      case other => throw UnsupportedOperationException(s"unknown call $other")
    r.result

  private def handleUser(method: String, d: Decoder, r: Encoder): Unit = method match
    case Rpc.Show => host.output.print(d.string(), d.string())
    case Rpc.Texts => r.stringMap(host.texts)
    case Rpc.Help => r.string(host.help(d.string()))
    case Rpc.SetTitle => host.setTitle(d.string())
    case Rpc.ViewImage =>
      val scope = d.long()
      host.viewImage(d.string())(using fs(scope), summon[UserIO])
    case Rpc.ViewBytes => host.viewImage(d.bytes(), d.string())
    case Rpc.ReadSkill =>
      val found = host.readSkill(d.string())
      r.bool(found.isDefined)
      found.foreach(r.skill)
    case Rpc.SearchSkill =>
      val found = host.searchSkill(d.string())
      r.int(found.size)
      found.foreach(r.skill)
    case Rpc.CreateSkill =>
      val scope = d.long()
      given FileSystem = fs(scope)
      r.string(host.createSkill(d.skill(), d.string()))
    case Rpc.CheckMonitor =>
      host.validateMonitor(Schedule(d.long(), d.long(), d.int()))
    case Rpc.AddMonitor =>
      given IOCap = atc.lib.Runtime.rootIO
      val id = d.long()
      val task = new HostDispatch.RemoteMonitor:
        def run(send: String => Unit): Unit =
          activeMonitors.incrementAndGet()
          monitorSend.put(id, send)
          try channel.call(Rpc.Monitor)(_.long(id))
          finally
            monitorSend.remove(id)
            activeMonitors.decrementAndGet()
        def close(): Unit = if !channel.isClosed then channel.call(Rpc.ForgetMonitor)(_.long(id))
      r.int(host.addMonitor(d.string(), Schedule(d.long(), d.long(), d.int()))(() => task))
    case Rpc.MonitorSend => Option(monitorSend.get(d.long())).foreach(_(d.string()))
    case Rpc.Monitors =>
      val all = host.monitors
      r.int(all.size)
      all.foreach(m => r.int(m.id).string(m.name).int(m.runs).optionalString(m.lastError))
    case Rpc.StopMonitor => host.stopMonitor(d.int())
    case Rpc.Ask => r.optionalString(host.ask(d.string(), d.strings(), d.bool()))
    case Rpc.SetTodos =>
      host.setTodos(List.fill(d.count())(Todo(d.string(), d.enumValue(TodoStatus.values, "TodoStatus"))))
    case Rpc.Todos =>
      val items = host.todos
      r.int(items.size)
      items.foreach(t => r.string(t.text).int(t.status.ordinal))
    case Rpc.MarkTodo => host.markTodo(d.string(), d.enumValue(TodoStatus.values, "TodoStatus"))
    case Rpc.SetTaskNotes => host.setTaskNotes(TaskNotes(d.string(), d.strings(), d.strings(), d.strings()))
    case Rpc.TaskNotes =>
      val notes = host.taskNotes
      r.string(notes.goal).strings(notes.constraints).strings(notes.completed).strings(notes.remaining)
    case Rpc.Chat => r.string(host.chat(d.string()))
    case Rpc.ClassifiedChat => r.string(host.classifiedChat(d.string()))

  private def handleMemory(method: String, d: Decoder, r: Encoder): Unit = method match
    case Rpc.RequestMemory =>
      val mem = memory(d)
      given Memory = mem
      val (ns, access, reason, id) = (d.string(), d.enumValue(Access.values, "Access"), d.string(), d.long())
      host.requestMemory(ns, access, reason)((m: Memory) ?=> callback(id, m.asInstanceOf[Scoped]))
    case Rpc.MemoryScope => host.policy.requireScopeOpen(ScopeId.fromLong(d.long()))
    case _ =>
      val mem = memory(d)
      given Memory = mem
      method match
        case Rpc.MemoryExists => r.bool(host.memoryExists(d.string()))
        case Rpc.IsMemoryClassified => r.bool(host.isMemoryClassified(d.string()))
        case Rpc.Recall =>
          val found = host.recall(d.string())
          r.bool(found.isDefined)
          found.foreach(r.record)
        case Rpc.RecallClassified =>
          val found = unwrapped(host.recallClassified(d.string()))
          r.bool(found.isDefined)
          found.foreach(r.record)
        case Rpc.ListMemories =>
          val found = host.listMemories(d.string())
          r.int(found.size)
          found.foreach(r.meta)
        case Rpc.ListClassifiedMemories =>
          val found = unwrapped(host.listClassifiedMemories(d.string()))
          r.int(found.size)
          found.foreach(r.meta)
        case Rpc.SearchMemory =>
          val (query, prefix) = (d.string(), d.string())
          val found = host.searchMemory(query, prefix)
          r.int(found.size)
          found.foreach(r.record)
        case Rpc.SearchClassifiedMemory =>
          val (query, prefix) = (d.string(), d.string())
          val found = unwrapped(host.searchClassifiedMemory(query, prefix))
          r.int(found.size)
          found.foreach(r.record)
        case Rpc.Remember => host.remember(d.string(), d.string(), d.options())
        case Rpc.RememberClassified =>
          val (key, opts) = (d.string(), d.options())
          host.rememberClassified(key, classifiedIn(d), opts)
        case Rpc.Forget => r.bool(host.forget(d.string()))

  private def handleFiles(method: String, d: Decoder, r: Encoder): Unit = method match
    case Rpc.RequestFiles =>
      val (scope, path, access, reason, id) =
        (d.long(), d.string(), d.enumValue(Access.values, "Access"), d.string(), d.long())
      host.requestFiles(path, access, reason)(using summon[UserIO], fs(scope))((f: FileSystem) ?=>
        callback(id, f.asInstanceOf[Scoped])
      )
    case Rpc.Classified =>
      val (fsScope, exScope, env, id) = (d.long(), d.long(), d.stringMap(), d.long())
      host.classified(using fs(fsScope), ex(exScope, None, env))((_: Sealed, f: FileSystem, _: Exec) ?=>
        callback(id, f.asInstanceOf[Scoped])
      )
    case Rpc.WriteClassified =>
      val (s, path) = (d.long(), d.string())
      host.writeClassified(path, classifiedIn(d))(using fs(s))
    case Rpc.Read =>
      val s = d.long()
      r.string(host.read(d.string())(using fs(s)))
    case Rpc.ReadLines =>
      val s = d.long()
      r.strings(host.readLines(d.string())(using fs(s)))
    case Rpc.ReadRange =>
      val s = d.long()
      r.string(host.readRange(d.string(), d.int(), d.int())(using fs(s)))
    case Rpc.Cat =>
      val (s, path) = (d.long(), d.string())
      if d.bool() then host.cat(path, d.int(), d.int())(using fs(s)) else host.cat(path)(using fs(s))
    case Rpc.ReadBytes =>
      val s = d.long()
      r.bytes(host.readBytes(d.string())(using fs(s)))
    case Rpc.Write =>
      val s = d.long()
      host.write(d.string(), d.string())(using fs(s))
    case Rpc.WriteBytes =>
      val s = d.long()
      host.writeBytes(d.string(), d.bytes())(using fs(s))
    case Rpc.Move =>
      val s = d.long()
      host.move(d.string(), d.string())(using fs(s))
    case Rpc.Copy =>
      val s = d.long()
      host.copy(d.string(), d.string())(using fs(s))
    case Rpc.Sed =>
      val s = d.long()
      r.int(host.sed(d.string(), d.string(), d.string())(using fs(s)))
    case Rpc.ReplaceExact =>
      val s = d.long()
      host.replaceExact(d.string(), d.string(), d.string())(using fs(s))
    case Rpc.ReplaceLines =>
      val s = d.long()
      r.string(host.replaceLines(d.string(), d.int(), d.int(), d.string())(using fs(s)))
    case Rpc.InsertLines =>
      val s = d.long()
      host.insertLines(d.string(), d.int(), d.string())(using fs(s))
    case Rpc.Append =>
      val s = d.long()
      host.append(d.string(), d.string())(using fs(s))
    case Rpc.Exists =>
      val s = d.long()
      r.bool(host.exists(d.string())(using fs(s)))
    case Rpc.IsDirectory =>
      val s = d.long()
      r.bool(host.isDirectory(d.string())(using fs(s)))
    case Rpc.Mkdir =>
      val s = d.long()
      host.mkdir(d.string())(using fs(s))
    case Rpc.Delete =>
      val s = d.long()
      host.delete(d.string())(using fs(s))
    case Rpc.Ls =>
      val s = d.long()
      r.strings(host.ls(d.string())(using fs(s)))
    case Rpc.Walk =>
      val s = d.long()
      r.strings(host.walk(d.string())(using fs(s)))
    case Rpc.Grep =>
      val s = d.long()
      matches(r, host.grep(d.string(), d.string())(using fs(s)))
    case Rpc.GrepRecursive =>
      val (s, dir, pattern) = (d.long(), d.string(), d.string())
      given FileSystem = fs(s)
      matches(r, d.optionalString().fold(host.grepRecursive(dir, pattern))(host.grepRecursive(dir, pattern, _)))
    case Rpc.Search =>
      val (s, dir, pattern, glob) = (d.long(), d.string(), d.string(), d.string())
      val found =
        host.search(dir, pattern, glob, SearchOptions(d.int(), d.int(), d.int(), d.int(), d.int()))(using fs(s))
      matches(r, found.matches)
      r.int(found.filesScanned).bool(found.limited)
    case Rpc.Find =>
      val s = d.long()
      r.strings(host.find(d.string(), d.string())(using fs(s)))

  private def handleExec(method: String, d: Decoder, r: Encoder): Unit = method match
    case Rpc.WithEnv =>
      withExec(d): parent =>
        host.withEnv(d.stringMap())(using parent)((e: Exec) ?=> r.stringMap(e.asInstanceOf[ExecImpl].env))
    case Rpc.CheckWithNetwork =>
      val (exScope, netScope) = (d.long(), d.long())
      host.withNetwork(())(using ex(exScope, None), net(netScope))
    case Rpc.RequestExec =>
      withExec(d): parent =>
        given Exec = parent
        val (commands, reason) = (d.strings(), d.string())
        val env = Option.when(d.bool())(d.stringMap())
        val id = d.long()
        env match
          case Some(vars) =>
            host.requestExec(commands, reason, vars)((e: Exec) ?=> callback(id, e.asInstanceOf[Scoped]))
          case None => host.requestExec(commands, reason)((e: Exec) ?=> callback(id, e.asInstanceOf[Scoped]))
    case Rpc.Exec =>
      withExec(d): e =>
        val (s, command, args, opts) = (d.long(), d.string(), d.strings(), options(d))
        result(r, host.exec(command, args, opts)(using e, fs(s)))
    case Rpc.ExecReadOnly =>
      withExec(d): e =>
        val (s, command, args, opts) = (d.long(), d.string(), d.strings(), options(d))
        result(r, host.execReadOnly(command, args, opts)(using e, fs(s)))
    case Rpc.ExecOutput =>
      withExec(d): e =>
        val (s, command, args, opts) = (d.long(), d.string(), d.strings(), options(d))
        r.string(host.execOutput(command, args, opts)(using e, fs(s)))
    case Rpc.Spawn =>
      withExec(d): e =>
        val (s, command, opts) = (d.long(), d.string(), options(d))
        val started = remember(host.spawn(command, opts)(using e, fs(s)))
        r.int(started.id).string(started.commandLine)
    case Rpc.RunningProcesses =>
      pruneProcesses()
      val running = host.runningProcesses(using ex(d.long(), None)).map(remember)
      r.int(running.size)
      running.foreach(p => r.int(p.id).string(p.commandLine))

  private def handleProcess(method: String, d: Decoder, r: Encoder): Unit = method match
    case Rpc.ProcessIsAlive => r.bool(process(d).isAlive)
    case Rpc.ProcessExitCode => r.optionalLong(process(d).exitCode.map(_.toLong))
    case Rpc.ProcessSend =>
      val p = process(d)
      p.send(d.string())
    case Rpc.ProcessSendLine =>
      val p = process(d)
      p.sendLine(d.string())
    case Rpc.ProcessCloseStdin => process(d).closeStdin()
    case Rpc.ProcessRead => r.string(process(d).read())
    case Rpc.ProcessReadErr => r.string(process(d).readErr())
    case Rpc.ProcessReadUntil =>
      val p = process(d)
      r.string(p.readUntil(d.string(), d.long()))
    case Rpc.ProcessWaitFor =>
      val p = process(d)
      p.waitFor(d.long()) match
        case Some(done) => result(r.bool(true), done)
        case None => r.bool(false)
    case Rpc.ProcessKill => process(d).kill()
    case other => throw UnsupportedOperationException(s"unknown call $other")

  private def handleNetwork(method: String, d: Decoder, r: Encoder): Unit = method match
    case Rpc.RequestNetwork =>
      val (scope, hosts, reason, id) = (d.long(), d.strings(), d.string(), d.long())
      host.requestNetwork(hosts, reason)((n: Network) ?=> callback(id, n.asInstanceOf[Scoped]))(using
        summon[UserIO],
        net(scope),
      )
    case Rpc.Http =>
      val (scope, form, methodName, url) = (d.long(), d.string(), d.string(), d.string())
      val (body, contentType, headers) = (d.optionalString(), d.optionalString(), d.stringMap())
      given Network = net(scope)
      form match
        case "get" => r.string(host.httpGet(url, headers))
        case "post" =>
          val text = body.getOrElse("")
          r.string(host.httpPost(url, text, contentType.getOrElse("application/json"), headers))
        case "request" =>
          val response = host.httpRequest(methodName, url, body.getOrElse(""), headers)
          r.int(response.status).string(response.body)
        case _ => throw IllegalArgumentException(s"unknown request form $form")

private[atc] object HostDispatch:
  trait RemoteMonitor extends Monitor, AutoCloseable
