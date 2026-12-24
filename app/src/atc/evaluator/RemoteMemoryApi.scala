package atc.evaluator

import atc.host.ClassifiedImpl
import atc.lib.*
import atc.perms.MemoryKey

/** Memory handles retain their originating scope. All reads and writes go back through HostMemory. */
private[evaluator] final class RemoteMemory(val scope: Long, host: RemoteHost) extends Memory:
  def entry(rawKey: String): MemoryEntry = new MemoryEntry:
    private given origin: Memory = RemoteMemory.this
    val key = MemoryKey.normalizeKey(rawKey)
    def exists: Boolean = host.memoryExists(key)
    def isClassified: Boolean = host.isMemoryClassified(key)
    def read(): Option[MemoryRecord] = host.recall(key)
    def readClassified(): Classified[Option[MemoryRecord]] = host.recallClassified(key)
    def write(content: String)(using caller: Memory): Unit = write(content, MemoryOptions())(using caller)
    def write(content: String, options: MemoryOptions)(using caller: Memory): Unit =
      host.checkMemoryScope(caller)
      host.remember(key, content, options)(using origin)
    def writeClassified(content: Classified[String])(using caller: Memory): Unit =
      writeClassified(content, MemoryOptions())(using caller)
    def writeClassified(content: Classified[String], options: MemoryOptions)(using caller: Memory): Unit =
      host.checkMemoryScope(caller)
      host.rememberClassified(key, content, options)(using origin)
    def delete()(using caller: Memory): Boolean =
      host.checkMemoryScope(caller)
      host.forget(key)(using origin)

private[evaluator] trait RemoteMemoryApi:
  self: RemoteHost =>
  def memory(using IOCap): Memory = RemoteMemory(0, this)
  def readOnlyMemory(using IOCap): Memory = RemoteMemory(0, this)
  private def scope(mem: Memory): Long = mem match
    case remote: RemoteMemory => remote.scope
    case other => throw SecurityException(s"Unknown capability implementation: ${other.getClass.getName}")
  private def request(method: String)(args: Encoder => Unit)(using mem: Memory): Decoder =
    channel.call(method)(e => args(e.long(scope(mem))))
  private[evaluator] def checkMemoryScope(mem: Memory): Unit = request(Rpc.MemoryScope)(_ => ())(using mem)
  def requestMemory[T, C <: caps.CapSet](namespace: String)(using UserIO, Memory)(op: Memory ?=> T): T =
    requestMemory(namespace, Access.Read, "")(op)

  def requestMemory[T, C <: caps.CapSet](namespace: String, access: Access)(using
    UserIO,
    Memory,
  )(
    op: Memory ?=> T
  ): T =
    requestMemory(namespace, access, "")(op)

  def requestMemory[T, C <: caps.CapSet](namespace: String, reason: String)(using
    UserIO,
    Memory,
  )(
    op: Memory ?=> T
  ): T =
    requestMemory(namespace, Access.Read, reason)(op)

  def requestMemory[T, C <: caps.CapSet](namespace: String, access: Access, reason: String)(using
    user: UserIO,
    parent: Memory,
  )(op: Memory ?=> T): T =
    withCallback(Rpc.RequestMemory)(_.long(scope(parent)).string(namespace).int(access.ordinal).string(reason)): id =>
      op(using RemoteMemory(id, this))

  def memoryEntry(key: String)(using mem: Memory): MemoryEntry = mem.entry(key)
  def memoryExists(key: String)(using Memory): Boolean = request(Rpc.MemoryExists)(_.string(key)).bool()
  def isMemoryClassified(key: String)(using Memory): Boolean = request(Rpc.IsMemoryClassified)(_.string(key)).bool()
  def recall(key: String)(using Memory): Option[MemoryRecord] =
    val d = request(Rpc.Recall)(_.string(key))
    Option.when(d.bool())(d.record())
  def listMemories()(using Memory): List[MemoryMeta] = listMemories("")
  def listMemories(prefix: String)(using Memory): List[MemoryMeta] =
    val d = request(Rpc.ListMemories)(_.string(prefix))
    List.fill(d.count())(d.meta())
  def searchMemory(query: String)(using Memory): List[MemoryRecord] = searchMemory(query, "")
  def searchMemory(query: String, prefix: String)(using Memory): List[MemoryRecord] =
    val d = request(Rpc.SearchMemory)(_.string(query).string(prefix))
    List.fill(d.count())(d.record())
  private def secret[A](body: => A): Classified[A] = ClassifiedImpl(ClassifiedImpl.attempt(body))
  def recallClassified(key: String)(using Memory): Classified[Option[MemoryRecord]] = secret:
    val d = request(Rpc.RecallClassified)(_.string(key))
    Option.when(d.bool())(d.record())
  def listClassifiedMemories()(using Memory): Classified[List[MemoryMeta]] = listClassifiedMemories("")
  def listClassifiedMemories(prefix: String)(using Memory): Classified[List[MemoryMeta]] = secret:
    val d = request(Rpc.ListClassifiedMemories)(_.string(prefix))
    List.fill(d.count())(d.meta())
  def searchClassifiedMemory(query: String)(using Memory): Classified[List[MemoryRecord]] =
    searchClassifiedMemory(query, "")
  def searchClassifiedMemory(query: String, prefix: String)(using Memory): Classified[List[MemoryRecord]] = secret:
    val d = request(Rpc.SearchClassifiedMemory)(_.string(query).string(prefix))
    List.fill(d.count())(d.record())
  def searchClassifiedMemory(query: Classified[String])(using Memory): Classified[List[MemoryRecord]] =
    searchClassifiedMemory(query, "")
  def searchClassifiedMemory(query: Classified[String], prefix: String)(using Memory): Classified[List[MemoryRecord]] =
    secret(ClassifiedImpl.unwrap(searchClassifiedMemory(ClassifiedImpl.unwrap(query).get, prefix)).get)
  def remember(key: String, content: String)(using Memory): Unit = remember(key, content, MemoryOptions())
  def remember(key: String, content: String, options: MemoryOptions)(using Memory): Unit =
    request(Rpc.Remember)(_.string(key).string(content).options(options))
  def rememberClassified(key: String, content: Classified[String])(using Memory): Unit =
    rememberClassified(key, content, MemoryOptions())
  def rememberClassified(key: String, content: Classified[String], options: MemoryOptions)(using Memory): Unit =
    request(Rpc.RememberClassified)(e => encodeClassified(e.string(key).options(options), content))
  def forget(key: String)(using Memory): Boolean = request(Rpc.Forget)(_.string(key)).bool()
