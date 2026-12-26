package atc.client

import atc.protocol.*

import java.io.{InputStream, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{CompletableFuture, LinkedBlockingQueue, TimeUnit}
import scala.reflect.ClassTag

/** A server whose events the test writes, and whose messages it reads. It answers the
  * request after the start (`get_state`) by itself. */
final class FakeServer extends AgentProcess:
  private val sent = LinkedBlockingQueue[Array[Byte]]()
  private val received = LinkedBlockingQueue[ClientMessage]()
  private val ended = CompletableFuture[Int]()
  @volatile var destroyed = false

  val events: InputStream = new InputStream:
    private var line = Array.emptyByteArray
    private var at = 0
    private var over = false
    override def read(): Int =
      val one = new Array[Byte](1)
      if read(one, 0, 1) < 0 then -1 else one(0) & 0xff
    override def read(into: Array[Byte], from: Int, length: Int): Int =
      if length == 0 then 0
      else
        if !over && at == line.length then
          line = sent.take()
          at = 0
          over = line.isEmpty
        if over then -1
        else
          val n = length.min(line.length - at)
          System.arraycopy(line, at, into, from, n)
          at += n
          n

  val messages: OutputStream = new OutputStream:
    private val line = java.io.ByteArrayOutputStream()
    override def write(byte: Int): Unit =
      if byte != '\n' then line.write(byte)
      else
        received.put(Wire.read[ClientMessage](String(line.toByteArray, UTF_8)))
        line.reset()

  def emit(events: ServerEvent*): Unit =
    events.foreach(event => sent.put((ujson.write(Wire.encode(event)) + "\n").getBytes(UTF_8)))

  /** The next message of type `M`; others before it are dropped. */
  def next[M <: ClientMessage](using M: ClassTag[M], loc: munit.Location): M =
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10)
    var found = Option.empty[M]
    while found.isEmpty do
      val left = deadline - System.nanoTime()
      Option(received.poll(left.max(0), TimeUnit.NANOSECONDS)) match
        case None => munit.Assertions.fail(s"the client sent no ${M.runtimeClass.getSimpleName}")
        case Some(message) => found = M.unapply(message)
    found.get

  /** The messages received so far and not read yet. */
  def pending: List[ClientMessage] =
    Iterator.continually(Option(received.poll())).takeWhile(_.isDefined).flatten.toList

  /** Greet the client, as a server that is up does. */
  def begin(state: ServerEvent.State = FakeServer.state)(using munit.Location): Unit =
    emit(ServerEvent.Ready(1, "1.2.3", "/work/project", state, Nil, Nil, ImageLimits(2, 1000, 2000)))
    next[ClientMessage.GetState].requestId.foreach(id => emit(ServerEvent.RequestDone(id)))

  def finish(code: Int = 0): Unit =
    ended.complete(code)
    sent.put(Array.emptyByteArray)
  def exitCode(): Int = ended.get(10, TimeUnit.SECONDS)
  def destroy(): Unit =
    destroyed = true
    finish(143)
  override def lastWords: String = "java.lang.OutOfMemoryError"

object FakeServer:
  val state: ServerEvent.State = ServerEvent.State(
    revision = 1,
    mode = "full",
    modeDescription = "files, commands and network",
    model = ActiveModelInfo("echo/echo", "echo", "echo/echo — echo", "echo", webSearch = false, "default", Nil),
    classifiedModel = None,
    models = Nil,
    classifiedModels = Nil,
    providers = Nil,
    providerPresets = Nil,
    globalConfigExists = true,
    context = ContextInfo(1000),
    usage = Usage.Session(0, 0, 0, 0, Nil),
    todos = Nil,
    task = TaskInfo("", Nil, Nil, Nil),
    sessionGrants = Nil,
    processes = ProcessesInfo(0, Nil, Nil, ""),
    monitors = MonitorsInfo(0, Nil, Nil, "", held = false, 0),
    queuedInputs = 0,
    settings = Map("notifications" -> "off"),
    sandboxConfig = SandboxInfo(safeMode = true, respectGitignore = true, 100, None),
    configLayers = Nil,
    skills = Nil,
    commands = Nil,
    conventions = Nil,
    cwdReadable = true,
    projectConfigExists = true,
    hasAutoSave = false,
    busy = false,
    title = "",
    approveAll = false,
    policySummary = "",
    policy = PolicyInfo(Nil, Nil, Nil, Nil, Nil, Nil, Nil, Nil, Nil, 0),
  )
