package atc.evaluator

import atc.Threads
import atc.concurrent.Locks.withLock
import atc.lib.{MemoryKind, MemoryMeta, MemoryOptions, MemoryRecord, Skill}

import java.io.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}
import java.util.concurrent.{
  ArrayBlockingQueue,
  ConcurrentHashMap,
  RejectedExecutionException,
  SynchronousQueue,
  ThreadPoolExecutor,
  TimeUnit,
}
import java.util.concurrent.locks.ReentrantLock
import scala.annotation.nowarn
import scala.util.control.NonFatal

/** One message: a call, its return or error, or a cancellation of a conversation. */
private[atc] final class Frame(
  val kind: Byte,
  val id: Long,
  val conversation: Long,
  val method: String,
  val payload: Array[Byte],
)

private[atc] object Frame:
  final val Call: Byte = 1
  final val Return: Byte = 2
  final val Error: Byte = 3
  final val Cancel: Byte = 4
  /** Never sent: wakes the waiters when the channel closes. */
  final val Closed: Byte = 99

/** A failure the peer reported, recreated here as a plain exception of a known class. */
private[atc] final class RemoteFailure(val className: String, message: String) extends RuntimeException(message)

/** Raised when a peer sends a syntactically malformed RPC payload; closes the untrusted channel. */
private[atc] final class ProtocolException(message: String) extends IOException(message)

/** A symmetric call channel over two byte streams: the evaluator process's stdin and stdout.
  *
  * A frame is `int length | byte kind | long id | long conversation | short method length |
  * method | payload`. A conversation is one logical call stack spanning both processes: a
  * thread that calls out waits for its reply and meanwhile serves the calls the peer makes
  * on the same conversation, so a callback runs on the thread that is blocked in the outer
  * call (the thread that interruption and the REPL's stop flag reach), and a call made from
  * inside the callback goes back to the peer thread blocked in its own call. A call on a new
  * conversation, from a new thread of the peer, runs on a pool thread that adopts it.
  *
  * The host treats everything the evaluator sends as untrusted: a frame or payload that is
  * too large, malformed, or overflows bounded mailbox queues closes the channel, and whoever
  * owns the process ends it. */
private[atc] final class Channel(
  name: String,
  in: InputStream,
  out: OutputStream,
  conversationTag: Long,
  stackBytes: Long = 0L,
  closeOnProtocolError: Boolean = false,
):
  /** Runs an incoming call and returns its encoded result. */
  @volatile var handler: (String, Array[Byte]) => Array[Byte] =
    (method, _) => throw UnsupportedOperationException(s"$name: no handler for $method")
  @volatile var onCancel: Long => Unit = _ => ()
  @volatile var onClose: () => Unit = () => ()

  private val input = DataInputStream(BufferedInputStream(in, 1 << 16))
  private val output = DataOutputStream(BufferedOutputStream(out, 1 << 16))
  private val lock = ReentrantLock()
  private val ids = AtomicLong()
  private val conversations = AtomicLong()
  private val queuedBytes = AtomicLong()
  private val mailboxes = ConcurrentHashMap[java.lang.Long, ArrayBlockingQueue[Frame]]()
  private val bound = ThreadLocal[java.lang.Long]()
  /** The thread serving a nested call of each conversation, which a cancellation interrupts. */
  private val nested = ConcurrentHashMap[java.lang.Long, Thread]()
  /** Conversations whose nested call was targeted by a cancel, so only that interrupt is cleared. */
  private val nestedCancelled = ConcurrentHashMap.newKeySet[java.lang.Long]().nn
  /** The pool thread serving a conversation the peer started, which a cancellation interrupts. */
  private val serving = ConcurrentHashMap[java.lang.Long, Thread]()
  @volatile private var closed = false

  private val threadCount = AtomicInteger()
  private val pool = ThreadPoolExecutor(
    0,
    Channel.MaxServing,
    60L,
    TimeUnit.SECONDS,
    SynchronousQueue[Runnable](),
    runnable =>
      val threadName = s"$name-serve-${threadCount.incrementAndGet()}"
      val thread =
        if stackBytes > 0 then Thread(null, runnable, threadName, stackBytes)
        else Thread(runnable, threadName)
      thread.setDaemon(true)
      thread,
  )

  def isClosed: Boolean = closed

  def start(): this.type =
    val reader = Thread(() => readLoop(), s"$name-reader")
    reader.setDaemon(true)
    reader.start()
    this

  def close(): Unit =
    closed = true
    try in.close()
    catch case NonFatal(_) => ()
    try out.close()
    catch case NonFatal(_) => ()

  /** The conversation currently bound to this thread, if any. */
  def currentConversation: Option[Long] = Option(bound.get()).map(_.longValue)

  /** Run `body` bound to `conv`, restoring any prior conversation binding afterward. */
  def withConversation[T](conv: Long)(body: => T): T =
    val previous = bound.get()
    bound.set(conv)
    try body
    finally
      if previous != null then bound.set(previous)
      else bound.remove()

  /** Allocate a fresh, never-reused conversation id belonging to this side. */
  def newConversation(): Long = (conversations.incrementAndGet() << 1) | conversationTag

  /** Whether `conversation` currently has an active mailbox on this channel. */
  def hasConversation(conversation: Long): Boolean = mailboxes.containsKey(conversation)

  /** The conversation of the calling thread: allocated on first use and kept. */
  def conversation: Long =
    val existing = bound.get()
    if existing != null then existing.longValue
    else
      val created = newConversation()
      bound.set(created)
      created

  /** Interrupt local threads serving `conversation` immediately, then ask the peer to stop it. */
  def cancel(conversation: Long): Unit =
    Option(nested.get(conversation)).foreach: t =>
      nestedCancelled.add(conversation)
      t.interrupt()
    Option(serving.get(conversation)).foreach(_.interrupt())
    if !closed then send(Frame(Frame.Cancel, 0, conversation, "", Array.emptyByteArray))

  /** Call `method` on the peer and return its encoded result, serving the peer's calls of the
    * same conversation meanwhile. */
  def call(method: String, payload: Array[Byte]): Array[Byte] =
    if closed then throw IOException(s"$name: the channel is closed")
    val conversation = this.conversation
    var mailbox = mailboxes.get(conversation)
    val owned = mailbox == null
    if owned then
      mailbox = ArrayBlockingQueue(Channel.MaxMailboxFrames)
      mailboxes.put(conversation, mailbox)
    val id = ids.incrementAndGet()
    try
      // The reader may have closed between the first check and mailbox registration.
      if closed then throw IOException(s"$name: the channel is closed")
      send(Frame(Frame.Call, id, conversation, method, payload))
      var result: Array[Byte] | Null = null
      while result == null do
        val frame =
          try mailbox.take().nn
          catch
            case e: InterruptedException =>
              // This thread gives up on the call: the peer need not finish it.
              if !closed then
                Threads.startVirtual(s"$name-cancel"): () =>
                  try send(Frame(Frame.Cancel, 0, conversation, "", Array.emptyByteArray))
                  catch case NonFatal(_) => ()
              throw e
        if frame.kind != Frame.Closed then queuedBytes.addAndGet(-frame.payload.length.toLong)
        frame.kind match
          case Frame.Return if frame.id == id => result = frame.payload
          case Frame.Error if frame.id == id =>
            val decoded =
              try Channel.decodeError(frame.payload)
              catch
                case e: ProtocolException =>
                  if closeOnProtocolError then close()
                  throw e
            throw decoded
          case Frame.Call =>
            val prev = nested.put(conversation, Thread.currentThread())
            try serve(frame, topLevel = false)
            finally
              if prev != null then nested.put(conversation, prev)
              else nested.remove(conversation)
              if nestedCancelled.remove(conversation) then Thread.interrupted()
          case Frame.Closed => throw IOException(s"$name: the channel closed during $method")
          case _ => () // a late reply to a call this thread gave up on
      result
    finally
      if owned then
        val removed = mailboxes.remove(conversation)
        if removed != null then
          var drained = removed.poll()
          while drained != null do
            if drained.kind != Frame.Closed then queuedBytes.addAndGet(-drained.payload.length.toLong)
            drained = removed.poll()

  def call(method: String)(args: Encoder => Unit): Decoder =
    val encoder = Encoder()
    args(encoder)
    Decoder(call(method, encoder.result))

  private def send(frame: Frame): Unit = lock.withLock:
    val method = frame.method.getBytes(UTF_8)
    if method.length > 0xffff then
      throw IllegalArgumentException(s"method name too long (${method.length} bytes)")
    val length = Channel.HeaderBytes + method.length.toLong + frame.payload.length
    if length > Channel.MaxFrameBytes then
      val what = if frame.method.isEmpty then "a message" else s"the call ${frame.method}"
      throw IllegalArgumentException(
        s"$what is $length bytes, more than the channel carries (${Channel.MaxFrameBytes >> 20} MiB)"
      )
    output.writeInt(length.toInt)
    output.writeByte(frame.kind)
    output.writeLong(frame.id)
    output.writeLong(frame.conversation)
    output.writeShort(method.length)
    output.write(method)
    output.write(frame.payload)
    output.flush()

  private def readFrame(): Frame | Null =
    val length =
      try input.readInt()
      catch case _: EOFException => return null
    if length < Channel.HeaderBytes || length > Channel.MaxFrameBytes then
      throw IOException(s"$name: bad frame length $length")
    val kind = input.readByte()
    val id = input.readLong()
    val conversation = input.readLong()
    val methodLength = input.readUnsignedShort()
    if methodLength > length - Channel.HeaderBytes then throw IOException(s"$name: bad method length")
    val method = new Array[Byte](methodLength)
    input.readFully(method)
    val payload = new Array[Byte](length - Channel.HeaderBytes - methodLength)
    input.readFully(payload)
    Frame(kind, id, conversation, String(method, UTF_8), payload)

  private def enqueue(mailbox: ArrayBlockingQueue[Frame], frame: Frame): Unit =
    val bytes = frame.payload.length.toLong
    val total = queuedBytes.addAndGet(bytes)
    if total > Channel.MaxQueuedBytes || !mailbox.offer(frame) then
      queuedBytes.addAndGet(-bytes)
      throw IOException(s"$name: mailbox queue limit exceeded")

  private def readLoop(): Unit =
    try
      var frame = readFrame()
      while frame != null do
        dispatch(frame)
        frame = readFrame()
    catch case NonFatal(_) => ()
    finally
      closed = true
      mailboxes.values.forEach: box =>
        // Make room if the bounded mailbox is full so a waiting thread always wakes up.
        if !box.offer(Frame(Frame.Closed, 0, 0, "", Array.emptyByteArray)) then
          box.clear()
          box.offer(Frame(Frame.Closed, 0, 0, "", Array.emptyByteArray))
      pool.shutdownNow()
      onClose()

  private def dispatch(frame: Frame): Unit = frame.kind match
    case Frame.Return | Frame.Error =>
      Option(mailboxes.get(frame.conversation)).foreach(enqueue(_, frame)) // else the caller gave up
    case Frame.Call =>
      Option(mailboxes.get(frame.conversation)) match
        case Some(mailbox) => enqueue(mailbox, frame) // a thread of the conversation waits and serves it
        case None if (frame.conversation & 1) == conversationTag =>
          // One of this side's conversations that nobody waits in any more: a late callback.
          refuse(frame, "the call it belongs to has ended")
        case None =>
          mailboxes.put(frame.conversation, ArrayBlockingQueue(Channel.MaxMailboxFrames)) // before the pool thread runs
          try
            pool.execute: () =>
              bound.set(frame.conversation)
              serving.put(frame.conversation, Thread.currentThread())
              try serve(frame, topLevel = true)
              finally
                serving.remove(frame.conversation)
                bound.remove()
                Thread.interrupted() // a cancellation that came late must not reach the next call
          catch
            case _: RejectedExecutionException =>
              mailboxes.remove(frame.conversation)
              refuse(frame, s"more than ${Channel.MaxServing} calls are running at once")
    case Frame.Cancel =>
      Option(nested.get(frame.conversation)).foreach: t =>
        nestedCancelled.add(frame.conversation)
        t.interrupt()
      Option(serving.get(frame.conversation)).foreach(_.interrupt())
      onCancel(frame.conversation)
    case other => throw IOException(s"$name: unknown frame kind $other")

  /** Answer `frame` with an error asynchronously so the reader thread never deadlocks on a full pipe. */
  private def refuse(frame: Frame, why: String): Unit =
    Threads.startVirtual(s"$name-refuse"): () =>
      if !closed then
        try send(Frame(Frame.Error, frame.id, frame.conversation, "", Channel.encodeError(IllegalStateException(why))))
        catch case NonFatal(_) => ()

  /** Run a call and reply. A top-level server releases its mailbox first: once the reply is
    * sent, the peer may start a new top-level call on the same conversation. */
  private def serve(frame: Frame, topLevel: Boolean): Unit =
    var fatal: Throwable | Null = null
    val reply =
      try
        val result = handler(frame.method, frame.payload)
        if result.length > Channel.MaxFrameBytes - Channel.HeaderBytes then
          throw IllegalStateException(
            s"the result of ${frame.method} is ${result.length} bytes, more than the channel carries (${Channel.MaxFrameBytes >>
                20} MiB)"
          )
        Frame(Frame.Return, frame.id, frame.conversation, "", result)
      catch
        case e: ProtocolException if closeOnProtocolError =>
          close()
          return
        case e: Throwable =>
          if !NonFatal(e) && !e.isInstanceOf[InterruptedException] then fatal = e
          Frame(Frame.Error, frame.id, frame.conversation, "", Channel.encodeError(e))
    if topLevel then
      val removed = mailboxes.remove(frame.conversation)
      if removed != null then
        var drained = removed.poll()
        while drained != null do
          if drained.kind != Frame.Closed then queuedBytes.addAndGet(-drained.payload.length.toLong)
          drained = removed.poll()
    if !closed then
      try send(reply)
      catch case NonFatal(_) => ()
    if fatal != null then throw fatal.nn

private[atc] object Channel:
  /** kind, id, conversation and method length. */
  val HeaderBytes: Int = 1 + 8 + 8 + 2
  /** The largest frame either side accepts: file contents and command output travel in frames. */
  val MaxFrameBytes: Int = 64 * 1024 * 1024
  /** Maximum frames queued per conversation mailbox to prevent memory exhaustion. */
  val MaxMailboxFrames: Int = 256
  /** Maximum aggregate payload bytes buffered across all mailboxes on one channel. */
  val MaxQueuedBytes: Long = 128L * 1024 * 1024
  /** Maximum characters encoded in a remote error message so `encodeError` never exceeds [[MaxFrameBytes]]. */
  private val MaxErrorMessageChars: Int = 65_536
  /** The most calls the peer may have running here at once: the agent's thread, the REPL's and
    * `parallel`'s tasks need far fewer. */
  val MaxServing: Int = 64
  /** What the evaluator writes first on its stdout, so the host knows the channel begins there. */
  val Greeting: Array[Byte] = "ATC-EVALUATOR-1\n".getBytes(UTF_8)

  def encodeError(e: Throwable): Array[Byte] =
    val className =
      try e.getClass.getName.nn
      catch case NonFatal(_) => "java.lang.RuntimeException"
    val rawMessage =
      try Option(e.getMessage).getOrElse(e.toString)
      catch case NonFatal(_) => className
    val bounded =
      if rawMessage.length <= MaxErrorMessageChars then rawMessage
      else rawMessage.take(MaxErrorMessageChars) + "... [truncated]"
    Encoder().string(className).string(bounded).bool(e.isInstanceOf[IOException]).result

  /** The peer's failure as an exception of the same class where that class is a plain,
    * well-known one; anything else becomes a [[RemoteFailure]] carrying the message. */
  @nowarn("cat=deprecation")
  def decodeError(bytes: Array[Byte]): Throwable =
    val decoder = Decoder(bytes)
    val className = decoder.string()
    val message = decoder.string()
    val isIo = if decoder.remaining > 0 then decoder.bool() else false
    className match
      case "java.lang.SecurityException" => SecurityException(message)
      case "java.lang.IllegalArgumentException" => IllegalArgumentException(message)
      case "java.lang.IllegalStateException" => IllegalStateException(message)
      case "java.lang.UnsupportedOperationException" => UnsupportedOperationException(message)
      case "java.util.NoSuchElementException" => java.util.NoSuchElementException(message)
      case "java.lang.RuntimeException" => RuntimeException(message)
      case "java.lang.InterruptedException" => InterruptedException(message)
      case "java.lang.ThreadDeath" => new ThreadDeath()
      case _ if isIo => IOException(message)
      case "java.io.IOException" | "java.nio.file.NoSuchFileException" | "java.nio.file.FileAlreadyExistsException" =>
        IOException(message)
      case _ => RemoteFailure(className, message)

/** A positional binary encoding of call arguments and results. */
private[atc] final class Encoder:
  private val bytes = ByteArrayOutputStream(64)
  private val data = DataOutputStream(bytes)
  def string(s: String): Encoder = { val b = s.getBytes(UTF_8); data.writeInt(b.length); data.write(b); this }
  def int(i: Int): Encoder = { data.writeInt(i); this }
  def long(l: Long): Encoder = { data.writeLong(l); this }
  def bool(b: Boolean): Encoder = { data.writeBoolean(b); this }
  def bytes(b: Array[Byte]): Encoder = { data.writeInt(b.length); data.write(b); this }
  def strings(xs: Iterable[String]): Encoder = { int(xs.size); xs.foreach(string); this }
  def stringMap(m: Map[String, String]): Encoder = { int(m.size); m.foreach((k, v) => { string(k); string(v) }); this }
  def optionalString(o: Option[String]): Encoder = { bool(o.isDefined); o.foreach(string); this }
  def optionalLong(o: Option[Long]): Encoder = { bool(o.isDefined); o.foreach(long); this }
  def skill(s: Skill): Encoder =
    string(s.name).string(s.description).string(s.instructions).stringMap(s.files).bool(s.disableModelInvocation)
  def options(o: MemoryOptions): Encoder = int(o.kind.ordinal).string(o.summary).strings(o.tags)
  def meta(m: MemoryMeta): Encoder =
    string(m.key).int(m.kind.ordinal).string(m.summary).strings(m.tags).bool(m.classified).string(m.updatedAt)
  def record(m: MemoryRecord): Encoder =
    string(m.content).meta(MemoryMeta(m.key, m.kind, m.summary, m.tags, m.classified, m.updatedAt))
  def result: Array[Byte] = { data.flush(); bytes.toByteArray.nn }

private[atc] final class Decoder(payload: Array[Byte]):
  private val data = DataInputStream(ByteArrayInputStream(payload))
  def remaining: Int = data.available()
  private def checked[T](op: => T): T =
    try op
    catch
      case e: ProtocolException => throw e
      case e: EOFException => throw ProtocolException("truncated RPC payload")
      case e: IOException => throw ProtocolException(Option(e.getMessage).getOrElse("malformed RPC payload"))
  def string(): String = String(bytes(), UTF_8)
  def int(): Int = checked(data.readInt())
  def long(): Long = checked(data.readLong())
  def bool(): Boolean = checked(data.readBoolean())
  def bytes(): Array[Byte] = checked:
    val length = data.readInt()
    if length < 0 || length > data.available() then throw ProtocolException("bad length in a message")
    val b = new Array[Byte](length)
    data.readFully(b)
    b
  def enumValue[E](values: Array[E], name: String): E =
    val ordinal = int()
    if ordinal < 0 || ordinal >= values.length then throw ProtocolException(s"bad $name ordinal $ordinal")
    values(ordinal)
  def strings(): List[String] = List.fill(count())(string())
  def stringMap(): Map[String, String] = List.fill(count())((string(), string())).toMap
  def optionalString(): Option[String] = if bool() then Some(string()) else None
  def optionalLong(): Option[Long] = if bool() then Some(long()) else None
  def skill(): Skill = Skill(string(), string(), string(), stringMap(), bool())
  def options(): MemoryOptions = MemoryOptions(enumValue(MemoryKind.values, "MemoryKind"), string(), strings())
  def meta(): MemoryMeta =
    MemoryMeta(string(), enumValue(MemoryKind.values, "MemoryKind"), string(), strings(), bool(), string())
  def record(): MemoryRecord =
    val content = string()
    val m = meta()
    MemoryRecord(m.key, content, m.kind, m.summary, m.tags, m.classified, m.updatedAt)
  def count(): Int = checked:
    val n = data.readInt()
    if n < 0 || n > data.available() then throw ProtocolException("bad count in a message")
    n
