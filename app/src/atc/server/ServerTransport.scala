package atc.server

import atc.protocol.{ServerEvent, Wire}
import atc.{Debug, Threads}
import atc.concurrent.Locks.{withInterruptibleLock, withLock}
import atc.config.ModelCatalog
import atc.llm.ImageInput
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import ox.channels.{Channel, ChannelClosed}

import java.io.{InputStream, InputStreamReader, PrintStream, Reader}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.security.SecureRandom
import java.util.{HexFormat, Locale}
import java.util.concurrent.{
  CancellationException,
  CompletableFuture,
  ConcurrentHashMap,
  ExecutionException,
  ExecutorService,
}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong, AtomicReference}
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

/** Sequential actions enqueued by [[ServerTransport]] for the setup or session loop thread. */
private[server] enum ServerAction:
  case Prompt(text: String, rawImages: Option[ujson.Value], generation: Long)
  case PromptDecoded(text: String, images: List[ImageInput], generation: Long)
  case RunScala(code: String, generation: Long)
  case Command(line: String, generation: Long)
  case SetMode(mode: String)
  case SetModel(ref: String, scope: String)
  case SetEffort(effort: String, scope: String)
  case SetClassifiedModel(ref: String)
  case ModelsRefreshed(catalog: ModelCatalog, result: ModelCatalog.RefreshResult)
  case ProbeProvider(
    requestId: String,
    name: String,
    preset: String,
    api: String,
    url: String,
    apiKey: String,
    isNew: Boolean,
  )
  case SaveProvider(
    name: String,
    preset: String,
    api: String,
    url: String,
    apiKey: String,
    selectModel: String,
    selectEffort: String,
    initProject: Boolean,
  )
  case ToggleProvider(name: String, enabled: Boolean)
  case ShortlistProviderModels(name: String, mode: String, selectedIds: List[String])
  case ConfigureModel(
    provider: String,
    alias: String,
    modelId: Option[String],
    displayName: Option[String],
    reasoning: Option[String],
    efforts: Option[List[String]],
    contextWindow: Option[String],
    webSearch: Option[Option[Boolean]],
    enabled: Option[Boolean],
  )
  case ChatGptLoginStart(again: Boolean)
  case ChatGptLoginPaste(url: String)
  case ChatGptLoginCancel
  case ChatGptLoginCompleted(ok: Boolean, email: Option[String], error: Option[String])
  case WriteStarterConfig
  case SkipSetup
  case NewSession
  case ResetRepl
  case Compact(instructions: String, generation: Long)
  case SaveSession(path: String)
  case ResumeSession(path: String)
  case ListSessions(requestId: Option[String])
  case ToggleSkill(name: String, source: String, enabled: Boolean)
  case DeleteSkill(name: String, source: String)
  case InitProject
  case GetState
  case WakeMonitor
  /** Wraps `action` so `takeAction` emits `request_done` with `requestId` once it (and any follow-up turns) finish. */
  case Tracked(action: ServerAction, requestId: String)
  case Quit

/** Reusable buffered line reader that scans 8 KiB chunks for `\n`, strips `\r`, enforces
  * `maxChars` without retaining oversized lines in memory, and counts overflow as `Long`. */
private[server] final class BoundedLineReader(reader: Reader, maxChars: Int):
  private val buf = new Array[Char](8192)
  private var pos = 0
  private var len = 0

  /** Read the next `\n`-terminated line (or EOF tail). Returns `Right(None)` at EOF,
    * `Right(Some(line))` when within `maxChars`, or `Left(totalChars)` when oversized. */
  def nextLine(): Either[Long, Option[String]] =
    val sb = java.lang.StringBuilder()
    var overflow: Long = 0L
    var sawAny = false
    var done = false
    while !done do
      if pos >= len then
        len = reader.read(buf, 0, buf.length)
        pos = 0
        if len == -1 then
          len = 0
          done = true
      if !done then
        sawAny = true
        val start = pos
        var nl = -1
        var i = start
        while i < len && nl < 0 do
          if buf(i) == '\n' then nl = i
          i += 1
        val chunkEnd = if nl >= 0 then nl else len
        pos = if nl >= 0 then nl + 1 else len
        if nl >= 0 then done = true
        if overflow > 0L then overflow += (chunkEnd - start).toLong
        else
          var segStart = start
          var j = start
          while j < chunkEnd && overflow == 0L do
            if buf(j) == '\r' then
              val segLen = j - segStart
              if segLen > 0 then
                if sb.length.toLong + segLen.toLong <= maxChars.toLong then sb.append(buf, segStart, segLen)
                else
                  overflow = sb.length.toLong + (chunkEnd - segStart).toLong
                  sb.setLength(0)
              segStart = j + 1
            j += 1
          if overflow == 0L then
            val segLen = chunkEnd - segStart
            if segLen > 0 then
              if sb.length.toLong + segLen.toLong <= maxChars.toLong then sb.append(buf, segStart, segLen)
              else
                overflow = sb.length.toLong + segLen.toLong
                sb.setLength(0)
    if !sawAny then Right(None)
    else if overflow > 0L then Left(overflow)
    else Right(Some(sb.toString))

/** Non-blocking JSONL stdio transport for [[AgentServer]].
  *
  * A dedicated daemon reader thread parses incoming lines and completes pending
  * `*_response` futures and `cancel` immediately without blocking on active turns,
  * process kills, or image decoding/resizing. */
private[server] final class ServerTransport(
  cwd: Path,
  in: InputStream,
  out: PrintStream,
  maxLineChars: Int = ServerTransport.MaxIncomingLineChars,
):
  private final case class PendingRequest(expectedResponseType: String, future: CompletableFuture[ujson.Obj])

  private val sessionToken: String =
    val bytes = new Array[Byte](4)
    SecureRandom().nextBytes(bytes)
    HexFormat.of().nn.formatHex(bytes).nn

  private val actions = Channel.unlimited[ServerAction]
  private val pendingRequests = ConcurrentHashMap[String, PendingRequest]()
  private val nextRequestId = AtomicInteger(0)
  private val cancelGeneration = AtomicLong(0L)
  private val closing = AtomicBoolean(false)

  // Virtual-thread workers keep process termination waits and base64/ImageIO decoding off `atc-server-reader`.
  private val controlExecutor: ExecutorService = Threads.virtualExecutor("atc-server-control")
  private val steerDecodeQueue = Channel.unlimited[Runnable]
  private val steerDecodeStarted = AtomicBoolean(false)
  private val steerDecodeWorker = AtomicReference[Thread | Null](null)

  private val writeLock = ReentrantLock()
  private val popupLock = ReentrantLock()
  private val turnStateLock = ReentrantLock()

  @volatile private var busyFlag: Boolean = false
  @volatile private var activeGenerationFlag: Long = 0L
  @volatile private var sessionControl: Option[ServerTransport.SessionControl] = None
  @volatile private var readerThread: Option[Thread] = None

  @volatile var onCancel: () => Unit = () => ()
  @volatile var onShutdown: () => Unit = () => ()

  def isBusy: Boolean = busyFlag
  def activeGeneration: Long = activeGenerationFlag
  def isClosing: Boolean = closing.get()
  def currentGeneration: Long = cancelGeneration.get()
  def isCancelled(generation: Long): Boolean = closing.get() || cancelGeneration.get() != generation
  def isActiveCancelled: Boolean = isCancelled(activeGenerationFlag)

  /** Enter a busy turn or operation under `generation`, synchronized against mid-turn steering. */
  def beginTurn(generation: Long): Unit = turnStateLock.withLock:
    activeGenerationFlag = generation
    busyFlag = true

  /** Leave the busy state atomically against mid-turn steering. */
  def endTurn(): Unit = turnStateLock.withLock:
    busyFlag = false

  def attachSession(control: ServerTransport.SessionControl): Unit = sessionControl = Some(control)
  def detachSession(): Unit = sessionControl = None

  def offerAction(action: ServerAction): Unit =
    val _ = actions.sendOrClosed(action)

  /** Tracks the `requestId` of the action currently being handled; accessed only on the loop thread. */
  private var activeRequest: Option[String] = None

  /** Dequeue the next action, first emitting `request_done` for the previously tracked action (if any). */
  def takeAction(): ServerAction =
    activeRequest.foreach(id => emit(ServerEvent.RequestDone(id)))
    activeRequest = None
    if isClosing then ServerAction.Quit
    else
      actions.receiveOrClosed() match
        case ServerAction.Tracked(action, requestId) =>
          activeRequest = Some(requestId)
          action
        case action: ServerAction => action
        case _: ChannelClosed => ServerAction.Quit

  def emit(event: ServerEvent): Unit = writeLock.withLock(ServerTransport.write(out, event))

  def start(): Unit =
    val reader = Threads.startVirtual("atc-server-reader")(() => readLoop())
    readerThread = Some(reader)

  def close(): Unit =
    closing.set(true)
    cancelGeneration.incrementAndGet()
    cancelAllPending("closed")
    val _ = actions.doneOrClosed()
    val _ = steerDecodeQueue.doneOrClosed()
    onShutdown()
    controlExecutor.shutdownNow()
    Option(steerDecodeWorker.get()).foreach(_.interrupt())
    readerThread.foreach(_.interrupt())

  /** Serialize interactive prompts (for example from concurrent `parallel` tool calls) and
    * wait for the matching `expectedResponseType`, returning `None` if cancelled, closed, or
    * superseded when `until` completes. */
  def requestPopup(
    expectedResponseType: String,
    generation: Option[Long] = None,
    until: Option[CompletableFuture[?]] = None,
  )(payload: String => ServerEvent): Option[ujson.Obj] =
    popupLock.withInterruptibleLock:
      requestBlocking(expectedResponseType, generation, until)(payload)

  /** Send a blocking client prompt and wait until the matching `expectedResponseType` arrives,
    * or return `None` if cancelled or closed. */
  def requestBlocking(
    expectedResponseType: String,
    generation: Option[Long] = None,
    until: Option[CompletableFuture[?]] = None,
  )(payload: String => ServerEvent): Option[ujson.Obj] =
    val targetGen = generation.getOrElse(cancelGeneration.get())
    val registered: Option[(String, CompletableFuture[ujson.Obj])] = writeLock.withLock:
      if isCancelled(targetGen) then None
      else
        val id = s"req-$sessionToken-${nextRequestId.incrementAndGet()}"
        val future = CompletableFuture[ujson.Obj]()
        pendingRequests.put(id, PendingRequest(expectedResponseType, future))
        ServerTransport.write(out, payload(id))
        Some((id, future))
    registered match
      case None => None
      case Some((id, future)) =>
        until.foreach(_.whenComplete((_, _) => withdraw(id)))
        try Some(future.get().nn)
        catch
          case _: CancellationException => None
          case _: InterruptedException =>
            Thread.interrupted()
            None
          case _: ExecutionException => None
        finally
          pendingRequests.remove(id)
          ()

  /** Withdraw a pending prompt that is no longer needed. */
  private def withdraw(id: String): Unit =
    val pending = writeLock.withLock:
      val p = pendingRequests.remove(id)
      if p != null then ServerTransport.write(out, ServerEvent.PromptCancelled(List(id), "withdrawn"))
      p
    if pending != null then pending.future.cancel(true)

  def cancelAllPending(reason: String): Unit =
    // Hold `writeLock` while draining and writing `prompt_cancelled` so it is strictly ordered
    // after any prompt emitted by `requestBlocking` and before `tool_end`/`turn_end`.
    val items = writeLock.withLock:
      val cancelled = List.newBuilder[(String, CompletableFuture[ujson.Obj])]
      val iter = pendingRequests.entrySet().nn.iterator().nn
      while iter.hasNext do
        val entry = iter.next().nn
        val id = entry.getKey.nn
        val pending = entry.getValue.nn
        if pendingRequests.remove(id, pending) then cancelled += (id -> pending.future)
      val result = cancelled.result()
      if result.nonEmpty then
        ServerTransport.write(out, ServerEvent.PromptCancelled(result.map(_._1), reason))
      result
    items.foreach(_._2.cancel(true))

  private def initiateShutdown(): Unit =
    closing.set(true)
    cancelGeneration.incrementAndGet()
    cancelAllPending("closed")
    onShutdown()
    sessionControl.foreach(_.interruptActive())
    val _ = actions.doneOrClosed()

  private def runAsyncTask(task: Runnable): Unit =
    try task.run()
    catch
      case _: InterruptedException => ()
      case NonFatal(e) if !closing.get() =>
        emit(ServerEvent.Error(Debug.message(e)))
        Debug.trace(e)

  private def submitAsync(executor: ExecutorService)(task: () => Unit): Unit =
    if !closing.get() then
      try executor.execute(() => runAsyncTask(() => task()))
      catch case NonFatal(_) => ()

  private def ensureSteerDecodeWorker(): Unit =
    if steerDecodeStarted.compareAndSet(false, true) then
      val worker = Threads.startVirtual("atc-server-img-decode"): () =>
        var running = true
        try
          while running do
            try
              steerDecodeQueue.receiveOrClosed() match
                case _: ChannelClosed => running = false
                case task: Runnable => runAsyncTask(task)
            catch case _: InterruptedException => running = false
        finally
          steerDecodeWorker.compareAndSet(Thread.currentThread(), null)
          steerDecodeStarted.set(false)
          if running && !closing.get() then ensureSteerDecodeWorker()
      steerDecodeWorker.set(worker)
      if closing.get() then worker.interrupt()

  private def enqueueSteerDecode(task: () => Unit): Unit =
    if !closing.get() then
      ensureSteerDecodeWorker()
      val _ = steerDecodeQueue.sendOrClosed(() => task())

  private def readLoop(): Unit =
    val reader = BoundedLineReader(InputStreamReader(in, UTF_8), maxLineChars)
    try
      var done = false
      while !done && !closing.get() do
        reader.nextLine() match
          case Right(None) => done = true
          case Right(Some(line)) =>
            val trimmed = line.trim
            if trimmed.nonEmpty then handleIncomingLine(trimmed)
          case Left(dropped) =>
            emit(ServerEvent.Error(s"Incoming message exceeded maximum size ($dropped chars) and was ignored."))
    catch
      case _: InterruptedException => () // `close`
      case NonFatal(e) => if !closing.get() then Debug.trace(e)
    finally
      initiateShutdown()

  private def handleIncomingLine(line: String): Unit =
    val objOpt =
      try
        ujson.read(line) match
          case o: ujson.Obj => Some(o)
          case _ =>
            emit(ServerEvent.Error("The protocol expects JSON object messages"))
            None
      catch
        case NonFatal(e) =>
          emit(ServerEvent.Error(s"Malformed JSON message: ${Debug.message(e)}"))
          None
    objOpt.foreach(dispatchIncoming)

  private def dispatchIncoming(obj: ujson.Obj): Unit =
    def str(key: String): String = obj.value.get(key).flatMap(_.strOpt).getOrElse("")
    def strOpt(key: String): Option[String] = obj.value.get(key).flatMap(_.strOpt)
    def intOpt(key: String): Option[Int] = obj.value.get(key).flatMap(_.numOpt).map(_.toInt)
    def bool(key: String): Boolean = obj.value.get(key).flatMap(_.boolOpt).getOrElse(false)
    def boolOpt(key: String): Option[Boolean] = obj.value.get(key).flatMap(_.boolOpt)
    def strList(key: String): List[String] =
      obj.value.get(key).flatMap(_.arrOpt).map(_.toList.flatMap(_.strOpt)).getOrElse(Nil)
    def strListOpt(key: String): Option[List[String]] =
      obj.value.get(key).flatMap(_.arrOpt).map(_.toList.flatMap(_.strOpt))

    def requireSession(action: ServerTransport.SessionControl => Unit): Unit =
      sessionControl match
        case Some(session) => action(session)
        case None => emit(ServerEvent.Info("Finish setting up a model provider first to start a session."))

    val requestId = strOpt("requestId").filter(_.nonEmpty)
    def offerTracked(action: ServerAction): Unit =
      offerAction(requestId.fold(action)(ServerAction.Tracked(action, _)))

    val msgType = str("type").trim.toLowerCase(Locale.ROOT)
    msgType match
      case "permission_response" | "ask_response" | "skill_response" | "continue_response" | "trust_response" |
          "menu_response" | "confirm_response" | "input_response" =>
        val id = str("id")
        val pending = pendingRequests.get(id)
        if pending != null then
          if pending.expectedResponseType == msgType then
            if pendingRequests.remove(id, pending) then pending.future.complete(obj)
          else
            emit(ServerEvent.Warn(s"Ignoring mismatched response '$msgType' for request '$id'"))
      case "cancel" =>
        cancelGeneration.incrementAndGet()
        cancelAllPending("cancelled")
        onCancel()
        sessionControl.foreach(_.interruptActive())
      case "steer" | "prompt" =>
        dispatchPromptOrSteer(str("text"), obj.value.get("images").filterNot(_ == ujson.Null), requestId)
      case "run_scala" => offerTracked(ServerAction.RunScala(str("code"), cancelGeneration.get()))
      case "command" => offerTracked(ServerAction.Command(str("line"), cancelGeneration.get()))
      case "set_mode" => offerAction(ServerAction.SetMode(str("mode")))
      case "set_model" => offerAction(ServerAction.SetModel(str("model"), str("scope")))
      case "set_effort" => offerAction(ServerAction.SetEffort(str("effort"), str("scope")))
      case "set_classified_model" => offerAction(ServerAction.SetClassifiedModel(str("model")))
      case "probe_provider" =>
        offerAction(
          ServerAction.ProbeProvider(
            requestId = str("requestId"),
            name = str("name"),
            preset = str("preset"),
            api = str("api"),
            url = str("url"),
            apiKey = str("apiKey"),
            isNew = bool("isNew"),
          )
        )
      case "save_provider" =>
        offerAction(
          ServerAction.SaveProvider(
            name = str("name"),
            preset = str("preset"),
            api = str("api"),
            url = str("url"),
            apiKey = str("apiKey"),
            selectModel = str("selectModel"),
            selectEffort = str("selectEffort"),
            initProject = bool("initProject"),
          )
        )
      case "toggle_provider" =>
        offerAction(ServerAction.ToggleProvider(str("name"), bool("enabled")))
      case "shortlist_provider_models" =>
        offerAction(ServerAction.ShortlistProviderModels(str("name"), str("mode"), strList("selectedIds")))
      case "configure_model" =>
        val webSearchOpt: Option[Option[Boolean]] = obj.value.get("webSearch").map:
          case ujson.Null => None
          case ujson.Bool(b) => Some(b)
          case _ => None
        offerAction(
          ServerAction.ConfigureModel(
            provider = str("provider"),
            alias = str("alias"),
            modelId = strOpt("modelId"),
            displayName = strOpt("displayName"),
            reasoning = strOpt("reasoning"),
            efforts = strListOpt("efforts"),
            contextWindow = strOpt("contextWindow"),
            webSearch = webSearchOpt,
            enabled = boolOpt("enabled"),
          )
        )
      case "chatgpt_login_start" => offerAction(ServerAction.ChatGptLoginStart(bool("again")))
      case "chatgpt_login_paste" => offerAction(ServerAction.ChatGptLoginPaste(str("url")))
      case "chatgpt_login_cancel" => offerAction(ServerAction.ChatGptLoginCancel)
      case "write_starter_config" => offerAction(ServerAction.WriteStarterConfig)
      case "skip_setup" => offerAction(ServerAction.SkipSetup)
      case "new_session" => offerAction(ServerAction.NewSession)
      case "reset_repl" => offerAction(ServerAction.ResetRepl)
      case "compact" => offerAction(ServerAction.Compact(str("instructions"), cancelGeneration.get()))
      case "save_session" => offerAction(ServerAction.SaveSession(str("path")))
      case "resume_session" => offerAction(ServerAction.ResumeSession(str("path")))
      case "list_sessions" => offerAction(ServerAction.ListSessions(strOpt("requestId").filter(_.nonEmpty)))
      case "revoke_grant" =>
        val (kind, target, access, idx, all) =
          (strOpt("kind"), strOpt("target"), strOpt("access"), intOpt("index"), bool("all"))
        requireSession(_.revokeGrant(kind, target, access, idx, all))
      case "kill_process" =>
        val target = str("target")
        // Offload process termination wait off `atc-server-reader` so `cancel` and responses never stall.
        requireSession(session => submitAsync(controlExecutor)(() => session.killProcess(target)))
      case "stop_monitor" =>
        val target = str("target")
        requireSession(session => submitAsync(controlExecutor)(() => session.stopMonitor(target)))
      case "check_path_policy" =>
        val reqId = str("requestId")
        val path = str("path")
        sessionControl match
          case Some(session) => session.checkPathPolicy(reqId, path)
          case None =>
            val within =
              try
                val p = PlatformPath.parse(path)
                if PlatformPath.isUnc(p) && p.getRoot != cwd.getRoot then false
                else PlatformPath.within(PlatformPath.canonical(cwd / p), PlatformPath.canonical(cwd))
              catch case NonFatal(_) => false
            emit(ServerEvent.PathPolicy(reqId, path, classified = false, access = "none", locked = false, within))
      case "toggle_skill" =>
        offerAction(ServerAction.ToggleSkill(str("name"), str("source"), bool("enabled")))
      case "delete_skill" =>
        offerAction(ServerAction.DeleteSkill(str("name"), str("source")))
      case "init_project" => offerAction(ServerAction.InitProject)
      case "get_state" => offerTracked(ServerAction.GetState)
      case "hold_monitors" => requireSession(_.holdMonitors())
      case "complete" =>
        // Reads skill and memory files, so run off `atc-server-reader`.
        val reqId = str("requestId")
        val words = strList("words")
        submitAsync(controlExecutor): () =>
          val candidates =
            try sessionControl.fold(Nil)(_.complete(words))
            catch
              case NonFatal(e) =>
                Debug.trace(e)
                Nil
          emit(ServerEvent.Completions(reqId, candidates))
      case "load_images" =>
        val reqId = str("requestId")
        val request = ImageLoading.Request(
          strList("paths"),
          strOpt("text"),
          bool("clipboard"),
          bool("allowClassified"),
          bool("literal"),
        )
        submitAsync(controlExecutor): () =>
          val loaded =
            try
              sessionControl match
                case Some(session) => session.loadImages(request)
                case None => ImageLoading.Loaded(error = Some("No session is running yet."))
            catch
              case NonFatal(e) =>
                Debug.trace(e)
                ImageLoading.Loaded(error = Some(Debug.message(e)))
          emit(loaded.event(reqId))
      case "quit" => initiateShutdown()
      case other =>
        emit(ServerEvent.Warn(s"Unknown protocol message type '$other'"))

  private def dispatchPromptOrSteer(
    text: String,
    rawImages: Option[ujson.Value],
    requestId: Option[String],
  ): Unit =
    val hasImages = rawImages.exists:
      case arr: ujson.Arr => arr.value.nonEmpty
      case _ => true
    val gen = cancelGeneration.get()
    def offer(action: ServerAction): Unit = offerAction(requestId.fold(action)(ServerAction.Tracked(action, _)))
    // A prompt queued as steering into the active turn completes immediately as a request.
    def done(): Unit = requestId.foreach(id => emit(ServerEvent.RequestDone(id)))
    def steered(): Unit =
      offerAction(ServerAction.WakeMonitor)
      done()
    if !hasImages then
      turnStateLock.withLock:
        sessionControl match
          case Some(session) if busyFlag =>
            session.steer(text, Nil)
            steered()
          case _ =>
            offer(ServerAction.Prompt(text, None, gen))
    else
      // Never decode/resize base64 images on `atc-server-reader`.
      turnStateLock.withLock:
        if sessionControl.isDefined && busyFlag then
          enqueueSteerDecode: () =>
            if isCancelled(gen) then done()
            else
              ServerProtocol.parseImagesValue(rawImages, () => isCancelled(gen)) match
                case Left(err) =>
                  if !isCancelled(gen) then emit(ServerEvent.Error(err))
                  done()
                case Right(images) =>
                  if isCancelled(gen) then done()
                  else
                    turnStateLock.withLock:
                      sessionControl match
                        case Some(session) if busyFlag =>
                          session.steer(text, images)
                          steered()
                        case _ =>
                          offer(ServerAction.PromptDecoded(text, images, gen))
        else offer(ServerAction.Prompt(text, rawImages, gen))

private[atc] object ServerTransport:
  val MaxIncomingLineChars: Int = 64 * 1024 * 1024

  /** Write `event` as one line and flush it. Concurrent callers must serialize writes. */
  def write(out: PrintStream, event: ServerEvent): Unit =
    out.print(ujson.write(Wire.encode(event)) + "\n")
    out.flush()

  /** Live session controls invoked directly by the transport reader and control threads
    * without blocking on the session's main turn loop. */
  trait SessionControl:
    def interruptActive(): Unit
    def steer(line: String, images: List[ImageInput]): Unit
    def revokeGrant(
      kind: Option[String],
      target: Option[String],
      access: Option[String],
      index: Option[Int],
      all: Boolean,
    ): Unit
    def killProcess(target: String): Unit
    def stopMonitor(target: String): Unit
    def checkPathPolicy(requestId: String, path: String): Unit
    /** Prevent background monitors from starting new turns until the next user request. */
    def holdMonitors(): Unit
    def complete(words: List[String]): List[String]
    def loadImages(request: ImageLoading.Request): ImageLoading.Loaded
