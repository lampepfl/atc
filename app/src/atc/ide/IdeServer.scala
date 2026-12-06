package atc.ide

import atc.{Cli, Debug}
import atc.agent.SessionStore
import atc.config.Config
import atc.llm.ChatGPTAuth
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import java.io.{InputStream, PrintStream}
import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

/** Bidirectional JSONL stdio server powering IDE extensions (`atc --ide`).
  *
  * Coordinates [[IdeTransport]] (non-blocking stdio framing and prompt futures),
  * [[IdeOnboarding]] (configuration loading, trust prompts, and provider setup),
  * and [[IdeSession]] (active agent/REPL loop and serialized state publishing). */
private[atc] final class IdeServer(
  args: Cli.Args,
  in: InputStream,
  out: PrintStream,
  globalDir: Path = Config.globalDir,
):
  private val cwd: Path = args.cwd
  private val globalPath: Path = globalDir / "config.json"
  private val customChatGptAuth: Option[ChatGPTAuth] =
    Option.when(!Config.samePath(globalDir, Config.globalDir))(ChatGPTAuth(globalDir / "chatgpt-auth.json"))
  private def chatGptAuth: ChatGPTAuth = customChatGptAuth.getOrElse(ChatGPTAuth.default)
  private val autoSaveFile: Path =
    val home = Option(globalDir.toAbsolutePath.nn.normalize.nn.getParent).getOrElse(PlatformPath.userHome)
    if Config.samePath(globalDir, Config.globalDir) then SessionStore.autoSavePath(PlatformPath.userHome, cwd)
    else SessionStore.autoSavePath(home, cwd)

  private val transport = IdeTransport(cwd, in, out)
  private val onboarding = IdeOnboarding(args, cwd, globalDir, transport, chatGptAuth)
  transport.onCancel = () => onboarding.clearProbedModels()
  transport.onShutdown = () => onboarding.closeChatGptLogin()

  /** Run the IDE server until `quit` or stdin EOF. When no global config exists yet
    * (with no `-c` override) or no model is usable, enters interactive setup mode so
    * the IDE plugin can configure a provider and transition seamlessly into a session. */
  def run(): Int =
    transport.start()
    try
      var configuration = onboarding.loadConfiguration()
      val initialGlobalMissing = !Files.isRegularFile(globalPath) && args.config.isEmpty
      var sessionOpt: Option[IdeSession] = None
      var setupNeeded: Option[(String, Option[String])] =
        Option.when(initialGlobalMissing)("first_run" -> None)
      var aborted = false

      while sessionOpt.isEmpty && !aborted && !transport.isClosing do
        setupNeeded match
          case Some((reason, msg)) =>
            onboarding.runSetupLoop(configuration, reason, msg) match
              case None => aborted = true
              case Some(updated) =>
                configuration = updated
                setupNeeded = None
          case None =>
            try
              sessionOpt = Some(
                IdeSession(args, cwd, globalDir, autoSaveFile, configuration, transport, onboarding)
              )
            catch
              case e: IllegalArgumentException =>
                setupNeeded = Some("no_model" -> Some(Debug.message(e)))

      sessionOpt.foreach: session =>
        transport.attachSession(session)
        try
          session.start()
          session.loop()
        finally
          transport.detachSession()
          session.shutdown()
      0
    finally
      transport.close()
      onboarding.close()
      customChatGptAuth match
        case Some(auth) =>
          try auth.close()
          catch case NonFatal(_) => ()
        case None =>
          try ChatGPTAuth.closeDefault()
          catch case NonFatal(_) => ()
