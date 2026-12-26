package atc.server

import atc.{Cli, Debug, Setup}
import atc.agent.SessionStore
import atc.config.{Config, Configuration}
import atc.llm.ChatGPTAuth
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import java.io.{InputStream, PrintStream}
import java.nio.file.{Files, Path}
import scala.annotation.tailrec
import scala.util.control.NonFatal

/** Bidirectional JSONL agent server on stdin and stdout (`atc --server`), shared by the
  * terminal client and editor extensions.
  *
  * Coordinates [[ServerTransport]] (non-blocking stdio framing and prompt futures),
  * [[Onboarding]] (configuration loading, trust prompts, and provider setup),
  * and [[ServerSession]] (active agent/REPL loop and serialized state publishing). */
private[atc] final class AgentServer(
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

  private val transport = ServerTransport(cwd, in, out)
  private val onboarding = Onboarding(args, cwd, globalDir, transport, chatGptAuth)
  transport.onCancel = () => onboarding.clearProbedModels()
  transport.onShutdown = () => onboarding.closeChatGptLogin()

  /** Serve until `quit` or stdin EOF, or execute the single turn of a `-p` run; returns the exit code. */
  def run(): Int =
    transport.start()
    try
      val session = onboarding.terminal match
        // Terminal clients step through setup via interactive menus and prompts.
        case Some(ui) =>
          val config = Setup.load(args, ui, globalDir, chatGptAuth)
          Option.unless(transport.isClosing)(newSession(config))
        case None => sessionAfterPanels()
      session.fold(0)(serve)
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

  private def newSession(configuration: Configuration): ServerSession =
    ServerSession(args, cwd, globalDir, autoSaveFile, configuration, transport, onboarding)

  private def serve(session: ServerSession): Int =
    transport.attachSession(session)
    try
      args.prompt match
        case Some(prompt) => session.runPrompt(prompt)
        case None =>
          session.start()
          session.loop()
          0
    finally
      transport.detachSession()
      session.shutdown()

  /** When no global config exists yet (with no `-c` override) or no model is usable, an
    * editor's setup panel configures a provider first and the session follows seamlessly.
    * Returns `None` if the client closes or quits before setup completes. */
  private def sessionAfterPanels(): Option[ServerSession] =
    @tailrec def attempt(configuration: Configuration, setup: Option[(String, Option[String])]): Option[ServerSession] =
      if transport.isClosing then None
      else
        setup match
          case Some((reason, message)) =>
            onboarding.runSetupLoop(configuration, reason, message) match
              case Some(updated) => attempt(updated, None)
              case None => None
          case None =>
            val session =
              try Right(newSession(configuration))
              catch case e: IllegalArgumentException => Left("no_model" -> Some(Debug.message(e)))
            session match
              case Right(ready) => Some(ready)
              case Left(problem) => attempt(configuration, Some(problem))
    val globalMissing = !Files.isRegularFile(globalPath) && args.config.isEmpty
    attempt(onboarding.loadConfiguration(), Option.when(globalMissing)("first_run" -> None))
