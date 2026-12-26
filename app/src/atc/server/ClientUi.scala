package atc.server

import atc.Setup
import atc.config.ProjectTrust
import atc.protocol.ServerEvent

import java.util.concurrent.CompletableFuture

/** Menus and prompts for setup and slash commands, delegated to the terminal client.
  * Returns `None` (or `false`) if cancelled or disconnected. */
private[server] final class ClientUi(transport: ServerTransport, val menusAvailable: Boolean) extends Setup.Ui:
  def chooseIndex(title: String, options: List[String], initial: Int): Option[Int] =
    menu(options)(ServerEvent.MenuRequest(_, title, options, initial)).flatMap(_.headOption)

  def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]] =
    menu(options)(ServerEvent.MenuRequest(_, title, options, multiple = true, checked = checked.toList.sorted))
      .map(_.toSet)

  /** Request a menu selection from the client, ignoring any out-of-range indices. */
  private def menu(options: List[String])(request: String => ServerEvent): Option[List[Int]] =
    if !menusAvailable || options.isEmpty then None
    else
      transport.requestPopup("menu_response")(request)
        .flatMap(_.value.get("selected").flatMap(_.arrOpt))
        .map(_.toList.flatMap(_.numOpt).map(_.toInt).filter(options.indices.contains))

  def confirm(question: String): Boolean =
    transport.requestPopup("confirm_response")(ServerEvent.ConfirmRequest(_, question))
      .flatMap(_.value.get("yes").flatMap(_.boolOpt)).contains(true)

  def askTrust(summary: ProjectTrust.PromptSummary): Option[String] = ServerProtocol.askTrust(transport, summary)

  def askText(question: String): Option[String] = input(question, secret = false, None)
  def askSecret(question: String): Option[String] = input(question, secret = true, None)
  override def askSecretOrWait(question: String, done: CompletableFuture[?]): Option[String] =
    if done.isDone then None else input(question, secret = true, Some(done))

  private def input(question: String, secret: Boolean, until: Option[CompletableFuture[?]]): Option[String] =
    transport.requestPopup("input_response", until = until)(ServerEvent.InputRequest(_, question, secret))
      .flatMap(_.value.get("text").flatMap(_.strOpt)).map(_.trim).filter(_.nonEmpty)

  def println(text: String): Unit = transport.emit(ServerProtocol.outputBlock("", text))
  def info(text: String): Unit = transport.emit(ServerEvent.Info(text))
  def success(text: String): Unit = transport.emit(ServerEvent.Success(text))
  def warn(text: String): Unit = transport.emit(ServerEvent.Warn(text))
  def error(text: String): Unit = transport.emit(ServerEvent.Error(text))
