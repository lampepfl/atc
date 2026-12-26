package atc.client

import atc.CommandLine

import scala.annotation.tailrec

/** CLI options inspected by the terminal client; all other flags are forwarded to the server.
  *
  * In interactive mode, `images` are staged after startup so classified files can be confirmed;
  * `-p` runs leave `-i` handling to the server. */
final case class ClientOptions(prompt: Boolean = false, images: List[String] = Nil):
  /** Build the argument list for launching the server, omitting flags handled by the client. */
  def serverArguments(args: List[String], kind: String): List[String] =
    val rest = ClientOptions.stripForwarded(args, stripImages = !prompt)
    List("--server", "--client", kind) ++ rest

object ClientOptions:
  /** Flags that bypass the terminal client and execute the server command directly. */
  private val Alone = Set("--server", "--ide", "--init", "--init-global", "-h", "--help", "-v", "--version")

  /** Parse client-relevant flags from `args`, returning `None` when no terminal UI should start. */
  def of(args: List[String]): Option[ClientOptions] =
    @tailrec def scan(rest: List[String], found: ClientOptions, outputJson: Boolean): Option[ClientOptions] =
      rest match
        case Nil => Option.unless(outputJson)(found)
        case arg :: _ if Alone(arg) => None
        case ("-p" | "--prompt") :: _ :: more => scan(more, found.copy(prompt = true), outputJson)
        case ("-i" | "--image") :: file :: more =>
          scan(more, found.copy(images = found.images :+ file), outputJson)
        case "--output" :: format :: more =>
          scan(more, found, outputJson = format.trim.equalsIgnoreCase("json"))
        case flag :: _ :: more if CommandLine.FlagsWithValues(flag) => scan(more, found, outputJson)
        case arg :: more => CommandLine.splitLongOption(arg) match
            case Some((flag, value)) => scan(flag :: value :: more, found, outputJson)
            case None => scan(more, found, outputJson)
    scan(args, ClientOptions(), outputJson = false)

  private def stripForwarded(args: List[String], stripImages: Boolean): List[String] =
    @tailrec def loop(rest: List[String], acc: List[String]): List[String] = rest match
      case Nil => acc.reverse
      case ("-i" | "--image") :: _ :: more if stripImages => loop(more, acc)
      case "--client" :: _ :: more => loop(more, acc)
      case flag :: value :: more if CommandLine.FlagsWithValues(flag) => loop(more, value :: flag :: acc)
      case arg :: more if stripImages && arg.startsWith("--image=") => loop(more, acc)
      case arg :: more if arg.startsWith("--client=") => loop(more, acc)
      case arg :: more => loop(more, arg :: acc)
    loop(args, Nil)
