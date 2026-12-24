package atc.client

import atc.CommandLine

import scala.annotation.tailrec

/** What the terminal client reads from atc's command line; everything else is the server's.
  *
  * `images` are attached once the session runs, when somebody can be asked about a classified
  * one; a `-p` run leaves them to the server. */
final case class ClientOptions(prompt: Boolean = false, images: List[String] = Nil):
  /** What to start the server with: `args` without what the client does itself. */
  def serverArguments(args: List[String], kind: String): List[String] =
    val rest = if prompt then args else ClientOptions.withoutImages(args)
    List("--server", "--client", kind) ++ rest

object ClientOptions:
  /** Flags for which there is no terminal UI: the server's program runs alone. */
  private val Alone = Set("--server", "--ide", "--init", "--init-global", "-h", "--help", "-v", "--version")

  /** The options in `args`, or `None` when they ask for no terminal UI. */
  def of(args: List[String]): Option[ClientOptions] =
    @tailrec def scan(rest: List[String], found: ClientOptions): Option[ClientOptions] = rest match
      case Nil => Some(found)
      case arg :: _ if Alone(arg) => None
      case ("-p" | "--prompt") :: _ :: more => scan(more, found.copy(prompt = true))
      case ("-i" | "--image") :: file :: more => scan(more, found.copy(images = found.images :+ file))
      case "--output" :: format :: more => if format.trim.equalsIgnoreCase("json") then None else scan(more, found)
      case flag :: _ :: more if CommandLine.FlagsWithValues(flag) => scan(more, found)
      case arg :: more => CommandLine.splitLongOption(arg) match
          case Some((flag, value)) => scan(flag :: value :: more, found)
          case None => scan(more, found)
    scan(args, ClientOptions())

  private def withoutImages(args: List[String]): List[String] = args match
    case Nil => Nil
    case ("-i" | "--image") :: _ :: rest => withoutImages(rest)
    case flag :: value :: rest if CommandLine.FlagsWithValues(flag) => flag :: value :: withoutImages(rest)
    case arg :: rest if arg.startsWith("--image=") => withoutImages(rest)
    case arg :: rest => arg :: withoutImages(rest)
