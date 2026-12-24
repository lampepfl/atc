package atc.ui

import atc.Letters.lowerCase
import atc.Debug

import java.io.File
import java.nio.charset.StandardCharsets
import java.util.Base64
import java.util.concurrent.TimeUnit
import scala.util.control.NonFatal

import Ansi.{Bel, Esc}

/** Desktop notifications for moments when atc waits for the user. `terminal`
  * writes an escape sequence (or a bell) to the terminal; system notifications
  * run a platform command on a background thread and ring the bell if it cannot start. */
enum Notifier:
  case Off
  case Bell
  /** An OSC notification the terminal turns into a desktop notification (`Osc.format`). */
  case Terminal(osc: Notifier.Osc)
  /** `osascript` on macOS, a PowerShell toast on Windows, `notify-send` elsewhere. */
  case System

  /** Notify with `title` and `body`. `emit` writes raw control text to the terminal, which
    * `env` says is inside tmux or not. */
  def send(
    title: String,
    body: String,
    emit: String => Unit,
    env: String => Option[String] = name => Option(java.lang.System.getenv(name)),
  ): Unit =
    val t = Ansi.headline(title)
    val b = Ansi.headline(body)
    this match
      case Off => ()
      case Bell => emit(Bel)
      case Terminal(osc) => emit(Notifier.passThrough(osc.format(t, b), env))
      case System =>
        val command = Notifier.systemCommand(t, b)
        val _ = Background.start("atc-notify"):
          try
            val builder = ProcessBuilder(command*)
              .redirectOutput(ProcessBuilder.Redirect.DISCARD)
              .redirectError(ProcessBuilder.Redirect.DISCARD)
            Option(java.lang.System.getProperty("user.home")).filter(_.nonEmpty).foreach(h =>
              builder.directory(File(h))
            )
            val process = builder.start().nn
            process.getOutputStream.nn.close()
            if !process.waitFor(10, TimeUnit.SECONDS) then process.destroyForcibly()
          catch
            case NonFatal(e) =>
              Debug.log(s"notification command ${command.head} failed: $e")
              emit(Bel)

object Notifier:
  /** The notification escape sequences terminals understand. */
  enum Osc:
    /** OSC 9: iTerm2, WezTerm, Ghostty. It has no title field. */
    case Nine
    /** OSC 99: kitty. */
    case Kitty
    /** OSC 777: foot, rxvt-unicode, Ghostty, WezTerm. */
    case Notify

    def format(title: String, body: String): String = this match
      case Nine => s"$Esc]9;$title: $body$Bel"
      case Kitty => s"$Esc]99;i=atc:d=0;$title$Esc\\$Esc]99;i=atc:d=1:p=body;$body$Esc\\"
      // `;` separates the fields.
      case Notify => s"$Esc]777;notify;${title.replace(';', ',')};${body.replace(';', ',')}$Bel"

  private val LineLead = """^(#{1,6}|>|[-*+]|\d+[.)])\s+""".r

  /** The notifier a `notifications` setting (validated by the config) selects. `auto` prefers the
    * terminal's own notifications, since they work over SSH and focus the
    * right tab when clicked; then a system notification on a local machine;
    * then the bell. */
  def fromSetting(
    setting: String,
    env: String => Option[String] = name => Option(java.lang.System.getenv(name))
  ): Notifier =
    setting.lowerCase match
      case "off" => Off
      case "bell" => Bell
      case "terminal" => terminalOsc(env).fold(Bell)(Terminal(_))
      case "system" => System
      case _ =>
        terminalOsc(env).map(Terminal(_)).getOrElse:
          val remote = env("SSH_CONNECTION").orElse(env("SSH_TTY")).isDefined
          val desktop = isMac || isWindows || env("DISPLAY").orElse(env("WAYLAND_DISPLAY")).isDefined
          if !remote && desktop then System else Bell

  /** The OSC sequence the running terminal is known to display, from the
    * variables terminals set. Inside tmux these name the outer terminal only
    * when the session was started from it, which is the common case. */
  private[ui] def terminalOsc(env: String => Option[String]): Option[Osc] =
    val program = env("TERM_PROGRAM").getOrElse("").lowerCase
    val term = env("TERM").getOrElse("")
    if env("KITTY_WINDOW_ID").isDefined || term == "xterm-kitty" then Some(Osc.Kitty)
    else if program == "iterm.app" || program == "wezterm" || program == "ghostty" then Some(Osc.Nine)
    else if term.startsWith("foot") || term.startsWith("rxvt") then Some(Osc.Notify)
    else None

  /** Markdown as plain prose for a notification: code blocks, heading and
    * list markers, emphasis and backticks removed, lines joined. */
  private[ui] def plainText(markdown: String): String =
    var inFence = false
    markdown.linesIterator
      .filter: line =>
        val trimmed = line.trim
        val fence = (trimmed.startsWith("```") && !trimmed.drop(3).contains("```")) ||
          (trimmed.startsWith("~~~") && !trimmed.drop(3).contains("~~~"))
        if fence then inFence = !inFence
        !fence && !inFence
      .map(line => LineLead.replaceFirstIn(line.trim, ""))
      .map(_.replace("**", "").replace("__", "").replace("`", ""))
      .filter(_.nonEmpty)
      .mkString(" ")

  private def osName: String = java.lang.System.getProperty("os.name", "").lowerCase
  private def isMac: Boolean = osName.startsWith("mac")
  private def isWindows: Boolean = osName.startsWith("windows")
  /** By its full path: Windows would look for the bare name in the project's directory first. */
  private def powerShell: String =
    val root = Option(java.lang.System.getenv("SystemRoot")).getOrElse("C:\\Windows")
    s"$root\\System32\\WindowsPowerShell\\v1.0\\powershell.exe"

  /** tmux drops unknown OSC sequences unless they are wrapped for passthrough
    * (which also needs `set -g allow-passthrough on`). */
  private def passThrough(sequence: String, env: String => Option[String]): String =
    if env("TMUX").isEmpty then sequence
    else s"${Esc}Ptmux;" + sequence.replace(Esc, Esc + Esc) + s"$Esc\\"

  /** The command that shows a system notification. The text travels as
    * arguments (macOS, Linux) or inside a Base64-encoded script (Windows), so
    * nothing is interpreted by a shell. */
  private[ui] def systemCommand(title: String, body: String): List[String] =
    if isMac then
      List(
        "osascript",
        "-e",
        "on run argv",
        "-e",
        "display notification (item 2 of argv) with title (item 1 of argv)",
        "-e",
        "end run",
        "--",
        title,
        body
      )
    else if isWindows then
      List(powerShell, "-NoProfile", "-NonInteractive", "-EncodedCommand", encodePowerShell(toast(title, body)))
    // `--` ends the options: a body starting with `-` is text, not an option.
    else List("notify-send", "--app-name=atc", "--", title, body)

  /** A PowerShell script showing a toast through the WinRT API, under
    * PowerShell's own application id because atc has none registered. */
  private def toast(title: String, body: String): String =
    // PowerShell also closes single-quoted strings at typographic single quotes.
    def quoted(s: String) = "'" +
      s.flatMap(c => if "'\u2018\u2019\u201a\u201b".contains(c) then s"$c$c" else c.toString) + "'"
    s"""[Windows.UI.Notifications.ToastNotificationManager, Windows.UI.Notifications, ContentType = WindowsRuntime] > $$null
       |$$xml = [Windows.UI.Notifications.ToastNotificationManager]::GetTemplateContent([Windows.UI.Notifications.ToastTemplateType]::ToastText02)
       |$$text = $$xml.GetElementsByTagName('text')
       |$$text.Item(0).AppendChild($$xml.CreateTextNode(${quoted(title)})) > $$null
       |$$text.Item(1).AppendChild($$xml.CreateTextNode(${quoted(body)})) > $$null
       |$$app = '{1AC14E77-02E7-4E5D-B744-2EB1AE5198B7}\\WindowsPowerShell\\v1.0\\powershell.exe'
       |[Windows.UI.Notifications.ToastNotificationManager]::CreateToastNotifier($$app).Show([Windows.UI.Notifications.ToastNotification]::new($$xml))
       |""".stripMargin

  private def encodePowerShell(script: String): String =
    Base64.getEncoder.nn.encodeToString(script.getBytes(StandardCharsets.UTF_16LE)).nn
