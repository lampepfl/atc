package atc.ui

import atc.Letters.lowerCase
import atc.protocol.ServerEvent.{PermissionRequest, SkillRequest}

import scala.annotation.tailrec

import Ansi.{Bold, Cyan, Dim, Green, Red, Yellow}

/** What the pop-ups show and read: permission requests, questions, confirmations, secrets
  * and choices. Every method must run inside `Tui.popupBlock`, which makes it a block of
  * its own and pauses the turn's key reader for it. Menus and answer fields show their keys
  * in the footer; no screen lock is held while they read. A menu gives indices, so duplicate
  * labels stay apart, and `None` when left with Esc, Ctrl-C or Ctrl-D; `escape` names where
  * Esc goes in the footer: `back` in a slash command's menus, `cancel` in the agent's pop-ups. */
private[ui] final class Dialogs(
  screen: Screen,
  alerts: Alerts,
  status: StatusLine,
  prompt: PromptReader,
  enterDelayNanos: Long = ListMenu.EnterDelayNanos,
  dismissed: () => Boolean = () => false,
):
  import screen.{Indent, g, plain, styled, width, write}

  private val menus = ListMenu(screen, status, alerts, enterDelayNanos, dismissed = dismissed)

  /** Clear any open menu before Ctrl-Z suspension. */
  def beforeSuspend(): Unit = menus.beforeSuspend()

  /** Re-hide the cursor and redraw any open menu after resuming from Ctrl-Z. */
  def resume(): Unit = menus.resume()

  /** Redraw any open menu after a terminal resize. */
  def resize(): Unit = menus.resize()

  /** A single-choice menu, its cursor on `initial` at first: the index of the chosen label. */
  def menuIndex(message: String, labels: List[String], escape: String, initial: Int): Option[Int] =
    menus.run(message, labels, multi = false, initial, Set.empty, escape).flatMap(_.headOption)

  /** A single choice with a checkbox below it: the index chosen, and whether the box is ticked. */
  def menuWithToggle(message: String, labels: List[String], toggle: String): Option[(Int, Boolean)] =
    menus.run(message, labels :+ toggle, multi = false, 0, Set.empty, "cancel", toggleLast = true)
      .collect { case index :: ticks => (index, ticks.contains(labels.size)) }

  /** A multi-choice menu with the `checked` options ticked at first: the ticked indices. */
  def checkboxIndices(message: String, labels: List[String], checked: Set[Int], escape: String): Option[List[Int]] =
    menus.run(message, labels, multi = true, 0, checked, escape)

  /** Where a pop-up continues: under the text of its question or request. */
  private val Under = Indent + Indent

  /** A pop-up's menu, its cursor on `initial` at first: under its question, which it does
    * not repeat as a title. */
  private def menu(labels: List[String], escape: String, initial: Int = 0): Option[String] =
    menus.run("", labels, multi = false, initial, Set.empty, escape, Under).flatMap(_.headOption).flatMap(labels.lift)

  private def note(text: String): Unit = screen.frame(write(Under + styled(text, Dim) + "\n"))

  /** A question, wrapped with its lines under the first one's text. */
  private def ask(question: String): Unit = screen.frame:
    TextLayout.wrap(Ansi.sanitize(question), width - 5, Under.length).zipWithIndex.foreach: (line, index) =>
      write(Indent + styled((if index == 0 then "? " else "  ") + line, Cyan, Bold) + "\n")

  /** Shared interactive/plain approval loop for permission requests and skill-write previews:
    * prints the body inside one frame, warns and defaults to Deny when the body exceeds the
    * terminal height, handles Revise with a return-to-menu loop on empty instructions, and
    * echoes confirmation for plain or cancelled decisions. With a `countdown`, nobody
    * answering in time rejects the request as [[Decision.TimedOut]]. */
  private[ui] def runApproval(
    choices: List[String],
    reviseNote: String,
    plainPrompt: String,
    parsePlain: Option[String] => Decision,
    mapChoice: String => Decision,
    echoLabel: Decision => String,
    countdown: Option[Countdown] = None,
    extraChoice: Option[(String, () => Int)] = None,
  )(writeBody: => Int): Decision =
    val scrolled = screen.frame:
      val totalRows = writeBody
      // A request with more rows than the window has scrolls its first ones out of sight, the
      // title among them, and its patterns are sorted, so filler can choose which. The menu
      // then says so and opens on the denial: Enter alone must not allow what was not read.
      val tooTall = !plain && 1 + totalRows + choices.size + 2 > screen.height
      if tooTall then
        val warning =
          s"${g.warn} $totalRows rows: the top lines scrolled out of view. Scroll up to read the full request."
        write(Under + styled(warning, Yellow, Bold) + "\n")
      tooTall

    /** The decision, `None` when the menu is cancelled. After empty instructions the menu
      * opens again on that row, never on Allow once. */
    @tailrec def choose(initial: Int): Option[Decision] =
      val outcome = menus.open("", choices, multi = false, initial, Set.empty, "deny", Under, countdown = countdown)
      val label = outcome match
        case MenuState.Outcome.Chosen(items) => items.headOption.flatMap(choices.lift)
        case _ => None
      (label, extraChoice) match
        case (Some(Menus.ReviseLabel), _) =>
          note(reviseNote)
          freeText(Under + styled("instructions> ", Cyan)) match
            case Some(text) => Some(Decision.Revise(text))
            case None => choose(choices.indexOf(Menus.ReviseLabel))
        case (Some(chosenLabel), Some((extraLabel, handleExtra))) if chosenLabel == extraLabel =>
          choose(handleExtra())
        case (Some(choice), _) => Some(mapChoice(choice))
        case (None, _) => Option.when(outcome == MenuState.Outcome.TimedOut)(Decision.TimedOut)

    val chosen =
      if !plain then choose(if scrolled then choices.indexOf(Menus.DenyLabel) else 0)
      else
        val limit = countdown.fold("")(c => s" (auto-reject in ${Format.seconds(c.secondsLeft)})")
        val reply = freeText(styled(s"$plainPrompt$limit: ", Yellow), countdown)
        if reply.isEmpty && countdown.exists(_.expired) then Some(Decision.TimedOut)
        else Some(parsePlain(reply))
    val decision = chosen.getOrElse(Decision.Deny)
    // The menu echoes the choice and the instructions stay where they were typed; confirm
    // only what the user did not see.
    decision match
      case Decision.Revise(_) => screen.frame(write(Under + styled(s"${g.arrow} sent to the agent", Cyan) + "\n"))
      case Decision.TimedOut =>
        val leadingNewline = if plain then "\n" else ""
        val limit = countdown.fold("")(c => s" within ${Format.seconds(c.limit.toSeconds)}")
        screen.frame(write(leadingNewline + Under + styled(s"${g.arrow} auto-rejected: no answer$limit", Red) + "\n"))
      case _ if plain || chosen.isEmpty => screen.frame(write(Under + echoLabel(decision) + "\n"))
      case _ => ()
    decision

  /** A permission request: allow once, allow for the session, always allow in the project
    * (when the request names the project config to save to), deny, or
    * instructions for the agent. For network requests, offers editing/narrowing the URL patterns
    * before approving. A cancelled menu denies, so Esc is shown as deny; empty or
    * cancelled instructions return to the menu. A plain terminal reads a typed reply
    * ([[Menus.permissionReply]]). With a `countdown`, nobody answering in time rejects the
    * request as [[Decision.TimedOut]]. */
  def permission(req: PermissionRequest, countdown: Option[Countdown] = None): Decision =
    permissionAnswer(req, countdown).decision

  /** As [[permission]], also returning any user-edited network URL patterns. */
  def permissionAnswer(req: PermissionRequest, countdown: Option[Countdown] = None): PermissionDecision =
    val visibleTarget = req.saveTarget.map(Ansi.sanitizeInline)
    val always = visibleTarget.map(Menus.allowAlways)
    val originalHosts = Option.when(req.kind == "network")(req.hosts.filter(_.nonEmpty)).flatten
    val editUrls = Option.when(originalHosts.isDefined)(Menus.EditUrlsLabel)
    val choices =
      List(Menus.AllowOnce, Menus.AllowSession) ++ always ++ List(Menus.DenyLabel) ++ editUrls ++
        List(Menus.ReviseLabel)
    val alwaysHint = visibleTarget.fold("")(target => s" / [a]lways (save to $target)")
    var editedHosts: Option[List[String]] = None
    val extraChoice: Option[(String, () => Int)] = originalHosts.map: initialHosts =>
      val editIndex = choices.indexOf(Menus.EditUrlsLabel)
      Menus.EditUrlsLabel ->
        (() => {
          val current = editedHosts.getOrElse(initialHosts)
          note(s"Current: ${current.map(Ansi.sanitizeInline).mkString(", ")}")
          note("Enter comma-separated URLs or hosts (e.g. https://github.com/owner/repo). Empty keeps current.")
          freeText(Under + styled("urls> ", Cyan)) match
            case Some(text) =>
              val parsed = text.split(',').iterator.map(_.trim).filter(_.nonEmpty).toList
              if parsed.isEmpty then editIndex
              else
                editedHosts = Some(parsed)
                screen.frame(
                  write(
                    Under + styled(s"${g.arrow} targets: ${parsed.map(Ansi.sanitizeInline).mkString(", ")}", Cyan) +
                      "\n"
                  )
                )
                0
            case None => editIndex
        })
    val decision = runApproval(
      choices = choices,
      reviseNote = "Describe what to change. The current request will not be approved.",
      plainPrompt = s"Allow? [y]es once / [s]ession$alwaysHint / [n]o / type instructions",
      parsePlain = Menus.permissionReply(_, canSave = visibleTarget.isDefined),
      mapChoice = {
        case Menus.AllowOnce => Decision.AllowOnce
        case Menus.AllowSession => Decision.AllowSession
        case label if always.contains(label) => Decision.AllowAlways
        case _ => Decision.Deny
      },
      echoLabel = {
        case Decision.AllowOnce => styled(s"${g.arrow} allowed once", Green)
        case Decision.AllowSession => styled(s"${g.arrow} allowed for this session", Green)
        case Decision.AllowAlways => styled(s"${g.arrow} allowed, and saved to the project config", Green)
        case _ => styled(s"${g.arrow} denied", Red)
      },
      countdown = countdown,
      extraChoice = extraChoice,
    ):
      // The request embeds model-chosen paths and command lines: sanitize.
      val titlePrefix = s"${g.warn} Permission request: "
      val titlePrefixWidth = Screen.displayWidth(titlePrefix)
      val titleRows = TextLayout.wrap(
        Ansi.sanitizeInline(req.title),
        (width - Indent.length - titlePrefixWidth - 1).max(10),
        Indent.length + titlePrefixWidth,
      )
      titleRows.zipWithIndex.foreach: (line, idx) =>
        val lead = if idx == 0 then titlePrefix else " " * titlePrefixWidth
        write(Indent + styled(lead + line, Yellow, Bold) + "\n")
      val rows = req.details.flatMap(detail => stylePermissionDetail(Ansi.sanitize(detail)))
      rows.foreach(line => write(Under + line + "\n"))
      (titleRows.size - 1).max(0) + rows.size
    val isAllow =
      decision == Decision.AllowOnce || decision == Decision.AllowSession || decision == Decision.AllowAlways
    PermissionDecision(decision, if isAllow then editedHosts else None)

  /** Approval prompt for creating or updating a project skill, displaying its metadata and
    * full content or colored unified diff preview. Never offers session-wide approval; when
    * the preview exceeds the terminal height, warns and opens with cursor on Deny. */
  def confirmSkill(preview: SkillRequest, countdown: Option[Countdown] = None): Decision =
    val choices = List(Menus.ApproveSkill, Menus.DenyLabel, Menus.ReviseLabel)
    val heading =
      if preview.isUpdate then s"Update project skill: /${preview.name}"
      else s"Create project skill: /${preview.name}"
    runApproval(
      choices = choices,
      reviseNote = "Describe what to change. Nothing will be written yet.",
      plainPrompt = "Approve? [y]es / [n]o / type instructions",
      parsePlain = Menus.skillReply,
      mapChoice = {
        case Menus.ApproveSkill => Decision.AllowOnce
        case _ => Decision.Deny
      },
      echoLabel = {
        case Decision.AllowOnce => styled(s"${g.arrow} approved", Green)
        case _ => styled(s"${g.arrow} denied", Red)
      },
      countdown = countdown,
    ):
      write(Indent + styled(s"${g.warn} ${Ansi.sanitizeInline(heading)}", Yellow, Bold) + "\n")
      val changedFiles = preview.files.filterNot(_.action == "unchanged")
      val fileSummary = changedFiles
        .map: f =>
          f.action match
            case "create" => s"${f.relativePath} (+${f.addedLines})"
            case "update" => s"${f.relativePath} (+${f.addedLines} -${f.removedLines})"
            case "delete" => s"${f.relativePath} (deleted -${f.removedLines})"
            case _ => f.relativePath
        .mkString(", ")
      val cleanName = Ansi.sanitizeInline(preview.name)
      val invocation =
        if preview.disableModelInvocation then s"manual /$cleanName only (disable-model-invocation)"
        else s"manual /$cleanName & model catalog"
      val metaFields =
        Option.when(preview.reason.nonEmpty)("reason" -> Ansi.sanitizeInline(preview.reason)).toList ++
          List(
            "location" -> Ansi.sanitizeInline(preview.displayDir),
            "invocation" -> invocation,
            "files" -> Ansi.sanitizeInline(fileSummary),
          ) ++ preview.notes.map(n => "note" -> Ansi.sanitizeInline(n))
      val labelWidth = metaFields.map(_._1.length).maxOption.getOrElse(0) + 1
      val metaRows = metaFields.flatMap: (label, value) =>
        stylePermissionDetail(s"${(label + ":").padTo(labelWidth, ' ')} $value")
      metaRows.foreach(line => write(Under + line + "\n"))

      var totalRows = metaRows.size
      changedFiles.foreach: file =>
        val (badge, headerColor) = file.action match
          case "create" => (s"new file, +${file.addedLines}", Cyan)
          case "update" => (s"diff, +${file.addedLines} -${file.removedLines}", Cyan)
          case "delete" => (s"deleted, -${file.removedLines}", Red)
          case _ => ("unchanged", Dim)
        val headerText = s"${g.rule * 2} ${Ansi.sanitizeInline(file.relativePath)} ($badge)"
        val headerRows = TextLayout.wrap(styled(headerText, headerColor, Bold), width - 5, Under.length)
        headerRows.foreach(row => write(Under + row + "\n"))
        totalRows += headerRows.size

        file.lines.foreach: diffLine =>
          val visibleText = Ansi.sanitizeInline(diffLine.text)
          val wrapped = styleSkillDiffLine(diffLine.kind, visibleText)
          wrapped.foreach(row => write(Under + row + "\n"))
          totalRows += wrapped.size
      totalRows

  /** Style and wrap one line of a skill content/diff preview: green `+ ` for additions,
    * red `- ` for removals, dim cyan for hunk headers, and dim for context lines. */
  private def styleSkillDiffLine(kind: String, visibleText: String): List[String] =
    val (prefix, colorCodes) = kind match
      case "hunk" => ("", Seq(Cyan, Dim))
      case "added" => ("+ ", Seq(Green))
      case "removed" => ("- ", Seq(Red))
      case _ => ("  ", Seq(Dim))
    val maxCols = math.max(10, width - 5 - prefix.length)
    val chunks = TextLayout.wrap(visibleText, maxCols, Under.length + prefix.length)
    chunks.zipWithIndex.map: (chunk, idx) =>
      val lead = if idx == 0 then prefix else " " * prefix.length
      styled(lead + chunk, colorCodes*)

  /** A yes/no question from the app itself (setup, not the agent): a menu when there is a
    * terminal, a `[y/N]` line otherwise, where only `y` or `yes` means yes. Cancelling means no. */
  def confirm(question: String): Boolean =
    ask(question)
    val yes =
      if plain then
        freeText(Under + styled("[y/N]: ", Cyan)).exists: a =>
          val lower = a.lowerCase
          lower == "y" || lower == "yes"
      else menu(List(Menus.YesLabel, Menus.NoLabel), escape = "cancel").contains(Menus.YesLabel)
    if plain then
      screen.frame(write(Under + styled(s"${g.arrow} ${if yes then "yes" else "no"}", if yes then Green else Red) +
        "\n"))
    yes

  /** A secret such as an API key: the typed text is shown as `*` and never enters the
    * prompt history. `None` when empty or cancelled. */
  def secret(question: String): Option[String] =
    ask(question)
    answerField(prompt.readSecret(Under + styled("key> ", Cyan)))

  /** A line of text the app asks for in setup, such as a provider's name or address. `None`
    * when empty or cancelled. */
  def text(question: String): Option[String] =
    ask(question)
    val reply = freeText(Under + styled("> ", Cyan))
    reply.foreach(a => screen.frame(write(Under + styled(s"${g.arrow} ${Ansi.sanitize(a)}", Green) + "\n")))
    reply

  /** A question from the agent. Options render as a menu (or checkboxes when `multiple`),
    * always with a custom-answer entry; no options give a free-text line. `None` on
    * Ctrl-C/Ctrl-D. */
  def answer(question: String, options: List[String], multiple: Boolean): Option[String] =
    // The question and options are model-written: sanitize.
    ask(question)
    val cleanOptions = options.map(Ansi.sanitize)
    val answerPrompt = Under + styled("answer> ", Cyan)
    val reply =
      if cleanOptions.isEmpty || plain then
        if cleanOptions.nonEmpty then
          screen.frame:
            cleanOptions.foreach(o => write(Under + styled(s"- $o", Cyan) + "\n"))
            write(Under + styled("Choose a listed answer or type your own answer or instructions.", Dim) + "\n")
        freeText(answerPrompt)
      else if multiple then
        val labels = cleanOptions :+ Menus.AddAnswerLabel
        menus.run("", labels, multi = true, 0, Set.empty, "cancel", Under).flatMap: ids =>
          val chosen = ids.sorted.flatMap(options.lift)
          // An empty added answer keeps what was ticked.
          val added = if ids.contains(cleanOptions.size) then freeText(answerPrompt).toList else Nil
          Option.when(chosen.nonEmpty || added.nonEmpty)((chosen ++ added).mkString("; "))
      else
        val labels = cleanOptions :+ Menus.OtherLabel
        menus.run("", labels, multi = false, 0, Set.empty, "cancel", Under).flatMap(_.headOption).flatMap: i =>
          if i == cleanOptions.size then freeText(answerPrompt) else options.lift(i)
    // A single-choice menu echoes the selection itself; confirm the other outcomes.
    reply match
      case Some(a) if options.isEmpty || plain || multiple || !options.contains(a) =>
        screen.frame(write(Under + styled(s"${g.arrow} ${Ansi.sanitize(a)}", Green) + "\n"))
      case Some(_) => ()
      case None => screen.frame(write(Under + styled(s"${g.arrow} No answer", Dim) + "\n"))
    reply

  /** Wrap and style one permission detail row: dim field labels, highlight values, and
    * emphasize `note:` warnings in bold yellow so risky patterns stand out. */
  private def stylePermissionDetail(detail: String): List[String] =
    val colon = detail.indexOf(':')
    val styledDetail =
      if colon <= 0 then styled(detail, Yellow)
      else
        var valueStart = colon + 1
        while valueStart < detail.length && detail.charAt(valueStart) == ' ' do valueStart += 1
        val prefix = detail.substring(0, valueStart)
        val value = detail.substring(valueStart)
        val key = detail.substring(0, colon).trim.lowerCase
        if key == "note" then styled(prefix, Yellow, Bold) + styled(value, Yellow, Bold)
        else if key == "reason" then styled(prefix, Dim) + value
        else styled(prefix, Dim) + styled(value, Yellow)
    TextLayout.wrap(styledDetail, width - 5, Under.length)

  /** Typed text; with a `countdown`, stops once its time runs out. */
  private def freeText(promptText: String, countdown: Option[Countdown] = None): Option[String] =
    answerField(countdown.fold(prompt.readAnswer(promptText))(c => prompt.readAnswer(promptText, () => c.expired)))

  /** Read typed text with the field's keys in the footer. */
  private def answerField(read: => Option[String]): Option[String] =
    status.withHint(s"Enter send ${g.dot} Ctrl-C cancel"):
      screen.withLock(screen.flush())
      try read
      finally screen.markNewline()
