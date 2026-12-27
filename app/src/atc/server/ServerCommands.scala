package atc.server

import atc.protocol.ServerEvent
import atc.{ApiReference, Debug, Models, SandboxRepl, SessionCore}
import atc.agent.{Agent, InputPredictor}
import atc.commands.{
  Commands,
  ConfigCommands,
  MemoryCommands,
  MenuUi,
  ModelCommands,
  SessionCommands,
  SkillCommands,
  SlashCommand,
  StatusCommands,
}
import atc.config.{Config, ModelConfig}
import atc.host.Host
import atc.memory.{MemoryStore, StoredMemory}
import atc.perms.{PermissionRequest, Policy, SessionGrant}
import atc.platform.PlatformPath
import atc.skills.{Skill, SkillManager, Skills}
import atc.ui.Format

import java.nio.file.Path
import java.util.Locale
import scala.util.control.NonFatal

/** Slash-command dispatch and non-turn session command handlers (permissions, skills,
  * config, memory, processes, monitors) for [[ServerSession]]. */
private[server] final class ServerCommands(
  cwd: Path,
  globalDir: Path,
  globalPath: Path,
  projectSkillsRoot: Path,
  startupConfig: Config,
  models: Models,
  policy: Policy,
  host: Host,
  sandbox: SandboxRepl,
  agent: Agent,
  predictor: InputPredictor,
  memoryStore: MemoryStore,
  transport: ServerTransport,
  state: StatePublisher,
  modelActions: ModelActions,
  onboarding: Onboarding,
  autoSaveFile: Path,
  approveAll: Boolean,
  terminal: Option[MenuUi],
  ops: ServerCommands.SessionOps,
):
  /** Interactive menus for terminal clients when a command is invoked without arguments;
    * editor clients use `open_panel` instead. */
  private lazy val menus: Option[ServerMenus] = terminal.map: ui =>
    ServerMenus(
      ui = ui,
      cwd = cwd,
      globalPath = globalPath,
      autoSaveFile = autoSaveFile,
      models = models,
      policy = policy,
      agent = agent,
      memoryStore = memoryStore,
      onboarding = onboarding,
      modelActions = modelActions,
      loadAllSkills = () => ops.refreshSkills(),
      actions = new ServerMenus.Actions:
        def showConfig(): Unit = ServerCommands.this.showConfig()
        def applySetting(setting: ConfigCommands.Setting, value: String, scope: String): Unit =
          changeSetting(setting, value, Some(scope))
        def revoke(grant: SessionGrant): Unit =
          revokeOne(grant)
          state.emitState()
        def grant(request: PermissionRequest, what: String): Unit =
          grantOne(request, what)
          state.emitState()
        def setSkillEnabled(skill: Skill, enabled: Boolean): Unit =
          ServerCommands.this.setSkillEnabled(skill, enabled)
        def deleteSkill(skill: Skill): Unit = ServerCommands.this.deleteSkill(skill),
    )

  /** Show a terminal menu if available, otherwise ask the client to open `panel`. */
  private def menuOrPanel(panel: String)(menu: ServerMenus => Unit): Unit = menus match
    case Some(shown) => menu(shown)
    case None =>
      state.emitState()
      transport.emit(ServerEvent.OpenPanel(panel))

  private val completionSource = Commands.CompletionSource(
    labels = () => models.catalog.labels,
    efforts = () => ModelCommands.effortChoices(agent.model),
    classifiedLabels = () => models.grantingCatalog.labels,
    scopes = () => ConfigCommands.availableScopes(models.configuration, cwd, globalPath).map(_.name),
    skillNames = () => Skills.active(ops.refreshSkills()).map(_.slashName),
    grantTargets = () => "all" :: (1 to policy.sessionGrants.size).map(_.toString).toList,
    rejectedTargets = () => "all" :: (1 to policy.rejected.size).map(_.toString).toList,
    processIds = () => "all" :: host.runningProcessIds,
    monitorIds = () => "all" :: host.runningMonitorIds,
    skillTargets = sub => SkillCommands.targetsFor(sub, ops.refreshSkills()),
    memoryTargets = MemoryCommands.targetsFor(memoryStore, _),
    providerNames = () => models.catalog.refreshable.map(_.provider),
  )

  /** Tab completion candidates for the words of a command line. */
  def complete(words: List[String]): List[String] = Commands.complete(words, completionSource)

  /** Expand the skill invoked by `line` (used when a skill is sent alongside attached images). */
  def expandSkill(line: String): Option[(Skill, String)] =
    if !SlashCommand.isCommandLine(line) then None
    else
      val (name, arg) = SlashCommand.splitFirst(line)
      Skills.active(ops.refreshSkills()).find(_.slashName == name.toLowerCase(Locale.ROOT)).map(s => s -> s.expand(arg))

  /** Returns `false` when `/quit` ends the session. */
  def runSlashCommand(line: String, generation: Long): Boolean =
    import SlashCommand as Cmd
    SlashCommand.parse(line) match
      case Left(typed) =>
        val all = ops.refreshSkills()
        Skills.active(all).find(_.slashName == typed) match
          case Some(skill) =>
            val (_, arg) = SlashCommand.splitFirst(line)
            transport.emit(ServerEvent.Info(s"running skill ${skill.slashName}"))
            ops.runSkillTurn(skill.expand(arg), line.trim, generation)
          case None =>
            all.find(s => s.slashName == typed && !s.enabled) match
              case Some(disabled) =>
                transport.emit(ServerEvent.Error(s"Skill ${disabled.slashName} is disabled. Run /skills to enable it."))
              case None =>
                transport.emit(ServerEvent.Error(s"unknown command $typed (try /help)"))
        true
      case Right((Cmd.Quit, _)) => false
      case Right((cmd, arg)) =>
        try
          cmd match
            case Cmd.Help => showHelp()
            case Cmd.Model =>
              if arg.isEmpty then menuOrPanel("models")(_.model()) else modelActions.switchModel(arg, "")
            case Cmd.ClassifiedModel =>
              if arg.isEmpty && menus.isDefined then menus.foreach(_.classifiedModel())
              else if arg.isEmpty then
                val cur = agent.classifiedModel.map(models.describe).getOrElse("(none)")
                transport.emit(ServerEvent.Info(s"classified model: $cur"))
              else modelActions.switchClassified(arg)
            case Cmd.Models => showModels()
            case Cmd.Providers =>
              val (sub, name) = SlashCommand.splitFirst(arg)
              if sub.isEmpty then menuOrPanel("providers")(_.providers())
              else if sub.equalsIgnoreCase("refresh") then
                modelActions.refreshModels(name, waitForResult = terminal.isDefined)
              else transport.emit(ServerEvent.Error(s"Usage: ${cmd.usage}"))
            case Cmd.Effort =>
              if arg.isEmpty && menus.isDefined then menus.foreach(_.effort())
              else if arg.isEmpty then
                val choices = ModelCommands.effortChoices(agent.model)
                if choices.isEmpty then
                  transport.emit(ServerEvent.Info(s"${agent.model.ref} does not support reasoning effort"))
                else
                  val cur = agent.model.effort.getOrElse(ModelConfig.DefaultEffort)
                  transport.emit(ServerEvent.Info(s"effort: $cur (${choices.mkString(" | ")})"))
              else modelActions.switchEffort(arg, "")
            case Cmd.Mode => modelActions.switchMode(arg)
            case Cmd.AutoReject => switchAutoReject(arg)
            case Cmd.Perms => runPermsCommand(arg)
            case Cmd.Config => runConfigCommand(arg)
            case Cmd.Skills => runSkillsCommand(arg, generation)
            case Cmd.Interface =>
              val ref =
                if arg.isEmpty then ApiReference.full(policy.mode)
                else ApiReference.help(policy.mode, arg)
              val title = if arg.isEmpty then s"Sandbox API (${policy.mode.label})" else s"API: $arg"
              val lang = if ref.startsWith("No API name ") || ref == ApiReference.Unavailable then "text" else "scala"
              transport.emit(ServerProtocol.outputBlock(title, ref, lang))
            case Cmd.Run =>
              if arg.trim.isEmpty then transport.emit(ServerEvent.Info("Usage: /run <scala code>"))
              else ops.runUserScala(arg, generation)
            case Cmd.Image =>
              transport.emit(
                ServerEvent.Info(
                  "Attach images directly in the composer by pasting (Ctrl+V / Cmd+V), dragging and dropping image files, or choosing + → Attach image."
                )
              )
            case Cmd.New => ops.newSession()
            case Cmd.Reset => ops.resetRepl()
            case Cmd.Compact => ops.compact(arg, generation)
            case Cmd.Todos =>
              transport.emit(ServerProtocol.todos(host.currentTodos))
              if host.currentTodos.isEmpty then transport.emit(ServerEvent.Info("No TODO items tracked."))
              else transport.emit(ServerEvent.Info(s"${Format.plural(host.currentTodos.size, "TODO item")} tracked."))
            case Cmd.Title =>
              ops.setTitle(arg)
              transport.emit(ServerEvent.Info(s"title: ${ops.effectiveTitle}"))
              if terminal.isDefined && !models.configuration.settings.terminalTitle then
                transport.emit(ServerEvent.Info("Terminal tab titles are not enabled here (see `terminalTitle`)."))
              state.emitState()
            case Cmd.Ps => transport.emit(ServerProtocol.outputBlock("Background Processes", host.processSummary))
            case Cmd.Kill => killProcess(arg, asyncState = false)
            case Cmd.Monitors =>
              SlashCommand.words(arg) match
                case Nil => transport.emit(ServerProtocol.outputBlock("Background Monitors", host.monitorSummary))
                case sub :: rest if sub.equalsIgnoreCase("stop") =>
                  stopMonitor(rest.mkString(" "), asyncState = false)
                case _ =>
                  transport.emit(ServerEvent.Info("/monitors lists monitors; /monitors stop m<number>|all stops them"))
            case Cmd.Cost =>
              state.emitState()
              transport.emit(ServerEvent.OpenPanel("cost"))
            case Cmd.Output =>
              transport.emit(
                ServerEvent.Info("Tool outputs are shown inline in the chat view (expand any tool block to inspect).")
              )
            case Cmd.Task => showTask()
            case Cmd.Memory => runMemoryCommand(arg, generation)
            case Cmd.Save => ops.saveSession(arg)
            case Cmd.Resume =>
              if arg.nonEmpty then ops.resumeSession(arg)
              else
                menus match
                  case Some(shown) => shown.savedSession().foreach(ops.resumeSessionPath)
                  case None => ops.listSessions(None)
            case Cmd.Quit => ()
        catch
          case NonFatal(e) =>
            transport.emit(ServerEvent.Error(Debug.message(e)))
            Debug.trace(e)
        true

  def toggleSkill(name: String, rawSource: String, enabled: Boolean): Unit =
    withExactSkill(name, rawSource)(setSkillEnabled(_, enabled))

  def deleteSkillByName(name: String, rawSource: String): Unit =
    withExactSkill(name, rawSource)(deleteSkill)

  private def revokeOne(grant: SessionGrant): Unit =
    transport.emit(ServerEvent.Success(StatusCommands.revokeGrant(policy, agent, predictor, grant)))

  def revokeGrant(
    kind: Option[String],
    target: Option[String],
    access: Option[String],
    index: Option[Int],
    all: Boolean,
    asyncState: Boolean,
  ): Unit =
    val grants = policy.sessionGrants
    if all then
      if grants.isEmpty then transport.emit(ServerEvent.Info("No session grants."))
      else grants.foreach(revokeOne)
    else
      val matched: Option[SessionGrant] = (kind.map(_.trim.toLowerCase(Locale.ROOT)), target) match
        case (Some("file"), Some(t)) =>
          val wantedAccess = access.map(_.trim.toLowerCase(Locale.ROOT))
          grants.collectFirst:
            case g @ SessionGrant.File(path, acc)
                if PlatformPath.portable(path) == t && wantedAccess.forall(_ == acc.label) => g
        case (Some("memory"), Some(t)) =>
          val wantedAccess = access.map(_.trim.toLowerCase(Locale.ROOT))
          grants.collectFirst:
            case g @ SessionGrant.Memory(ns, acc) if ns == t && wantedAccess.forall(_ == acc.label) => g
        case (Some("command"), Some(t)) =>
          grants.collectFirst { case g @ SessionGrant.Command(pat) if pat == t => g }
        case (Some("host"), Some(t)) =>
          grants.collectFirst { case g @ SessionGrant.Host(pat) if pat == t => g }
        case _ => index.flatMap(n => grants.lift(n - 1))
      matched match
        case Some(grant) => revokeOne(grant)
        case None => transport.emit(ServerEvent.Error("Session grant not found (it may already have been revoked)."))
    if asyncState then state.scheduleEmit() else state.emitState()

  def killProcess(target: String, asyncState: Boolean): Unit =
    host.killProcess(target) match
      case Right(msg) =>
        agent.noteProcessesKilled(msg)
        transport.emit(ServerEvent.Success(msg))
      case Left(msg) => transport.emit(ServerEvent.Info(msg))
    if asyncState then state.scheduleEmit() else state.emitState()

  def stopMonitor(target: String, asyncState: Boolean): Unit =
    host.stopMonitorsByUser(target) match
      case Right(msg) =>
        agent.noteMonitorsStopped(msg)
        transport.emit(ServerEvent.Success(msg))
      case Left(msg) => transport.emit(ServerEvent.Info(msg))
    if asyncState then state.scheduleEmit() else state.emitState()

  private def showHelp(): Unit =
    val sb = StringBuilder()
    val skills = Skills.active(ops.refreshSkills()).map(s => s.usage -> s.helpDescription)
    val commands = if terminal.isDefined then SlashCommand.values.toList else SlashCommand.panelCommands
    SlashCommand.helpSections(skills, commands).filter(_._2.nonEmpty).foreach: (heading, rows) =>
      sb.append(s"### $heading\n")
      rows.foreach((cmd, desc) => sb.append(s"- `$cmd` — $desc\n"))
      sb.append("\n")
    transport.emit(ServerProtocol.outputBlock("ATC Commands", sb.toString.trim, "markdown"))

  private def switchAutoReject(arg: String): Unit =
    if terminal.isEmpty then
      transport.emit(ServerEvent.Error(s"${SlashCommand.AutoReject.name} is available in the terminal."))
    else
      SessionCommands.parseAutoRejectArg(arg, policy.autoReject) match
        case Left(err) => transport.emit(ServerEvent.Error(err))
        case Right(Some(_)) if approveAll =>
          transport.emit(ServerEvent.Error("Cannot enable /auto-reject while --approve-all is active."))
        case Right(next) =>
          if next != policy.autoReject then
            predictor.invalidate()
            policy.autoReject = next
            agent.noteAutoRejectSwitched(next)
            state.emitState()
          transport.emit(ServerEvent.Success(next match
            case Some(0) => "auto-reject on: permission requests are rejected without asking"
            case Some(n) => s"auto-reject on: unanswered permission requests are rejected after ${Format.seconds(n)}"
            case None => "auto-reject off: permission requests wait for your answer"))

  private def grantOne(request: PermissionRequest, what: String): Unit =
    if policy.grant(request) then
      predictor.invalidate()
      agent.notePermissionGranted(what)
      transport.emit(ServerEvent.Success(s"Allowed $what for the rest of the session."))
    else transport.emit(ServerEvent.Warn(s"Cannot grant $what in ${policy.mode.label} mode."))

  private def listRejected(): Unit =
    val rejected = policy.rejected
    if rejected.isEmpty then transport.emit(ServerEvent.Info("No auto-rejected requests."))
    else
      val lines = rejected.zipWithIndex.map((entry, index) => s"  ${index + 1}. ${entry._2}")
      transport.emit(ServerEvent.Info(("Auto-rejected requests (/perms grant <number|all>):" :: lines).mkString("\n")))

  private def showModels(): Unit =
    val catalog = models.catalog
    val lines = ModelCommands.formatRows(
      catalog.models,
      agent.model.ref,
      agent.classifiedModel.map(_.ref),
      unavailable = catalog.unavailable,
    )
    transport.emit(ServerProtocol.outputBlock("Configured Models", lines.map("  " + _).mkString("\n")))

  private def runPermsCommand(arg: String): Unit =
    val rejected = policy.rejected
    SlashCommand.words(arg) match
      case Nil =>
        if rejected.nonEmpty then listRejected()
        state.emitState()
        transport.emit(ServerEvent.OpenPanel("permissions"))
      case sub :: target :: Nil if sub.equalsIgnoreCase("grant") && target.equalsIgnoreCase("all") =>
        if rejected.isEmpty then listRejected()
        else
          rejected.foreach((request, what) => grantOne(request, what))
          state.emitState()
      case sub :: number :: Nil if sub.equalsIgnoreCase("grant") =>
        number.toIntOption.flatMap(n => rejected.lift(n - 1)) match
          case Some((request, what)) =>
            grantOne(request, what)
            state.emitState()
          case None =>
            transport.emit(ServerEvent.Error("Unknown request number. Run /perms to list rejected requests."))
      case sub :: Nil if sub.equalsIgnoreCase("grant") =>
        menus match
          case Some(shown) => shown.grantRejected()
          case None => listRejected()
      case sub :: target :: Nil if sub.equalsIgnoreCase("revoke") && target.equalsIgnoreCase("all") =>
        revokeGrant(None, None, None, None, all = true, asyncState = false)
      case sub :: Nil if sub.equalsIgnoreCase("revoke") =>
        menus match
          case Some(shown) => shown.revokeGrant()
          case None =>
            val grants = policy.sessionGrants
            if grants.isEmpty then transport.emit(ServerEvent.Info("No session grants."))
            else
              val lines = grants.zipWithIndex.map((g, i) => s"  ${i + 1}. ${g.describe}")
              transport.emit(ServerEvent.Info(("Session grants (/perms revoke <number|all>):" :: lines).mkString("\n")))
      case sub :: number :: Nil if sub.equalsIgnoreCase("revoke") =>
        number.toIntOption match
          case Some(n) => revokeGrant(None, None, None, Some(n), all = false, asyncState = false)
          case None =>
            transport.emit(ServerEvent.Error("Unknown grant number. Run /perms to list session grants."))
      case _ =>
        transport.emit(ServerEvent.Error(s"Usage: ${SlashCommand.Perms.usage}"))

  private def runSkillsCommand(arg: String, generation: Long): Unit =
    SlashCommand.words(arg) match
      case Nil =>
        if menus.isEmpty then ops.refreshSkills()
        menuOrPanel("skills")(_.skills())
      case sub :: Nil if sub.equalsIgnoreCase("list") =>
        val all = ops.refreshSkills()
        transport.emit(ServerProtocol.outputBlock("Skills", SkillCommands.formatList(all, cwd)))
      case sub :: Nil
          if sub.equalsIgnoreCase("enable") || sub.equalsIgnoreCase("disable") || sub.equalsIgnoreCase("delete") =>
        if menus.isEmpty then ops.refreshSkills()
        menuOrPanel("skills"): shown =>
          shown.pickSkill(sub).foreach: skill =>
            if sub.equalsIgnoreCase("delete") then confirmAndDelete(skill, generation)
            else setSkillEnabled(skill, enabled = sub.equalsIgnoreCase("enable"))
      case sub :: target :: Nil if sub.equalsIgnoreCase("enable") =>
        SkillManager.resolveTarget(ops.refreshSkills(), target) match
          case Left(err) => transport.emit(ServerEvent.Error(err))
          case Right(skill) => setSkillEnabled(skill, enabled = true)
      case sub :: target :: Nil if sub.equalsIgnoreCase("disable") =>
        SkillManager.resolveTarget(ops.refreshSkills(), target) match
          case Left(err) => transport.emit(ServerEvent.Error(err))
          case Right(skill) => setSkillEnabled(skill, enabled = false)
      case sub :: target :: Nil if sub.equalsIgnoreCase("delete") =>
        SkillManager.resolveTarget(ops.refreshSkills(), target) match
          case Left(err) => transport.emit(ServerEvent.Error(err))
          case Right(skill) => confirmAndDelete(skill, generation)
      case _ =>
        transport.emit(ServerEvent.Error("Usage: /skills [list | enable <name> | disable <name> | delete <name>]"))

  private def confirmAndDelete(skill: Skill, generation: Long): Unit =
    if confirmWithUser(SkillCommands.deleteQuestion(skill, cwd), "Delete", generation) then deleteSkill(skill)
    else transport.emit(ServerEvent.Info("Cancelled."))

  private def confirmWithUser(question: String, confirmLabel: String, generation: Long): Boolean =
    terminal match
      case Some(ui) => ui.confirm(question)
      case None =>
        transport.requestPopup("ask_response", Some(generation))(id =>
          ServerProtocol.askRequest(id, question, List(confirmLabel, "Cancel"), multiple = false)
        )
          .flatMap(_.value.get("answer").flatMap(_.strOpt))
          .exists(_.trim.equalsIgnoreCase(confirmLabel))

  private def withExactSkill(name: String, rawSource: String)(op: Skill => Unit): Unit =
    val all = ops.refreshSkills()
    SkillManager.parseSource(rawSource) match
      case None => transport.emit(ServerEvent.Error(s"Unknown skill scope '$rawSource'."))
      case Some(source) =>
        SkillManager.findExact(all, name, source) match
          case None => transport.emit(ServerEvent.Error(s"Skill '/$name' (${source.label}) was not found."))
          case Some(skill) => op(skill)

  private def setSkillEnabled(skill: Skill, enabled: Boolean): Unit =
    SkillCommands.setEnabled(skill, enabled, globalDir, projectSkillsRoot) match
      case Right((true, msg)) =>
        ops.refreshSkills()
        transport.emit(ServerEvent.Success(msg))
        state.emitState()
      case Right((false, msg)) =>
        transport.emit(ServerEvent.Info(msg))
        state.emitState()
      case Left(err) => transport.emit(ServerEvent.Error(err))

  private def deleteSkill(skill: Skill): Unit =
    SkillCommands.delete(skill, globalDir, projectSkillsRoot, cwd) match
      case Right(msg) =>
        ops.refreshSkills()
        transport.emit(ServerEvent.Success(msg))
        state.emitState()
      case Left(err) => transport.emit(ServerEvent.Error(err))

  private def showConfig(): Unit =
    val summary = ConfigCommands.formatSummary(models.configuration, startupConfig, policy.openScopeCount)
    transport.emit(ServerProtocol.outputBlock("Configuration", summary))

  private def runConfigCommand(arg: String): Unit =
    import ConfigCommands.Setting
    SlashCommand.words(arg) match
      case Nil => menus.fold(showConfig())(_.settings())
      case sub :: Nil if sub.equalsIgnoreCase("show") => showConfig()
      case name :: rest =>
        Setting.named(name) match
          case None =>
            transport.emit(
              ServerEvent.Error(
                s"Unknown setting '$name'. /config changes ${Setting.values.map(_.key).mkString(", ")}"
              )
            )
          case Some(setting) =>
            rest match
              case Nil if menus.isDefined => menus.foreach(_.setting(setting))
              case Nil =>
                val cur = setting.current(models.configuration.settings)
                transport.emit(ServerEvent.Info(s"${setting.key}: $cur (${setting.choices.mkString(" | ")})"))
              case value :: Nil => changeSetting(setting, value, None)
              case value :: scope :: Nil => changeSetting(setting, value, Some(scope))
              case _ => transport.emit(ServerEvent.Error(setting.usage))

  /** Update `setting` in `scope`, prompting for a scope (or using the first available) if omitted. */
  private def changeSetting(setting: ConfigCommands.Setting, value: String, scope: Option[String]): Unit =
    setting.parse(value) match
      case Left(problem) => transport.emit(ServerEvent.Error(problem))
      case Right(parsed) =>
        val scopes = setting.scopes(models.configuration, cwd, globalPath)
        val named = scope.map(_.toLowerCase(Locale.ROOT)).orElse:
          menus.fold(scopes.headOption.map(_.name))(_.settingScope(setting, value.trim))
        named.foreach: scopeName =>
          scopes.find(_.name == scopeName) match
            case None =>
              transport.emit(
                ServerEvent.Error(s"'$scopeName' is not a valid scope here (${scopes.map(_.name).mkString("|")})")
              )
            case Some(target) =>
              ConfigCommands.applySetting(cwd, globalDir, models, setting, parsed, target.path)(next =>
                SessionCore.applyRuntimeSettings(agent, predictor, next, canPredict = ops.canPredict)
              ) match
                case Right(msg) =>
                  transport.emit(ServerEvent.Success(msg))
                  state.emitState()
                case Left(err) => transport.emit(ServerEvent.Error(err))

  private def showTask(): Unit =
    StatusCommands.formatTask(
      host.currentTaskNotes,
      host.currentTodos.size,
      includeTodosHint = terminal.isDefined
    ) match
      case Left(info) => transport.emit(ServerEvent.Info(info))
      case Right(text) => transport.emit(ServerProtocol.outputBlock("Task Notes", text))

  private def runMemoryCommand(arg: String, generation: Long): Unit =
    val trimmed = arg.trim
    if trimmed.isEmpty then
      menus match
        case Some(shown) => shown.memories()
        case None =>
          val all = memoryStore.allForUser()
          if all.isEmpty then transport.emit(ServerEvent.Info(MemoryCommands.EmptyMessage))
          else transport.emit(ServerProtocol.outputBlock("Memories", MemoryCommands.formatList(all, policy)))
    else
      val (head, rest) = SlashCommand.splitFirst(trimmed)
      head.toLowerCase(Locale.ROOT) match
        case "list" =>
          MemoryCommands.parseOptionalScope(rest) match
            case Left(err) => transport.emit(ServerEvent.Error(err))
            case Right(scope) =>
              val entries = memoryStore.allForUser(scope)
              if entries.isEmpty then transport.emit(ServerEvent.Info(MemoryCommands.emptyMessage(scope)))
              else transport.emit(ServerProtocol.outputBlock("Memories", MemoryCommands.formatList(entries, policy)))
        case "show" =>
          memoryNamed(rest, "show", "Inspect a memory").foreach: entry =>
            transport.emit(
              ServerProtocol.outputBlock(s"Memory: ${entry.key}", MemoryCommands.formatEntry(entry, policy))
            )
        case "search" =>
          if rest.isEmpty then transport.emit(ServerEvent.Error("Usage: /memory search <query>"))
          else
            val matches = MemoryStore.search(rest, memoryStore.allForUser())
            if matches.isEmpty then transport.emit(ServerEvent.Info(s"No memories matched '$rest'."))
            else
              transport.emit(
                ServerProtocol.outputBlock(s"Memory Search: $rest", MemoryCommands.formatList(matches, policy))
              )
        case "add" =>
          MemoryCommands.add(memoryStore, policy, rest) match
            case Right(msg) => transport.emit(ServerEvent.Success(msg))
            case Left(err) => transport.emit(ServerEvent.Error(err))
        case "delete" | "rm" | "forget" =>
          memoryNamed(rest, "delete", "Delete a memory").foreach: entry =>
            if confirmWithUser(s"Delete memory '${entry.key}'?", "Delete", generation) then
              val (deleted, msg) = MemoryCommands.delete(memoryStore, entry.key)
              transport.emit(if deleted then ServerEvent.Success(msg) else ServerEvent.Info(msg))
            else transport.emit(ServerEvent.Info("Cancelled."))
        case "clear" =>
          MemoryCommands.parseClearScopes(rest) match
            case Left(err) => transport.emit(ServerEvent.Error(err))
            case Right(targets) =>
              val count = targets.map(s => memoryStore.allForUser(Some(s)).size).sum
              if count == 0 then transport.emit(ServerEvent.Info("No memories to clear in that scope."))
              else
                val (label, question) = MemoryCommands.clearPrompt(targets, count)
                if confirmWithUser(question, "Delete", generation) then
                  transport.emit(ServerEvent.Success(MemoryCommands.clear(memoryStore, targets, label)))
                else transport.emit(ServerEvent.Info("Cancelled."))
        case _ =>
          transport.emit(ServerEvent.Error(MemoryCommands.Usage))

  /** Look up memory by `key`, or open a picker titled `title` when `key` is omitted on a terminal client. */
  private def memoryNamed(key: String, sub: String, title: String): Option[StoredMemory] =
    if key.isEmpty && menus.isDefined then menus.flatMap(_.pickMemory(title))
    else
      val found =
        if key.isEmpty then Left(s"Usage: /memory $sub <key>") else MemoryCommands.lookupKey(memoryStore, key)
      found.left.foreach(why => transport.emit(ServerEvent.Error(why)))
      found.toOption

private[server] object ServerCommands:
  trait SessionOps:
    def cachedAllSkills: List[Skill]
    def canPredict: Boolean
    def refreshSkills(): List[Skill]
    def effectiveTitle: String
    def setTitle(title: String): Unit
    def runSkillTurn(prompt: String, displayInput: String, generation: Long): Unit
    def runUserScala(code: String, generation: Long): Unit
    def newSession(): Unit
    def resetRepl(): Unit
    def compact(instructions: String, generation: Long): Unit
    def saveSession(arg: String): Unit
    def listSessions(requestId: Option[String]): Unit
    def resumeSession(arg: String): Unit
    def resumeSessionPath(path: Path): Unit
