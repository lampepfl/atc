package atc.ide

import atc.{ApiReference, Debug, Models, SandboxRepl, SessionCore}
import atc.agent.{Agent, InputPredictor}
import atc.commands.{ConfigCommands, MemoryCommands, ModelCommands, SkillCommands, SlashCommand, StatusCommands}
import atc.config.{Config, ModelConfig}
import atc.host.Host
import atc.memory.MemoryStore
import atc.perms.{Policy, SessionGrant}
import atc.platform.PlatformPath
import atc.skills.{Skill, SkillManager, Skills}

import java.nio.file.Path
import java.util.Locale
import scala.util.control.NonFatal

/** Slash-command dispatch and non-turn session command handlers (permissions, skills,
  * config, memory, processes, monitors) for [[IdeSession]]. */
private[ide] final class IdeCommands(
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
  transport: IdeTransport,
  state: IdeStatePublisher,
  modelActions: IdeModelActions,
  ops: IdeCommands.SessionOps,
):
  /** Returns `false` when `/quit` ends the session. */
  def runSlashCommand(line: String, generation: Long): Boolean =
    import SlashCommand as Cmd
    SlashCommand.parse(line) match
      case Left(typed) =>
        val all = ops.refreshSkills()
        Skills.active(all).find(_.slashName == typed) match
          case Some(skill) =>
            val (_, arg) = SlashCommand.splitFirst(line)
            transport.emit(IdeProtocol.info(s"running skill ${skill.slashName}"))
            ops.runSkillTurn(skill.expand(arg), line.trim, generation)
          case None =>
            all.find(s => s.slashName == typed && !s.enabled) match
              case Some(disabled) =>
                transport.emit(IdeProtocol.error(s"Skill ${disabled.slashName} is disabled. Run /skills to enable it."))
              case None =>
                transport.emit(IdeProtocol.error(s"unknown command $typed (try /help)"))
        true
      case Right((Cmd.Quit, _)) => false
      case Right((cmd, arg)) =>
        try
          cmd match
            case Cmd.Help => showHelp()
            case Cmd.Model =>
              if arg.isEmpty then transport.emit(IdeProtocol.openPanel("models")) else modelActions.switchModel(arg, "")
            case Cmd.ClassifiedModel =>
              if arg.isEmpty then
                val cur = agent.classifiedModel.map(models.describe).getOrElse("(none)")
                transport.emit(IdeProtocol.info(s"classified model: $cur"))
              else modelActions.switchClassified(arg)
            case Cmd.Models => showModels()
            case Cmd.Providers =>
              val (sub, name) = SlashCommand.splitFirst(arg)
              if sub.isEmpty then transport.emit(IdeProtocol.openPanel("providers"))
              else if sub.equalsIgnoreCase("refresh") then modelActions.refreshModels(name)
              else transport.emit(IdeProtocol.error(s"Usage: ${cmd.usage}"))
            case Cmd.Effort =>
              if arg.isEmpty then
                val choices = ModelCommands.effortChoices(agent.model)
                if choices.isEmpty then
                  transport.emit(IdeProtocol.info(s"${agent.model.ref} does not support reasoning effort"))
                else
                  val cur = agent.model.effort.getOrElse(ModelConfig.DefaultEffort)
                  transport.emit(IdeProtocol.info(s"effort: $cur (${choices.mkString(" | ")})"))
              else modelActions.switchEffort(arg, "")
            case Cmd.Mode => modelActions.switchMode(arg)
            case Cmd.Auto | Cmd.Apply | Cmd.Discard | Cmd.Undo =>
              transport.emit(IdeProtocol.error(s"${cmd.name} is available in the terminal."))
            case Cmd.Perms => runPermsCommand(arg)
            case Cmd.Config => runConfigCommand(arg)
            case Cmd.Skills => runSkillsCommand(arg, generation)
            case Cmd.Interface =>
              val ref =
                if arg.isEmpty then ApiReference.full(policy.mode)
                else ApiReference.help(policy.mode, arg)
              val title = if arg.isEmpty then s"Sandbox API (${policy.mode.label})" else s"API: $arg"
              val lang = if ref.startsWith("No API name ") || ref == ApiReference.Unavailable then "text" else "scala"
              transport.emit(IdeProtocol.outputBlock(title, ref, lang))
            case Cmd.Run =>
              if arg.trim.isEmpty then transport.emit(IdeProtocol.info("Usage: /run <scala code>"))
              else ops.runUserScala(arg, generation)
            case Cmd.Image =>
              transport.emit(
                IdeProtocol.info(
                  "Attach images directly in the composer by pasting (Ctrl+V / Cmd+V), dragging and dropping image files, or choosing + → Attach image."
                )
              )
            case Cmd.New => ops.newSession()
            case Cmd.Reset => ops.resetRepl()
            case Cmd.Compact => ops.compact(arg, generation)
            case Cmd.Todos =>
              transport.emit(IdeProtocol.todos(host.currentTodos))
              if host.currentTodos.isEmpty then transport.emit(IdeProtocol.info("No TODO items tracked."))
              else transport.emit(IdeProtocol.info(s"${host.currentTodos.size} TODO item(s) tracked."))
            case Cmd.Title =>
              ops.setTitle(arg)
              transport.emit(IdeProtocol.info(s"title: ${ops.effectiveTitle}"))
              state.emitState()
            case Cmd.Ps => transport.emit(IdeProtocol.outputBlock("Background Processes", host.processSummary))
            case Cmd.Kill => killProcess(arg, asyncState = false)
            case Cmd.Monitors =>
              SlashCommand.words(arg) match
                case Nil => transport.emit(IdeProtocol.outputBlock("Background Monitors", host.monitorSummary))
                case sub :: rest if sub.equalsIgnoreCase("stop") =>
                  stopMonitor(rest.mkString(" "), asyncState = false)
                case _ =>
                  transport.emit(IdeProtocol.info("/monitors lists monitors; /monitors stop m<number>|all stops them"))
            case Cmd.Cost =>
              state.emitState()
              transport.emit(IdeProtocol.openPanel("cost"))
            case Cmd.Output =>
              transport.emit(
                IdeProtocol.info("Tool outputs are shown inline in the chat view (expand any tool block to inspect).")
              )
            case Cmd.Task => showTask()
            case Cmd.Memory => runMemoryCommand(arg, generation)
            case Cmd.Save => ops.saveSession(arg)
            case Cmd.Resume =>
              if arg.isEmpty then ops.listSessions(None) else ops.resumeSession(arg)
            case Cmd.Quit => ()
        catch
          case NonFatal(e) =>
            transport.emit(IdeProtocol.error(Debug.message(e)))
            Debug.trace(e)
        true

  def toggleSkill(name: String, rawSource: String, enabled: Boolean): Unit =
    withExactSkill(name, rawSource)(setSkillEnabled(_, enabled))

  def deleteSkillByName(name: String, rawSource: String): Unit =
    withExactSkill(name, rawSource)(deleteSkill)

  def revokeGrant(
    kind: Option[String],
    target: Option[String],
    access: Option[String],
    index: Option[Int],
    all: Boolean,
    asyncState: Boolean,
  ): Unit =
    val grants = policy.sessionGrants
    def revokeOne(grant: SessionGrant): Unit =
      transport.emit(IdeProtocol.success(StatusCommands.revokeGrant(policy, agent, predictor, grant)))
    if all then
      if grants.isEmpty then transport.emit(IdeProtocol.info("No session grants."))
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
        case None => transport.emit(IdeProtocol.error("Session grant not found (it may already have been revoked)."))
    if asyncState then state.scheduleEmit() else state.emitState()

  def killProcess(target: String, asyncState: Boolean): Unit =
    host.killProcess(target) match
      case Right(msg) =>
        agent.noteProcessesKilled(msg)
        transport.emit(IdeProtocol.success(msg))
      case Left(msg) => transport.emit(IdeProtocol.info(msg))
    if asyncState then state.scheduleEmit() else state.emitState()

  def stopMonitor(target: String, asyncState: Boolean): Unit =
    host.stopMonitorsByUser(target) match
      case Right(msg) =>
        agent.noteMonitorsStopped(msg)
        transport.emit(IdeProtocol.success(msg))
      case Left(msg) => transport.emit(IdeProtocol.info(msg))
    if asyncState then state.scheduleEmit() else state.emitState()

  private def showHelp(): Unit =
    val sb = StringBuilder()
    SlashCommand.helpSections(
      Skills.active(ops.cachedAllSkills),
      SlashCommand.ideCommands
    ).filter(_._2.nonEmpty).foreach: (heading, rows) =>
      sb.append(s"### $heading\n")
      rows.foreach((cmd, desc) => sb.append(s"- `$cmd` — $desc\n"))
      sb.append("\n")
    transport.emit(IdeProtocol.outputBlock("ATC Commands", sb.toString.trim, "markdown"))

  private def showModels(): Unit =
    val catalog = models.catalog
    val lines = ModelCommands.formatRows(
      catalog.models,
      agent.model.ref,
      agent.classifiedModel.map(_.ref),
      unavailable = catalog.unavailable,
    )
    transport.emit(IdeProtocol.outputBlock("Configured Models", lines.map("  " + _).mkString("\n")))

  private def runPermsCommand(arg: String): Unit =
    SlashCommand.words(arg) match
      case Nil =>
        state.emitState()
        transport.emit(IdeProtocol.openPanel("permissions"))
      case sub :: target :: Nil if sub.equalsIgnoreCase("revoke") && target.equalsIgnoreCase("all") =>
        revokeGrant(None, None, None, None, all = true, asyncState = false)
      case sub :: number :: Nil if sub.equalsIgnoreCase("revoke") =>
        revokeGrant(None, None, None, number.toIntOption, all = false, asyncState = false)
      case _ =>
        transport.emit(IdeProtocol.error("Usage: /perms [revoke <number|all>]"))

  private def runSkillsCommand(arg: String, generation: Long): Unit =
    val all = ops.refreshSkills()
    SlashCommand.words(arg) match
      case Nil =>
        state.emitState()
        transport.emit(IdeProtocol.openPanel("skills"))
      case sub :: Nil if sub.equalsIgnoreCase("list") =>
        transport.emit(IdeProtocol.outputBlock("Skills", SkillCommands.formatList(all, cwd)))
      case sub :: Nil
          if sub.equalsIgnoreCase("enable") || sub.equalsIgnoreCase("disable") || sub.equalsIgnoreCase("delete") =>
        state.emitState()
        transport.emit(IdeProtocol.openPanel("skills"))
      case sub :: target :: Nil if sub.equalsIgnoreCase("enable") =>
        SkillManager.resolveTarget(all, target) match
          case Left(err) => transport.emit(IdeProtocol.error(err))
          case Right(skill) => setSkillEnabled(skill, enabled = true)
      case sub :: target :: Nil if sub.equalsIgnoreCase("disable") =>
        SkillManager.resolveTarget(all, target) match
          case Left(err) => transport.emit(IdeProtocol.error(err))
          case Right(skill) => setSkillEnabled(skill, enabled = false)
      case sub :: target :: Nil if sub.equalsIgnoreCase("delete") =>
        SkillManager.resolveTarget(all, target) match
          case Left(err) => transport.emit(IdeProtocol.error(err))
          case Right(skill) =>
            if confirmInIde(SkillCommands.deleteQuestion(skill, cwd), "Delete", generation) then deleteSkill(skill)
            else transport.emit(IdeProtocol.info("Cancelled."))
      case _ =>
        transport.emit(IdeProtocol.error("Usage: /skills [list | enable <name> | disable <name> | delete <name>]"))

  private def confirmInIde(question: String, confirmLabel: String, generation: Long): Boolean =
    sandbox.withClockPaused:
      transport.requestPopup("ask_response", Some(generation))(id =>
        IdeProtocol.askRequest(id, question, List(confirmLabel, "Cancel"), multiple = false)
      )
        .flatMap(_.value.get("answer").flatMap(_.strOpt))
        .exists(_.trim.equalsIgnoreCase(confirmLabel))

  private def withExactSkill(name: String, rawSource: String)(op: Skill => Unit): Unit =
    val all = ops.refreshSkills()
    SkillManager.parseSource(rawSource) match
      case None => transport.emit(IdeProtocol.error(s"Unknown skill scope '$rawSource'."))
      case Some(source) =>
        SkillManager.findExact(all, name, source) match
          case None => transport.emit(IdeProtocol.error(s"Skill '/$name' (${source.label}) was not found."))
          case Some(skill) => op(skill)

  private def setSkillEnabled(skill: Skill, enabled: Boolean): Unit =
    SkillCommands.setEnabled(skill, enabled, globalDir, projectSkillsRoot) match
      case Right((true, msg)) =>
        ops.refreshSkills()
        transport.emit(IdeProtocol.success(msg))
        state.emitState()
      case Right((false, msg)) =>
        transport.emit(IdeProtocol.info(msg))
        state.emitState()
      case Left(err) => transport.emit(IdeProtocol.error(err))

  private def deleteSkill(skill: Skill): Unit =
    SkillCommands.delete(skill, globalDir, projectSkillsRoot, cwd) match
      case Right(msg) =>
        ops.refreshSkills()
        transport.emit(IdeProtocol.success(msg))
        state.emitState()
      case Left(err) => transport.emit(IdeProtocol.error(err))

  private def runConfigCommand(arg: String): Unit =
    import ConfigCommands.Setting
    SlashCommand.words(arg) match
      case Nil | "show" :: Nil =>
        transport.emit(
          IdeProtocol.outputBlock(
            "Configuration",
            ConfigCommands.formatSummary(models.configuration, startupConfig, policy.openScopeCount),
          )
        )
      case name :: rest =>
        Setting.named(name) match
          case None =>
            transport.emit(
              IdeProtocol.error(
                s"Unknown setting '$name'. /config changes ${Setting.values.map(_.key).mkString(", ")}"
              )
            )
          case Some(setting) =>
            rest match
              case Nil =>
                val cur = setting.current(models.configuration.settings)
                transport.emit(IdeProtocol.info(s"${setting.key}: $cur (${setting.choices.mkString(" | ")})"))
              case value :: scopeOpt if scopeOpt.size <= 1 =>
                setting.parse(value) match
                  case Left(problem) => transport.emit(IdeProtocol.error(problem))
                  case Right(parsed) =>
                    val scopeName = scopeOpt.headOption.getOrElse(setting.scopeNames.head).toLowerCase(Locale.ROOT)
                    val scopes = setting.scopes(models.configuration, cwd, globalPath)
                    scopes.find(_.name == scopeName) match
                      case None =>
                        transport.emit(
                          IdeProtocol.error(
                            s"'$scopeName' is not a valid scope here (${scopes.map(_.name).mkString("|")})"
                          )
                        )
                      case Some(scope) =>
                        ConfigCommands.applySetting(cwd, globalDir, models, setting, parsed, scope.path)(next =>
                          SessionCore.applyRuntimeSettings(agent, predictor, next, canPredict = true)
                        ) match
                          case Right(msg) =>
                            transport.emit(IdeProtocol.success(msg))
                            state.emitState()
                          case Left(err) => transport.emit(IdeProtocol.error(err))
              case _ =>
                transport.emit(IdeProtocol.error(setting.usage))

  private def showTask(): Unit =
    StatusCommands.formatTask(host.currentTaskNotes, host.currentTodos.size, includeTodosHint = false) match
      case Left(info) => transport.emit(IdeProtocol.info(info))
      case Right(text) => transport.emit(IdeProtocol.outputBlock("Task Notes", text))

  private def runMemoryCommand(arg: String, generation: Long): Unit =
    val trimmed = arg.trim
    if trimmed.isEmpty then
      val all = memoryStore.allForUser()
      if all.isEmpty then transport.emit(IdeProtocol.info(MemoryCommands.EmptyMessage))
      else transport.emit(IdeProtocol.outputBlock("Memories", MemoryCommands.formatList(all, policy)))
    else
      val (head, rest) = SlashCommand.splitFirst(trimmed)
      head.toLowerCase(Locale.ROOT) match
        case "list" =>
          MemoryCommands.parseOptionalScope(rest) match
            case Left(err) => transport.emit(IdeProtocol.error(err))
            case Right(scope) =>
              val entries = memoryStore.allForUser(scope)
              if entries.isEmpty then transport.emit(IdeProtocol.info(MemoryCommands.emptyMessage(scope)))
              else transport.emit(IdeProtocol.outputBlock("Memories", MemoryCommands.formatList(entries, policy)))
        case "show" =>
          if rest.isEmpty then transport.emit(IdeProtocol.error("Usage: /memory show <key>"))
          else
            MemoryCommands.lookupKey(memoryStore, rest) match
              case Right(entry) =>
                transport.emit(
                  IdeProtocol.outputBlock(s"Memory: ${entry.key}", MemoryCommands.formatEntry(entry, policy))
                )
              case Left(err) => transport.emit(IdeProtocol.error(err))
        case "search" =>
          if rest.isEmpty then transport.emit(IdeProtocol.error("Usage: /memory search <query>"))
          else
            val matches = MemoryStore.search(rest, memoryStore.allForUser())
            if matches.isEmpty then transport.emit(IdeProtocol.info(s"No memories matched '$rest'."))
            else
              transport.emit(
                IdeProtocol.outputBlock(s"Memory Search: $rest", MemoryCommands.formatList(matches, policy))
              )
        case "add" =>
          MemoryCommands.add(memoryStore, policy, rest) match
            case Right(msg) => transport.emit(IdeProtocol.success(msg))
            case Left(err) => transport.emit(IdeProtocol.error(err))
        case "delete" | "rm" | "forget" =>
          if rest.isEmpty then transport.emit(IdeProtocol.error("Usage: /memory delete <key>"))
          else
            MemoryCommands.lookupKey(memoryStore, rest) match
              case Left(err) => transport.emit(IdeProtocol.error(err))
              case Right(entry) =>
                if confirmInIde(s"Delete memory '${entry.key}'?", "Delete", generation) then
                  val (deleted, msg) = MemoryCommands.delete(memoryStore, entry.key)
                  transport.emit(if deleted then IdeProtocol.success(msg) else IdeProtocol.info(msg))
                else transport.emit(IdeProtocol.info("Cancelled."))
        case "clear" =>
          MemoryCommands.parseClearScopes(rest) match
            case Left(err) => transport.emit(IdeProtocol.error(err))
            case Right(targets) =>
              val count = targets.map(s => memoryStore.allForUser(Some(s)).size).sum
              if count == 0 then transport.emit(IdeProtocol.info("No memories to clear in that scope."))
              else
                val (label, question) = MemoryCommands.clearPrompt(targets, count)
                if confirmInIde(question, "Delete", generation) then
                  transport.emit(IdeProtocol.success(MemoryCommands.clear(memoryStore, targets, label)))
                else transport.emit(IdeProtocol.info("Cancelled."))
        case _ =>
          transport.emit(IdeProtocol.error(MemoryCommands.Usage))

private[ide] object IdeCommands:
  trait SessionOps:
    def cachedAllSkills: List[Skill]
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
