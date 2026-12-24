package atc

import atc.config.{Config, Configuration, KeyBindings, ModelListStore, ProjectTrust, ProviderPreset}
import atc.llm.{ChatGPTAuth, ChatModel}
import atc.perms.PermissionRequest
import atc.platform.{Platform, PlatformPath}
import atc.platform.PlatformPath./
import atc.commands.MenuUi

import java.nio.file.{Files, LinkOption, Path}

/** Pre-session bootstrap: first-run provider setup, starter project configuration,
  * and untrusted project grant confirmation. */
object Setup:
  /** UI callbacks for setup menus and project-trust prompts. */
  private[atc] trait Ui extends MenuUi:
    /** Returns `"trust"`, `"quit"`, or another value (or `None`) to run without the grants. */
    def askTrust(summary: ProjectTrust.PromptSummary): Option[String]

  /** Load configuration layers, prompting to create missing files or trust project
    * grants when running interactively. Nothing is written or prompted in `-p` mode:
    *
    *  - Missing `~/.atc/config.json`: invokes [[FirstRun]] to configure one provider
    *    or write starter files for manual editing; declining (or `-p`) falls back to
    *    the bundled template.
    *  - Unreachable working directory without `.atc/config.json`: offers to initialize
    *    a starter project configuration and applies it immediately.
    *  - Untrusted project grants (commands, hosts, env overrides, classified model,
    *    web search, or key files via [[ProjectTrust]]): prompts to trust, run without
    *    those grants, or exit. Non-interactive runs omit them unless `--approve-all` is set.
    *
    * Throws [[SessionCore.Exit]] when the user opts to edit the starter config manually or quit. */
  def load(
    args: Cli.Args,
    ui: Ui,
    globalDir: Path = Config.globalDir,
    auth: ChatGPTAuth = ChatGPTAuth.default,
  ): Configuration =
    val interactive = args.prompt.isEmpty
    val globalPath = globalDir / "config.json"
    val globalKeysPath = globalDir / Config.KeysFile
    val bundledGlobal = firstRunOnboarding(args, ui, globalDir, globalPath, globalKeysPath, interactive, auth)

    def loadConfig(): Configuration =
      Config.load(args.cwd, args.config, globalPath, bundledGlobal = bundledGlobal, trustProject = args.approveAll)

    for (dir, owner) <- Config.foreignProjects(args.cwd) do
      val shown = PlatformPath.display(dir / ".atc")
      ui.warn(s"Ignoring the project config in $shown: it belongs to another user ($owner).")

    // Offered whenever cwd has no `.atc/config.json` of its own and nothing
    // grants it, whatever an ancestor's project config (or the home `.atc`,
    // which the walk-up also finds) says: the new file becomes the nearest
    // project config and takes over from there.
    val withProject = offerProjectConfig(args, ui, globalDir, globalPath, interactive, loadConfig(), loadConfig)
    val configuration = confirmTrust(args, ui, globalDir, interactive, withProject, loadConfig)
    configuration.keys.warnings.foreach(ui.warn)

    // A config above the working directory governs this run without being in sight.
    Config.projectRoot(args.cwd)
      .filterNot(root => Config.samePath(root, args.cwd) || Config.samePath(root / ".atc", globalDir))
      .foreach: root =>
        ui.info(s"Project config: ${PlatformPath.display(root / ".atc")}, above this directory.")
    configuration

  private def firstRunOnboarding(
    args: Cli.Args,
    ui: Ui,
    globalDir: Path,
    globalPath: Path,
    globalKeysPath: Path,
    interactive: Boolean,
    auth: ChatGPTAuth,
  ): Boolean =
    val globalMissing = !Files.isRegularFile(globalPath)
    // A `-c` file may define the providers itself, so only a plain start asks.
    val firstRun =
      if !globalMissing || !interactive || args.config.nonEmpty then FirstRun.Outcome.NotNow
      else
        ui.println(s"Welcome to atc. There is no configuration at ${PlatformPath.display(globalPath)} yet.")
        if ui.menusAvailable then
          // Only the user's own keys: a project's key file is not trusted yet.
          val keys = KeyBindings.load(List(globalKeysPath))
          FirstRun.run(ui, ProviderPreset.all, keys, ChatModel.listModels(_, keys.names.toSet), signIn(_, _, auth))
        else if ui.confirm("Write the starter config and key bindings there?") then
          FirstRun.Outcome.ConfigureYourself
        else FirstRun.Outcome.NotNow
    firstRun match
      case FirstRun.Outcome.ConfigureYourself =>
        val written = Config.ensureGlobal(globalPath)
        if written.nonEmpty then ui.println(s"Wrote ${written.map(PlatformPath.display).mkString(" and ")}.")
        KeyBindings.load(List(globalKeysPath)).warnings.foreach(ui.warn)
        ui.println(
          s"Add your providers and models to ${PlatformPath.display(globalPath)} and their API keys to ${PlatformPath.display(globalKeysPath)} " +
            "(or export them in the environment), then start atc again."
        )
        throw SessionCore.Exit(0)
      case ready: FirstRun.Outcome.Ready =>
        saveKeyAndModels(ready, globalDir)
        Config.writeGlobalConfig(globalPath, List(ready.provider))
        Models.rememberLast(globalDir, ready.model.ref)
        ui.success(
          s"Wrote ${PlatformPath.display(globalPath)}${
              if ready.key.isDefined then s" and ${PlatformPath.display(globalKeysPath)}" else ""
            }; " +
            s"starting with ${ready.model.ref}. /model switches models."
        )
        false
      case FirstRun.Outcome.NotNow =>
        if globalMissing then
          ui.info("Using the built-in starter config for this run (`atc --init-global` writes it).")
        globalMissing

  private def offerProjectConfig(
    args: Cli.Args,
    ui: Ui,
    globalDir: Path,
    globalPath: Path,
    interactive: Boolean,
    current: Configuration,
    loadConfig: () => Configuration,
  ): Configuration =
    val project = Config.projectPath(args.cwd)
    // In the home directory `.atc/config.json` is the global config, which only `--init-global` writes.
    val shouldOffer = interactive && !SessionCore.cwdReadableFor(current, args.cwd) &&
      !Files.exists(project, LinkOption.NOFOLLOW_LINKS) && !Config.samePath(project, globalPath)
    if !shouldOffer then current
    else
      ui.println(
        s"No configuration grants access to ${PlatformPath.display(args.cwd)}, so the agent would have to ask for every file."
      )
      val accepted =
        ui.confirm(
          "Write a starter project config to .atc/config.json here? It opens this directory to the agent, " +
            "with read-only git commands, documentation hosts and the provider's web search."
        )
      if !accepted then current
      else
        val created = ProjectTrust.initProject(args.cwd, globalDir)
          .map(p => PlatformPath.portable(args.cwd.relativize(p)))
        ui.success(
          s"Wrote ${created.mkString(" and ")}; edit .atc/config.json to change what the agent may touch here."
        )
        loadConfig()

  private def confirmTrust(
    args: Cli.Args,
    ui: Ui,
    globalDir: Path,
    interactive: Boolean,
    current: Configuration,
    loadConfig: () => Configuration,
  ): Configuration =
    ProjectTrust.pending(args.cwd, globalDir).filterNot(_ => args.approveAll) match
      case None => current
      case Some(pending) =>
        val summary = ProjectTrust.promptSummary(pending)
        if !interactive then
          val state = if summary.changed then "has changed since you trusted it" else "is not yet trusted"
          val config = PlatformPath.display(summary.file)
          ui.warn(s"$config $state, so its extra grants are skipped for this run (pass --approve-all to apply them):")
          summary.rows.foreach(row => ui.println("  " + row.map(part => PermissionRequest.visible(part.text)).mkString))
          summary.notes.foreach(ui.info)
          current
        else
          ui.askTrust(summary) match
            case Some("trust") =>
              ProjectTrust.trust(pending, globalDir)
              loadConfig()
            case Some("quit") => throw SessionCore.Exit(0)
            case _ =>
              ui.info("Running without untrusted project grants; the agent will ask for commands and hosts as needed.")
              current

  /** Save auxiliary artifacts produced during provider setup: any bound API key
    * and the fetched model list. */
  def saveKeyAndModels(ready: FirstRun.Outcome.Ready, globalDir: Path = Config.globalDir): Unit =
    val keysPath = globalDir / Config.KeysFile
    for name <- ready.provider.keyVariable; value <- ready.key do KeyBindings.bind(keysPath, name, value)
    ModelListStore.in(globalDir).save(ready.endpoint, ready.models)

  /** Sign in with a ChatGPT account, reusing an existing sign-in unless `again` is true. */
  def signIn(ui: FirstRun.Ui, again: Boolean, auth: ChatGPTAuth = ChatGPTAuth.default): Boolean =
    FirstRun.signIn(ui, auth, Platform.openBrowser, again)
