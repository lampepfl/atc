package atc

import atc.config.{Config, Configuration, KeyBindings, ModelListStore, ProjectTrust, ProviderPreset}
import atc.llm.{ChatGPTAuth, ChatModel}
import atc.platform.{Platform, PlatformPath}
import atc.platform.PlatformPath./
import atc.ui.Tui

import java.nio.file.{Files, LinkOption, Path}
import java.util.concurrent.CompletableFuture

/** Pre-session bootstrap: first-run provider setup, starter project configuration,
  * and untrusted project grant confirmation. */
object Setup:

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
  def load(args: Cli.Args, tui: Tui, globalDir: Path = Config.globalDir): Configuration =
    val interactive = args.prompt.isEmpty
    val globalPath = globalDir / "config.json"
    val globalKeysPath = globalDir / Config.KeysFile
    val bundledGlobal = firstRunOnboarding(args, tui, globalDir, globalPath, globalKeysPath, interactive)

    def loadConfig(): Configuration =
      Config.load(args.cwd, args.config, globalPath, bundledGlobal = bundledGlobal, trustProject = args.approveAll)

    for (dir, owner) <- Config.foreignProjects(args.cwd) do
      val shown = PlatformPath.display(dir / ".atc")
      tui.warn(s"Ignoring the project config in $shown: it belongs to another user ($owner).")

    // Offered whenever cwd has no `.atc/config.json` of its own and nothing
    // grants it, whatever an ancestor's project config (or the home `.atc`,
    // which the walk-up also finds) says: the new file becomes the nearest
    // project config and takes over from there.
    val withProject = offerProjectConfig(args, tui, globalDir, globalPath, interactive, loadConfig(), loadConfig)
    val configuration = confirmTrust(args, tui, globalDir, interactive, withProject, loadConfig)
    configuration.keys.warnings.foreach(tui.warn)

    // A config above the working directory governs this run without being in sight.
    Config.projectRoot(args.cwd)
      .filterNot(root => Config.samePath(root, args.cwd) || Config.samePath(root / ".atc", globalDir))
      .foreach: root =>
        tui.info(s"Project config: ${PlatformPath.display(root / ".atc")}, above this directory.")
    configuration

  private def firstRunOnboarding(
    args: Cli.Args,
    tui: Tui,
    globalDir: Path,
    globalPath: Path,
    globalKeysPath: Path,
    interactive: Boolean,
  ): Boolean =
    val globalMissing = !Files.isRegularFile(globalPath)
    // A `-c` file may define the providers itself, so only a plain start asks.
    val firstRun =
      if !globalMissing || !interactive || args.config.nonEmpty then FirstRun.Outcome.NotNow
      else
        tui.println(s"Welcome to atc. There is no configuration at ${PlatformPath.display(globalPath)} yet.")
        if tui.menusAvailable then
          // Only the user's own keys: a project's key file is not trusted yet.
          val keys = KeyBindings.load(List(globalKeysPath))
          FirstRun.run(firstRunUi(tui), ProviderPreset.all, keys, ChatModel.listModels(_, keys.names.toSet), signIn)
        else if tui.confirm("Write the starter config and key bindings there?") then
          FirstRun.Outcome.ConfigureYourself
        else FirstRun.Outcome.NotNow
    firstRun match
      case FirstRun.Outcome.ConfigureYourself =>
        val written = Config.ensureGlobal(globalPath)
        if written.nonEmpty then tui.println(s"Wrote ${written.map(PlatformPath.display).mkString(" and ")}.")
        KeyBindings.load(List(globalKeysPath)).warnings.foreach(tui.warn)
        tui.println(
          s"Add your providers and models to ${PlatformPath.display(globalPath)} and their API keys to ${PlatformPath.display(globalKeysPath)} " +
            "(or export them in the environment), then start atc again."
        )
        throw SessionCore.Exit(0)
      case ready: FirstRun.Outcome.Ready =>
        saveKeyAndModels(ready, globalDir)
        Config.writeGlobalConfig(globalPath, List(ready.provider))
        Models.rememberLast(globalDir, ready.model.ref)
        tui.success(
          s"Wrote ${PlatformPath.display(globalPath)}${
              if ready.key.isDefined then s" and ${PlatformPath.display(globalKeysPath)}" else ""
            }; " +
            s"starting with ${ready.model.ref}. /model switches models."
        )
        false
      case FirstRun.Outcome.NotNow =>
        if globalMissing then
          tui.info("Using the built-in starter config for this run (`atc --init-global` writes it).")
        globalMissing

  private def offerProjectConfig(
    args: Cli.Args,
    tui: Tui,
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
      tui.println(
        s"No configuration grants access to ${PlatformPath.display(args.cwd)}, so the agent would have to ask for every file."
      )
      val accepted =
        tui.confirm(
          "Write a starter project config to .atc/config.json here? It opens this directory to the agent, " +
            "with read-only git commands, documentation hosts and the provider's web search."
        )
      if !accepted then current
      else
        val created = ProjectTrust.initProject(args.cwd, globalDir)
          .map(p => PlatformPath.portable(args.cwd.relativize(p)))
        tui.success(
          s"Wrote ${created.mkString(" and ")}; edit .atc/config.json to change what the agent may touch here."
        )
        loadConfig()

  private def confirmTrust(
    args: Cli.Args,
    tui: Tui,
    globalDir: Path,
    interactive: Boolean,
    current: Configuration,
    loadConfig: () => Configuration,
  ): Configuration =
    ProjectTrust.pending(args.cwd, globalDir).filterNot(_ => args.approveAll) match
      case None => current
      case Some(pending) =>
        val summary = ProjectTrust.promptSummary(pending)
        val config = PlatformPath.display(summary.file)
        val state = if summary.changed then "has changed since you trusted it" else "is not yet trusted"
        def showRow(row: List[ProjectTrust.DiffPart]): Unit =
          tui.diffLine(row.map:
            case ProjectTrust.DiffPart.Plain(v) => Tui.DiffSpan.Plain(v)
            case ProjectTrust.DiffPart.Added(v) => Tui.DiffSpan.Added(v)
            case ProjectTrust.DiffPart.Removed(v) => Tui.DiffSpan.Removed(v))
        def showNotes(): Unit = summary.notes.foreach(tui.info)
        if !interactive then
          tui.warn(s"$config $state, so its extra grants are skipped for this run (pass --approve-all to apply them):")
          summary.rows.foreach(showRow)
          showNotes()
          current
        else
          tui.warn(s"The ${summary.what} $config $state. This file:")
          summary.rows.foreach(showRow)
          showNotes()
          val trustIt = "Trust it"
          val without = "Run without these grants"
          val answer =
            // The menu opens on running without them: Enter alone must not trust a config
            // the user has not read.
            if tui.menusAvailable then
              tui.choose("Trust this project's config?", List(trustIt, without, "Quit"), initial = 1)
            else Some(if tui.confirm("Trust this project's config?") then trustIt else without)
          answer match
            case Some(`trustIt`) =>
              ProjectTrust.trust(pending, globalDir)
              loadConfig()
            case Some("Quit") => throw SessionCore.Exit(0)
            case _ =>
              tui.info("Running without untrusted project grants; the agent will ask for commands and hosts as needed.")
              current

  /** Save what setting up a provider produced besides its config entry: the key
    * the user typed, and the model list fetched with it. */
  def saveKeyAndModels(ready: FirstRun.Outcome.Ready, globalDir: Path = Config.globalDir): Unit =
    val keysPath = globalDir / Config.KeysFile
    for name <- ready.provider.keyVariable; value <- ready.key do KeyBindings.bind(keysPath, name, value)
    ModelListStore.in(globalDir).save(ready.endpoint, ready.models)

  /** Sign in with a ChatGPT plan, keeping a sign-in already saved unless `again`. */
  def signIn(ui: FirstRun.Ui, again: Boolean): Boolean =
    FirstRun.signIn(ui, ChatGPTAuth.default, Platform.openBrowser, again)

  def firstRunUi(tui: Tui): FirstRun.Ui = new FirstRun.Ui:
    def choose(title: String, options: List[String]): Option[String] = tui.choose(title, options)
    def askSecret(question: String): Option[String] = tui.askSecret(question)
    override def askSecretOrWait(question: String, done: CompletableFuture[?]): Option[String] =
      tui.askSecretOrWait(question, done)
    def askText(question: String): Option[String] = tui.askText(question)
    def info(text: String): Unit = tui.info(text)
    def error(text: String): Unit = tui.error(text)
