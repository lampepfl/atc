package atc

import atc.config.{Config, Configuration, KeyBindings, ModelListStore, ProjectTrust, ProviderPreset}
import atc.llm.{ChatGPTAuth, ChatModel}
import atc.perms.{Decision, Policy, ScopeId}
import atc.platform.{Platform, PlatformPath}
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
    * Throws [[App.Exit]] when the user opts to edit the starter config manually or quit. */
  def load(args: Cli.Args, tui: Tui): Configuration =
    val interactive = args.prompt.isEmpty
    val global = Config.globalPath
    val globalMissing = !Files.isRegularFile(global)
    // A `-c` file may define the providers itself, so only a plain start asks.
    val firstRun =
      if !globalMissing || !interactive || args.config.nonEmpty then FirstRun.Outcome.NotNow
      else
        tui.println(s"Welcome to atc. There is no configuration at ${PlatformPath.display(global)} yet.")
        if tui.menusAvailable then
          // Only the user's own keys: a project's key file is not trusted yet.
          val keys = KeyBindings.load(List(Config.globalKeysPath))
          FirstRun.run(firstRunUi(tui), ProviderPreset.all, keys, ChatModel.listModels, signIn)
        else if tui.confirm("Write the starting config and key bindings there?") then
          FirstRun.Outcome.ConfigureYourself
        else FirstRun.Outcome.NotNow
    firstRun match
      case FirstRun.Outcome.ConfigureYourself =>
        val written = Config.ensureGlobal()
        if written.nonEmpty then tui.println(s"Wrote ${written.map(PlatformPath.display).mkString(" and ")}.")
        tui.println(
          s"Add your providers and models to ${PlatformPath.display(global)} and their API keys to ${PlatformPath.display(Config.globalKeysPath)} " +
            "(or export them in the environment), then start atc again."
        )
        throw App.Exit(0)
      case ready: FirstRun.Outcome.Ready =>
        saveKeyAndModels(ready)
        Config.writeGlobalConfig(global, List(ready.provider))
        Models.rememberLast(Config.globalDir, ready.model.ref)
        tui.success(
          s"Wrote ${PlatformPath.display(global)}${
              if ready.key.isDefined then s" and ${PlatformPath.display(Config.globalKeysPath)}" else ""
            }; " +
            s"starting with ${ready.model.ref}. /model switches models."
        )
      case FirstRun.Outcome.NotNow =>
        if globalMissing then
          tui.info("Using the built-in starting config for this run (`atc --init-global` writes it).")
    val bundledGlobal = globalMissing && firstRun == FirstRun.Outcome.NotNow

    def cwdReadable(c: Configuration): Boolean =
      Policy(c.fileRules(args.cwd), Nil, Nil, _ => Decision.Deny)
        .effective(ScopeId.Base, PlatformPath.canonical(args.cwd)).canRead

    def offerProjectConfig(current: Configuration): Configuration =
      val project = Config.projectPath(args.cwd)
      // In the home directory `.atc/config.json` is the global config, which only `--init-global` writes.
      val shouldOffer = interactive && !cwdReadable(current) && !Files.exists(project, LinkOption.NOFOLLOW_LINKS) &&
        !Config.samePath(project, global)
      if !shouldOffer then current
      else
        tui.println(
          s"No configuration grants access to ${PlatformPath.display(args.cwd)}, so the agent would have to ask for every file."
        )
        val accepted =
          tui.confirm(
            "Write a starting project config to .atc/config.json here? It opens this directory to the agent, " +
              "with read-only git commands, documentation hosts and the provider's web search."
          )
        if !accepted then current
        else
          val created = ProjectTrust.initProject(args.cwd, Config.globalDir)
            .map(p => PlatformPath.portable(args.cwd.relativize(p)))
          tui.success(
            s"Wrote ${created.mkString(" and ")}; edit .atc/config.json to change what the agent may touch here."
          )
          load()

    def confirmTrust(current: Configuration): Configuration =
      ProjectTrust.pending(args.cwd, Config.globalDir).filterNot(_ => args.approveAll) match
        case None => current
        case Some(pending) =>
          // A project may ship a key file alone: then that is the file to name.
          val (what, file) =
            if Files.isRegularFile(Config.projectPath(pending.root)) then
              "project config" -> Config.projectPath(pending.root)
            else "project key file" -> Config.keysPath(pending.root)
          val config = PlatformPath.display(file)
          val state = if pending.changed then "has changed since you trusted it" else "is not one you have trusted"
          val rows = pending.diff
          val hasVisibleDiff = rows.exists(_.exists { case _: ProjectTrust.DiffPart.Plain => false; case _ => true })
          def showRow(row: List[ProjectTrust.DiffPart]): Unit =
            tui.diffLine(row.map:
              case ProjectTrust.DiffPart.Plain(v) => Tui.DiffSpan.Plain(v)
              case ProjectTrust.DiffPart.Added(v) => Tui.DiffSpan.Added(v)
              case ProjectTrust.DiffPart.Removed(v) => Tui.DiffSpan.Removed(v))
          def showNote(): Unit =
            if pending.changed && pending.previous.isEmpty then
              tui.info("The previous approval did not record individual grants; showing all current grants.")
            else if pending.changed && !hasVisibleDiff then
              tui.info("The listed grants are unchanged; a key value or classified-model provider setting changed.")
            else if pending.changed &&
              (pending.grants.keys.nonEmpty || pending.grants.classifiedModel.isDefined ||
                pending.previous.exists(p => p.keys.nonEmpty || p.classifiedModel.isDefined))
            then
              tui.info("Key values and classified-model provider settings are not shown and may also have changed.")
          if !interactive then
            tui.warn(s"$config $state, so this run goes without what it adds (--approve-all takes it):")
            rows.foreach(showRow)
            showNote()
            current
          else
            tui.warn(s"The $what $config $state. It:")
            rows.foreach(showRow)
            showNote()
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
                ProjectTrust.trust(pending, Config.globalDir)
                load()
              case Some("Quit") => throw App.Exit(0)
              case _ =>
                tui.info("Running without them; the agent asks for the commands and hosts it needs.")
                current

    def load() = Config.load(args.cwd, args.config, bundledGlobal, trustProject = args.approveAll)

    for (dir, owner) <- Config.foreignProjects(args.cwd) do
      val shown = PlatformPath.display(dir.resolve(".atc").nn)
      tui.warn(s"Ignoring the project config in $shown: it belongs to another user ($owner).")

    // Offered whenever cwd has no `.atc/config.json` of its own and nothing
    // grants it, whatever an ancestor's project config (or the home `.atc`,
    // which the walk-up also finds) says: the new file becomes the nearest
    // project config and takes over from there.
    val configuration = confirmTrust(offerProjectConfig(load()))
    // A config above the working directory governs this run without being in sight.
    Config.projectRoot(args.cwd)
      .filterNot(root => Config.samePath(root, args.cwd) || Config.samePath(root.resolve(".atc").nn, Config.globalDir))
      .foreach: root =>
        tui.info(s"Project config: ${PlatformPath.display(root.resolve(".atc").nn)}, above this directory.")
    configuration

  /** Save what setting up a provider produced besides its config entry: the key
    * the user typed, and the model list fetched with it. */
  def saveKeyAndModels(ready: FirstRun.Outcome.Ready): Unit =
    for name <- ready.provider.keyVariable; value <- ready.key do KeyBindings.bind(Config.globalKeysPath, name, value)
    ModelListStore.global.save(ready.endpoint, ready.models)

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
