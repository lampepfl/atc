# Changelog

All notable changes to the **ATC — Agent with Tracked Capabilities** VS Code extension are documented here.

## [0.2.4]

- Initial Visual Studio Marketplace release.
- Sidebar chat view driving a persistent `atc --ide` Scala 3 REPL session with capture-checked capabilities, classified data isolation, and inline interactive permission approvals.
- First-use onboarding and tabbed configuration sheet for managing LLM providers, models, reasoning effort, and `/config` settings.
- Vision and image input support: paste from clipboard, drag-and-drop image files, `+ → Attach image…` picker with classified-path guard, and inline thumbnails for user prompts and `viewImage` tool results.
- Native editor context menu actions, QuickPick commands (`/skills`, `/perms`, `/bg`, `/resume`, `/mode`, `/model`, `/effort`, `/classifiedmodel`), status bar integration, and JSON schema validation for `.atc/config.json`.
