# Changelog

All notable changes to the **ATC — Agent with Tracked Capabilities** VS Code extension are documented here.

## [0.3.1]

- **Remove Provider** on a provider's detail page deletes it from your config after a confirmation (requires an ATC version that supports it).

## [0.3.0]

- Live token streaming speed indicator (`tok/s`) during reasoning and reply streaming.
- Session startup preference (`startup`: `ask` / `resume` / `fresh`) with per-project "Don't ask again" support and full timeline restoration on resume.
- On-demand model catalog refresh (**Refresh Models** / **Refresh All Models**) and **Unavailable** status badges for missing credentials, failed listings, or removed model IDs.
- Modularized extension host and webview internals with improved UI copy and protocol parity tests.

## [0.2.4]

- Initial Visual Studio Marketplace release.
- Sidebar chat view driving a persistent `atc --ide` Scala 3 REPL session with capture-checked capabilities, classified data isolation, and inline interactive permission approvals.
- First-use onboarding and tabbed configuration sheet for managing LLM providers, models, reasoning effort, and `/config` settings.
- Vision and image input support: paste from clipboard, drag-and-drop image files, `+ → Attach image…` picker with classified-path guard, and inline thumbnails for user prompts and `viewImage` tool results.
- Native editor context menu actions, QuickPick commands (`/skills`, `/perms`, `/bg`, `/resume`, `/mode`, `/model`, `/effort`, `/classifiedmodel`), status bar integration, and JSON schema validation for `.atc/config.json`.
