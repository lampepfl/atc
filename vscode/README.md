# ATC for Visual Studio Code

VS Code extension for [ATC (Agent with Tracked Capabilities)](https://lampepfl.github.io/atc/).

ATC is a coding agent that operates through an in-process Scala 3 REPL and a capability-typed API for files, commands, HTTP requests, and user interaction. Every snippet is type-checked and compiled before execution: capture checking restricts which capabilities code can retain, `Classified` values stay isolated from unauthorized channels, and runtime access is deny-by-default unless granted by policy or approved in a scoped permission prompt.

This extension runs a persistent `atc --ide` session directly inside VS Code with a sidebar chat view, inline file diffs, interactive permission approval cards, image attachments, and editor commands.

## Quick Start

### 1. Install ATC

JDK 21 or newer is required.

**macOS and Linux:**

```bash
curl -fsSL https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc -o atc
chmod +x atc
./atc setup
```

This installs `atc` to `~/.local/bin/atc`, adds it to your `PATH`, and downloads the latest verified release JARs.

**Windows (PowerShell):**

```powershell
irm https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc.ps1 -OutFile atc.ps1
powershell -ExecutionPolicy Bypass -File .\atc.ps1 setup
```

This installs `atc` to `%USERPROFILE%\.atc\bin` and adds it to your user `Path`.

### 2. Open ATC in VS Code

1. Open a trusted project folder in VS Code.
2. Click the **ATC** tower icon in the Activity Bar (or press `Cmd+Alt+A` on macOS / `Ctrl+Alt+A` on Windows and Linux).
3. On first launch, follow the built-in onboarding in the sidebar to connect an LLM provider (or sign in via ChatGPT OAuth, Claude Code, or Antigravity) and optionally generate a starter `.atc/config.json`.

## Managing Providers & Status

- **Editing or removing a provider:** In **Providers**, open a provider to change its API key, base URL, or models. **Remove Provider** deletes it from the config files it names, once you confirm; keys saved in `keys.properties` are kept. Switch to another model first if the provider is in use.
- **Refreshing models:** In **Providers**, select **Refresh All Models** to update the model picker without restarting ATC, or open a provider and select **Refresh Models** to fetch only its list using its saved settings. The panel reports model counts and any providers that failed to refresh.
- **Unavailable models:** An **Unavailable** badge marks a missing key, a failed listing, or a model ID absent from the provider's latest list. Cached models remain selectable while you retry.
- **Streaming speed:** While the model streams reasoning or reply text, its estimated throughput in tokens per second (e.g., `120 tok/s`) appears on the right above the input box.

## Settings

| Setting | Default | Description |
|---|---|---|
| `atc.executablePath` | `""` | Path to `atc`, `start.sh` / `start.ps1`, or `atc.jar`. Auto-detects `atc` on `PATH` or `~/.local/bin/atc` (`~/.atc/bin` on Windows) when empty. |
| `atc.model` | `""` | Initial model override (`-m <ref>`). |
| `atc.mode` | `""` | Initial sandbox mode override (`readonly`, `local`, `full`). |
| `atc.configPath` | `""` | Extra config file merged over `~/.atc/config.json` and `.atc/config.json` (`-c`). |
| `atc.jvmMaxHeap` | `""` | JVM max heap size passed to the launcher (e.g. `4g`). |
| `atc.extraArgs` | `[]` | Extra CLI arguments passed to ATC. |
| `atc.autoStart` | `true` | Automatically start `atc --ide` when the ATC Chat view is opened. |
| `atc.useCheckoutLauncher` | `false` | Opt in to launching a workspace ATC source checkout (`start.sh` / `start.ps1` / `atc`) ahead of an installed binary. |

## Building, Packaging & Installing

Requires Node.js 22+ (and `./mill dist` at the repository root if running the live integration test).

```bash
cd vscode
npm install
npm run typecheck
npm run build
npm test
npm run package                          # creates atc-vscode-<version>.vsix
code --install-extension atc-vscode-*.vsix
```

You can also install a pre-built `.vsix` attached to any [GitHub release](https://github.com/lampepfl/atc/releases) via `code --install-extension atc-vscode-<version>.vsix` or **Extensions: Install from VSIX…** in the Command Palette.

## Documentation & Source

- Documentation: [lampepfl.github.io/atc](https://lampepfl.github.io/atc/)
- Source & issues: [github.com/lampepfl/atc](https://github.com/lampepfl/atc)
