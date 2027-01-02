<div align="center">

<img src="vscode/media/atc-icon.png" alt="ATC icon" width="96" height="96" />

# ATC — Agent with Tracked Capabilities

**A safety-first coding agent powered by Scala 3 capture checking, typed secret isolation, and deny-by-default permissions.**

[![Scala CI](https://github.com/lampepfl/atc/actions/workflows/scala.yml/badge.svg)](https://github.com/lampepfl/atc/actions/workflows/scala.yml)
[![Website](https://img.shields.io/badge/Website-lampepfl.github.io%2Fatc-176980)](https://lampepfl.github.io/atc/)
[![VS Code Marketplace](https://img.shields.io/visual-studio-marketplace/v/noti0na1.atc-vscode?label=VS%20Code%20Marketplace&color=007acc)](https://marketplace.visualstudio.com/items?itemName=noti0na1.atc-vscode)
[![Paper](https://img.shields.io/badge/Paper-CAIS%20'26-b8322c)](https://dl.acm.org/doi/10.1145/3786335.3813127)
[![License](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](LICENSE)

[Quick Start](#quick-start) · [VS Code](#vs-code-extension) · [How It Works](#how-it-works) · [Capabilities & Safety](#capabilities-and-safety) · [Configuration](#configuration) · [Security Model](#security-model)

</div>

---

ATC (Agent with Tracked Capabilities) is an interactive coding agent for your terminal and VS Code.
Instead of invoking raw shell strings, the agent executes small Scala 3 snippets in a persistent
in-process REPL against a capability-typed API for files, processes, HTTP requests, persistent
memory, and user interaction. Every snippet is compiled before execution: **capture checking**
restricts which capabilities code can use or retain, **safe mode** blocks ambient JDK APIs, and the
**host** enforces your runtime permission policy.

Derived from [TACIT](https://github.com/lampepfl/tacit), ATC adds an interactive terminal UI, a
first-class VS Code extension, persistent REPL sessions, multi-provider LLM support, and layered
permission policies.

- **Static capability checks:** File writes, commands, and network calls compile only when the
  required capabilities are in scope—and borrowed capabilities cannot escape their block.
- **Typed confidentiality:** Secret files and memories stay wrapped in `Classified[T]`. The agent
  can transform them without observing their contents, and values leave only via authorized sinks.
- **Deny-by-default policy:** Nothing is accessible unless granted by configuration, a temporary
  request scope, or a session grant. Deny rules always win.

> **Trust boundary:** The Scala compiler, JVM, and host are part of the trusted computing base, and
> any external command you permit runs with your OS privileges. See [Security model](#security-model).

### Interactive Terminal (TUI)

![ATC interactive terminal UI showing the Scala 3 REPL, inline diffs, and permission prompt](doc/assets/tui.png)

### VS Code Extension

![ATC VS Code extension sidebar chat with collapsible REPL blocks, diffs, and approval cards](doc/assets/vscode.png)

---

## Quick Start

**Prerequisite:** JDK 21 or newer.

### 1. Install ATC

**macOS and Linux:**

```bash
curl -fsSL https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc -o atc
chmod +x atc
./atc setup
```

`setup` installs `atc` to `~/.local/bin/atc`, updates your `PATH`, and downloads + SHA-256 verifies
the latest [GitHub release](https://github.com/lampepfl/atc/releases) (the agent JARs and a native
terminal client for Linux or macOS). Run `atc help` for wrapper
commands (`update`, `self uninstall`, etc.), or see
[doc/development.md](doc/development.md#building-and-running) to build from source.

**Nix:**

```bash
nix run github:lampepfl/atc
```

**Arch Linux:** Install the [`atc`](https://aur.archlinux.org/packages/atc) AUR package, which builds
the latest release from source, or [`atc-git`](https://aur.archlinux.org/packages/atc-git) to build
`main` (see [distributions/aur](./distributions/aur) for the PKGBUILDs):

```bash
yay -S atc
```

<details>
<summary><strong>Windows (best-effort support)</strong></summary>

In PowerShell with JDK 21+ installed:

```powershell
irm https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc.ps1 -OutFile atc.ps1
powershell -ExecutionPolicy Bypass -File .\atc.ps1 setup
```

Installs `atc` into `%USERPROFILE%\.atc\bin` and verifies the release JARs. If PowerShell restricts
script execution, invoke `atc.cmd` or run `Set-ExecutionPolicy -Scope CurrentUser RemoteSigned`.

</details>

### 2. Connect a model and open a project

```bash
cd ~/my-project
atc
```

On first run, ATC walks you through choosing a provider and authenticating:

- **API keys:** Anthropic, OpenAI, Google Gemini, OpenRouter, OpenCode Go, DeepSeek, and Z.ai (saved in `~/.atc/keys.properties` with owner-only permissions).
- **Account / CLI sign-in:** Browser sign-in with ChatGPT, or reuse signed-in Claude Code /
  Antigravity (`agy`) CLIs.
- **Custom / local endpoints:** Any OpenAI-compatible or Anthropic-compatible server (e.g., Ollama).

If no config grants access to your current folder yet, ATC offers to create a starter
`.atc/config.json` opening the project tree and read-only `git` commands.

### 3. Interact

Type a request at the prompt. ATC writes and runs Scala in its sandbox, pausing to ask whenever an
operation exceeds your policy.

- `/help` lists commands; `Ctrl-C` interrupts a turn; `Ctrl-D` quits.
- Useful flags: `-m <alias>` selects a model, `--mode readonly|local|full` picks a sandbox mode,
  `-i <image>` attaches images, and `-p "<request>"` runs one non-interactive turn (add
  `--output json` for JSONL events):

```bash
atc -p 'summarize the README'
atc -p 'summarize the README' --output json
```

---

## VS Code extension

The [VS Code extension](vscode/README.md) connects to `atc --ide` over a bidirectional JSONL stdio
protocol with the exact same capability checks and security boundaries as the CLI—adding sidebar
chat, collapsible REPL tool blocks, inline diffs, interactive approval cards, image attachments,
editor selection/diagnostic actions, and `.atc/config.json` schema validation.

After [installing ATC](#quick-start), install from the
[Visual Studio Marketplace](https://marketplace.visualstudio.com/items?itemName=noti0na1.atc-vscode)
(or pre-built `.vsix` assets on [GitHub releases](https://github.com/lampepfl/atc/releases)):

```bash
code --install-extension noti0na1.atc-vscode
```

Open the ATC sidebar with `Cmd+Alt+A` (macOS) or `Ctrl+Alt+A` (Windows/Linux).

---

## How it works

### 1. Code as the tool (persistent Scala 3 REPL)

Instead of ad-hoc shell strings, the agent calls typed methods on `atc.lib.Interface` inside a
persistent REPL session where `val`s carry across turns:

```scala
> which methods in the library can mutate a file?

● run_scala
  │ grepRecursive("lib/src", "^\\s+update def", "*.scala")
  │   .foreach(m => println(s"${m.lineNumber}  ${m.line.trim}"))
  ├ output
  │ 127  update def write(content: String)(using FileSystem^): Unit
  │ 133  update def writeBytes(content: Array[Byte])(using FileSystem^): Unit
  │ 139  update def append(content: String)(using FileSystem^): Unit
  │ 146  update def delete()(using FileSystem^): Unit
  │ 153  update def mkdir()(using FileSystem^): Unit
  │ 181  update def writeClassified(content: Classified[String])(using FileSystem^): Unit
  └ ok 121 ms
```

### 2. Compile-time enforcement in read-only mode

In **read-only mode**, the sandbox supplies only a read-only `FileSystem` view. Mutating `update`
methods require a full `FileSystem^`, so writes fail to compile before running:

```scala
read-only > add a "review the tests" item to TODO.md

● run_scala
  │ append("TODO.md", "- review the tests\n")
  ├ error
  │ Found:    (fs : atc.lib.FileSystem^{io.rd})
  │ Required: atc.lib.FileSystem^{any}
  │ … it cannot subsume a read-only capture set of the stateful type
  │   (fs : atc.lib.FileSystem^{io.rd}).
  └ failed 84 ms

● I am in read-only mode, so I cannot write TODO.md. Switch to local mode (/mode local
  or Shift-Tab) and I will add the line.
```

### 3. Scoped interactive permission prompts

When an operation goes beyond configured rules, the agent wraps just that step in a `request*` block
(`requestFiles`, `requestMemory`, `requestExec`, `requestNetwork`). The widened capability cannot
escape the block, and you choose to **Allow once**, **Allow for this session**, **Always allow in
this project**, **Deny**, or **Tell the agent what to change**:

```scala
> install the dependencies and run the tests

● run_scala
  │ requestExec(Set("npm *"), "install dependencies and run the test suite") {
  │   println(exec("npm", List("install")).stdout.takeRight(400))
  │   println(exec("npm", List("test")).stdout.takeRight(2000))
  │ }

  ⚠ Permission request: Run commands
    reason:    install dependencies and run the test suite
    command 1: npm *
    note:      * matches any arguments; for an interpreter, any code
    ❯ 1. Allow once
      2. Allow for this session
      3. Always allow in this project (save to .atc/config.json)
      4. Deny this request
      5. Tell the agent what to change
```

---

## Capabilities and safety

In ordinary Scala, any expression can call `Files.readString` or spawn a subprocess; authority is
*ambient* and available to any code that can reference the API. In ATC, safe mode and the compiler
plugin block ambient JDK APIs (filesystem, processes, networking, reflection, unsafe catches) in
agent code, and every effectful library call demands its required capability via `using`:

```scala
def read(path: String)(using FileSystem): String
def write(path: String, content: String)(using FileSystem^): Unit
def exec(command: String, args: Seq[String])(using Exec^, FileSystem^): ProcessResult
def httpGet(url: String)(using Network^): String
def println(x: Any)(using UserIO^): Unit
```

A snippet can invoke only operations permitted by the givens in scope. Agent code cannot fabricate
capabilities: constructors are package-private, the REPL preamble binds the sole instances, and safe
mode blocks access to the internal runtime object that supplies the roots.

### Capability hierarchy (two roots)

The preamble binds two independent capability roots—one for machine effects (`io`) and one for user
interaction (`user`). The sandbox derives machine capabilities from `io`, and each mode exposes only
the subset it permits:

```
                        ┌── fs:  FileSystem^{io}    read files; write with a full view
Runtime.rootIO  ──► io ─┼── mem: Memory^{io}        read memories; write/delete with a full view
                        ├── ex:  Exec^{io}          run permitted commands
                        └── net: Network^{io}       reach permitted hosts

Runtime.rootUser ──► user: UserIO^                  println · print · ask · setTodos · chat
```

Because derivations are sandbox-internal, holding `io` does not let agent code mint capabilities
omitted by the active mode. Command execution requires both full capabilities, `Exec^` and
`FileSystem^`. `UserIO` is decoupled from `IOCap` because communicating with the user is a
conversation effect rather than a machine effect, so reporting and questions stay available even in
read-only mode.

| Capability | What it authorizes | Source |
|---|---|---|
| `IOCap` | Capture root for machine capabilities (no direct operations) | Preamble `io` |
| `FileSystem` | File reads (`read`, `ls`, `walk`, `grep`); mutating calls (`write`, `append`, `delete`, `mkdir`) require a full view | Preamble `fs`, derived from `io` (`val ro: FileSystem^{fs.rd} = fs` yields a read-only view) |
| `FileEntry` | Handle to one file or directory, inheriting the view of its originating `FileSystem` | `access(path)` |
| `Memory` | Memory reads (`recall`, `listMemories`, `searchMemory`); writes/deletes require a full view | Preamble `mem`, derived from `io` (`val rom: Memory^{mem.rd} = mem` yields a read-only view) |
| `MemoryEntry` | Handle to one memory key, inheriting the view of its originating `Memory` | `memoryEntry(key)` |
| `Exec` | Process execution, paired with a full `FileSystem^` | Preamble `ex` (local and full modes) |
| `Network` | Outbound HTTP requests | Preamble `net` (full mode) |
| `UserIO` | Terminal output, user questions, TODO updates, and normal-model `chat` | Preamble `user` (always full) |

### Read-only and full views

Stateful capabilities (`FileSystem`, `FileEntry`, `Memory`, `MemoryEntry`, `IOCap`, `UserIO`) each
have two views under Scala 3's
[mutable-capability model](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/mutability.html):
the **bare** type (`FileSystem`, `IOCap`) is the **read-only** view, while `^` or `^{io}` is the
**full** view. `Exec` and `Network` have no read-only view (bare `Exec` is already full). Mutating
operations are declared `update def` and compile only through a full capture set:

```scala
val e: FileEntry^{fs} = fs.access("notes.md")   // as capable as `fs` itself
e.read()                                        // allowed through either view
e.write("hello")                                // compiles only with a full view
```

With a read-only `fs`, the compiler rejects the write directly:

```
Cannot call update method write of e
since its capture set {e} is read-only.
```

The requirement propagates to agent-defined helpers, so any `def` that mutates files must declare a
full capability (`def save(path: String, text: String)(using fs: FileSystem^): Unit`).

### Capabilities cannot escape

Capture checking tracks capabilities in *types* and rejects values that would outlive their lexical
scope. A widened capability lent to a `request*` block cannot be stored in an outer `val`, returned
from the block, or captured by an escaping closure.

The same rules confine background monitors created with `addMonitor`: a monitor may capture only
`io`, capabilities derived from `io`, and private state constructed inside its factory closure; it
cannot print, ask questions, request permissions, or retain a capability borrowed from a `request*`
block.

### Classified data

Capabilities restrict *effects*; confidentiality is a separate, orthogonal boundary.
`readClassified(path)` returns `Classified[String]`, whose `map` and `flatMap` callbacks may capture
only **read-only** capabilities (`T ->{any.rd} B`). Because every untrusted outward channel demands
a *full* capability (`UserIO^`, `FileSystem^`, `Memory^`, `Exec^`, `Network^`), none of them
compiles inside `map`, and `toString` always returns `Classified(***)`.

Authorized sinks are `println` (displayed to the user as `[classified]` while the model sees
`Classified(***)`), `writeClassified`, `rememberClassified`, `classifiedChat` (using an isolated
`classifiedModel`), and `httpPostClassified` / `secretHeaders` to allowlisted hosts (whose
responses remain `Classified` so remote servers cannot reflect secrets into plain output).

```scala
> secrets/api.env holds our vendor key. Is it a live key? They start with "sk-live".

● run_scala
  │ val key = readClassified("secrets/api.env")
  │ val live = key.map(_.trim.stripPrefix("API_KEY=").startsWith("sk-live"))
  ├ result
  │ val key: Classified[String]^{} = Classified(***)
  │ val live: Classified[Boolean]^{} = Classified(***)
  └ ok 41 ms

● The check ran, but a value computed from a secret is a secret too, so I cannot read
  the answer either. I will print it for you.

● run_scala
  │ println(live)
  ├ output
  │ [classified] true
  └ ok 9 ms
```

Attempting to leak the secret out of `map` fails at compile time:

```scala
● run_scala
  │ key.map(k => println(k))                                   // or: write("leak.txt", k)
  ├ error                                                      //     exec("curl", List(url + k))
  │ Reference `rs$line$3` is not included in the allowed capture set {any.rd}
  │ of an enclosing function literal with expected type String -> Unit.
  │
  │ Note that `rs$line$3` is a capability because it contains a field user: atc.lib.UserIO^.
  └ failed 88 ms
```

### Runtime permissions

Types restrict *what compiles*, while every host method enforces your per-project runtime policy
for target paths, memories, commands, and hosts and rejects capabilities belonging to a closed
`request*` scope. During compilation, an in-process Scala 3 compiler plugin enforces a default-deny
stdlib allowlist via resolved compiler symbols in both safe and non-safe modes, and the sandbox
class loader exposes only the JDK, `scala.*`, and `atc.lib.*`.

### Modes

| Mode | Capabilities granted |
|---|---|
| **read-only** | Read files and persistent memories, print output, ask questions |
| **local** | Also write files and memories, and run permitted commands |
| **full** *(default)* | Also make HTTP requests to permitted hosts and use provider web search |

Switch modes with `/mode`, **Shift-Tab** on an empty prompt, `--mode`, or `"mode"` in config.
Deep capability and sandbox internals are documented in
[doc/capabilities-and-sandbox.md](doc/capabilities-and-sandbox.md).

---

## Configuration

JSON configuration merges across three layers:

1. **Global** (`~/.atc/config.json`) — may grant any permission.
2. **Project** (nearest `.atc/config.json` at or above `cwd`) — may open only its own directory and
   tighten rules; grants beyond project files (commands, hosts, `env`, `classifiedModel`, web
   search, project keys) require explicit user trust and re-prompt whenever changed.
3. **Explicit** (`-c <file>`) — may grant any permission.

Nothing is allowed by default. Keep real API keys out of config files by referencing variables
(`"${ANTHROPIC_API_KEY}"`) stored in `.atc/keys.properties` or your environment.

```json
{
  "model": "claude",
  "providers": {
    "anthropic": {
      "api": "anthropic",
      "models": {
        "claude": { "name": "claude-opus-5", "webSearch": true, "reasoning": "high", "contextWindow": "200k" }
      }
    }
  },
  "files": [
    { "path": ".",       "access": "write" },
    { "path": ".git",    "access": "read" },
    { "path": "secrets", "classified": true }
  ],
  "commands": ["git status", "git log"],
  "denyCommands": ["git push*", "rm -rf *", "sudo", "sh", "bash", "zsh", "powershell"],
  "hosts": ["docs.scala-lang.org", "https://github.com/lampepfl/atc"],
  "mode": "full"
}
```

ATC also auto-discovers unclassified `AGENTS.md` / `CLAUDE.md` project instructions, Markdown
skills in `~/.atc/skills/` and `.atc/skills/` (`/<skill>`), and user-private persistent memories in
`~/.atc/memory/` (`/memory`). Use `/providers`, `/model`, `/effort`, `/perms`, and `/config` to
manage settings interactively. See
[doc/configuration-and-providers.md](doc/configuration-and-providers.md) for the full configuration
reference, `env`/`denyEnv` rules, and merge semantics.

---

## Security model

- **What ATC enforces:** No ambient authority in agent Scala, deny-by-default rules, non-escaping
  capability scopes, static + runtime `Classified` confidentiality containment, and unconditional
  precedence for `denyCommands`, `denyHosts`, `denyEnv`, and `locked` rules (even under
  `--approve-all`).
- **Practical limits:**
  - *You are trusted; the model is not.* ATC defends against mistaken or prompt-injected models, not
    permissive user grants.
  - *Permitted external commands run with your OS privileges* outside capture checking. Pre-approve
    narrow subcommands (`git status`, `./mill app.test`), keep `.git` read-only, and never allow
    shells (`bash`, `sh`), interpreters (`python`, `node`), or broad wildcards (`git *`).
  - *Allowed hosts and non-classified model providers receive data sent to them.* Leave
    `classifiedModel` unset unless pointing at an isolated, network-free deployment.
  - *Confidentiality is termination-insensitive* (timing, memory, and nontermination side channels
    are not prevented), and capture checking / safe mode are experimental Scala 3 features.

---

## Essential terminal controls

| Key / Command | Action |
|---|---|
| `/help` | List all slash commands and skills |
| `/` | Open inline command completion (`Tab` / `↑` / `↓` / `Enter`) |
| `Shift-Tab` | Cycle sandbox modes (`readonly` / `local` / `full`) |
| `Shift-Enter` | Insert a newline |
| `Ctrl-O` | Toggle expanded tool/diff/reasoning view (`/output <n>` replays a run) |
| `Ctrl-V` | Paste clipboard image (or `/image <path>`, drag-and-drop) |
| `Ctrl-C` / `Ctrl-D` | Interrupt active turn / quit |

Interactive sessions auto-save after each turn, support mid-turn steering (type and press Enter
while ATC works), and run background monitors (`/monitors`). Non-interactive `-p` runs never prompt
and write the final answer to stdout (or JSONL with `--output json`).

---

## Further reading

- [doc/development.md](doc/development.md) — architecture, capability & sandbox internals, full
  configuration reference, terminal/IDE details, and building from source.
- [vscode/README.md](vscode/README.md) — VS Code extension setup, settings, and packaging.

## License

[License](LICENSE) — Apache-2.0.
