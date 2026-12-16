<div align="center">

<img src="vscode/media/atc-icon.png" alt="ATC icon" width="96" height="96" />

# ATC — Agent with Tracked Capabilities

**A safety-first coding agent powered by Scala 3 capture checking, typed secret isolation, and deny-by-default permissions.**

[![Scala CI](https://github.com/lampepfl/atc/actions/workflows/scala.yml/badge.svg)](https://github.com/lampepfl/atc/actions/workflows/scala.yml)
[![Website](https://img.shields.io/badge/Website-lampepfl.github.io%2Fatc-176980)](https://lampepfl.github.io/atc/)
[![VS Code Marketplace](https://img.shields.io/visual-studio-marketplace/v/noti0na1.atc-vscode?label=VS%20Code%20Marketplace&color=007acc)](https://marketplace.visualstudio.com/items?itemName=noti0na1.atc-vscode)
[![Paper](https://img.shields.io/badge/Paper-CAIS%20'26-b8322c)](https://dl.acm.org/doi/10.1145/3786335.3813127)
[![License](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](LICENSE)

[Quick Start](#quick-start) · [VS Code](#vs-code-extension) · [How It Works](#how-it-works) · [Capabilities & Safety](#capabilities-and-ambient-authority) · [Configuration](#configuration) · [Security Model](#security-model)

</div>

---

ATC (Agent with Tracked Capabilities) is an interactive coding agent for your terminal and VS Code.
Instead of invoking shell strings directly, the agent writes small Scala 3 snippets in a persistent
in-process REPL against a capability-typed API for files, processes, HTTP requests, persistent
memory, and user interaction. Every snippet is type-checked and compiled before execution:
**capture checking** restricts which capabilities code can use or retain, **safe mode** blocks
ambient JDK APIs, and the **host** enforces your runtime permission policy.

Derived from [TACIT](https://github.com/lampepfl/tacit), ATC adds an interactive terminal UI, a
first-class VS Code extension, persistent REPL sessions, multi-provider LLM support, and layered
permission policies.

- **Static capability checks:** File writes, external commands, and network requests compile only when
  the required capabilities are in scope—and borrowed capabilities cannot escape their block.
- **Typed confidentiality:** Secret files and memories stay wrapped in `Classified[T]`. The agent
  can inspect or transform them without reading their contents, and values can leave only through
  authorized channels.
- **Deny-by-default policy:** Nothing is accessible unless granted by configuration, a temporary
  request scope, or a session grant. Deny rules always take precedence.

> **Trust boundary:** The Scala compiler, JVM, and host form part of the trusted computing base, and
> any external command you permit runs with your OS privileges. See [Security model](#security-model)
> for assumptions and limits.

### Interactive Terminal (TUI)

![ATC interactive terminal UI showing the Scala 3 REPL, inline diffs, and permission prompt](doc/assets/tui.png)

### VS Code Extension

![ATC VS Code extension sidebar chat with collapsible REPL blocks, diffs, and approval cards](doc/assets/vscode.png)

---

## Quick Start

**Prerequisite:** JDK 21 or newer.

### 1. Install ATC

**macOS and Linux:** Download the `atc` wrapper script and run `setup`. It installs `atc` to
`~/.local/bin/atc`, adds it to your `PATH`, downloads the latest
[GitHub release](https://github.com/lampepfl/atc/releases), and verifies the JARs' SHA-256 digests
against release metadata:

```bash
curl -fsSL https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc -o atc
chmod +x atc
./atc setup
```

In a terminal, `setup` and `update` light up ATC's watch tower level by level as they go (set
`ATC_NO_ANIMATION=1` for plain progress lines). Once installed, `atc` runs in your current directory
and offers to upgrade whenever a newer release is published. Run `atc help` to list wrapper commands
(`update`, `uninstall`, and more). To build from source instead, see
[doc/development.md](doc/development.md#building-and-running).

**Nix:** Run directly from the flake (see [flake.nix](./flake.nix) for more details):

```bash
nix run github:lampepfl/atc
```

<details>
<summary><strong>Windows (best-effort support)</strong></summary>

In PowerShell with JDK 21+ installed, download the `atc.ps1` wrapper and run `setup` to install
`atc` in `%USERPROFILE%\.atc\bin`, add it to your `Path`, and download and verify the latest
release:

```powershell
irm https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc.ps1 -OutFile atc.ps1
powershell -ExecutionPolicy Bypass -File .\atc.ps1 setup
```

In a new terminal, `atc` launches in the current directory and offers to upgrade when a newer
release is available; run `atc help` to view wrapper commands. If PowerShell restricts script
execution, invoke `atc.cmd` or enable local scripts with
`Set-ExecutionPolicy -Scope CurrentUser RemoteSigned`. If an older wrapper reports that the latest
release contains no `atc.ps1`, run `atc self update` to update the wrapper.

</details>

### 2. Start ATC and connect a model

Change to your project directory and launch `atc`:

```bash
cd ~/my-project
atc
```

On first run, ATC walks you through picking a provider, authenticating, and choosing a model:

- **API key presets:** Anthropic, OpenAI, Google Gemini, OpenRouter, OpenCode Go, DeepSeek, and [Z.ai](https://z.ai) (GLM Coding Plan). Keys are saved in
  `~/.atc/keys.properties` with owner-only permissions on macOS/Linux (or inside
  `%USERPROFILE%\.atc` on Windows).
- **Account or CLI sign-in:** Sign in through the browser with a **ChatGPT** plan, reuse your
  signed-in [Claude Code](https://claude.com/claude-code) CLI, or reuse your signed-in
  [Antigravity](https://antigravity.google) CLI (`agy`).
- **Custom or local endpoints:** Point ATC at any OpenAI-compatible or Anthropic-compatible server
  (such as a local Ollama instance) by its base URL, or choose *Configure providers myself* to write
  `~/.atc/config.json` and exit.

### 3. Open your project

If no configuration grants access to the current directory and no `.atc/config.json` exists yet, ATC
offers to generate and apply a starter project configuration. That starter config opens the project
tree, read-only `git` commands, selected documentation hosts, and provider web search. Review it to
decide which **files, commands, and hosts** the agent may access without prompting (see
[Configuration](#configuration)). Use `/models` to inspect available models and `/model` to switch.

### 4. Interact

Type a request at the prompt. ATC answers by writing and running Scala in its sandbox, and pauses to
ask whenever an operation goes beyond your configured policy.

- `/help` lists slash commands and shortcuts; `Ctrl-C` interrupts a turn; `Ctrl-D` quits.
- Useful CLI flags: `-m <alias>` picks a model, `--mode readonly|local|full` sets the sandbox mode,
  and `-p "<request>"` runs a single non-interactive turn and exits:

```bash
atc -p 'summarize the README'
atc -p 'summarize the README' --output json
```

---

## VS Code extension

Prefer working inside your editor? The [VS Code extension](vscode/README.md) connects to a
persistent `atc --ide` session over a bidirectional JSONL stdio protocol with the exact same
capability checks and security boundaries as the CLI.

- **Sidebar chat:** Streaming Markdown, collapsible Scala 3 REPL tool blocks, clickable inline
  diffs, and mode/model pickers.
- **Interactive approvals:** Inline cards for permission requests, questions, skill proposals, and
  project trust.
- **Vision & images:** Paste from clipboard, drag-and-drop image files, pick files, and preview
  inline `viewImage` results.
- **Editor integration:** Send or explain a selection, fix diagnostics, run a Scala selection in the
  shared REPL, view live status in the status bar, and get JSON Schema validation for
  `.atc/config.json`.

The extension asks before sharing protected editor content or sending a file whose
policy a running ATC session cannot verify. If you change the server for a provider
with a saved key, enter a key for the new server. For providers with custom headers
or ChatGPT sign-in, add a separate provider for the new server.

After [installing ATC](#quick-start), install the extension from the
[Visual Studio Marketplace](https://marketplace.visualstudio.com/items?itemName=noti0na1.atc-vscode)
(search for **ATC — Agent with Tracked Capabilities**) or from the command line:

```bash
code --install-extension noti0na1.atc-vscode
```

Pre-built `.vsix` packages are also attached to every
[GitHub release](https://github.com/lampepfl/atc/releases). Open the ATC sidebar with `Cmd+Alt+A`
(macOS) or `Ctrl+Alt+A` (Windows/Linux).

---

## How it works

### 1. Code as the tool (persistent Scala 3 REPL)

Below is a user request, the Scala snippet generated by the agent, its output, and the final
response:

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

● Six of them: write, writeBytes, append, delete, mkdir and writeClassified. They are
  declared `update`, so they can only be called through a full `FileSystem^`.
```

`grepRecursive` and `println` are ordinary Scala methods on `atc.lib.Interface`, not parsed shell
commands; each demands a capability that only the sandbox supplies. Because the REPL preserves
session state between snippets, a `val` declared in one turn remains available in subsequent turns.

### 2. Compile-time enforcement in read-only mode

In **read-only mode**, the agent cannot even express a write operation. The sandbox exposes only a
read-only `FileSystem` view, while `write` and `append` are `update` methods requiring a full
capability. The compiler rejects the snippet before it can run, and the agent explains why:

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

When the agent needs access that the current policy does not grant, it wraps just that operation in
a scoped `request*` block whose temporary capability cannot escape. You approve, deny, or redirect
the request interactively:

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

## Capabilities and ambient authority

In ordinary Scala, any expression can call `Files.readString` or spawn a subprocess; authority is
*ambient* and available to any code that can reference the API. In ATC, safe mode and the code
validator reject those JDK APIs in agent code, and every effectful method in the agent-facing
library demands its required capability as a `using` parameter:

```scala
def read(path: String)(using FileSystem): String
def write(path: String, content: String)(using FileSystem^): Unit
def exec(command: String, args: Seq[String])(using Exec^, FileSystem^): ProcessResult
def httpGet(url: String)(using Network^): String
def println(x: Any)(using UserIO^): Unit
```

A snippet can therefore invoke only operations permitted by the givens in scope. Agent code cannot
fabricate capabilities: capability constructors are package-private, the REPL preamble binds the
sole instances, and safe mode blocks access to the internal runtime object that supplies the roots.

### Two roots

The preamble binds two independent capability roots—one for machine effects and one for user
interaction. The sandbox derives machine capabilities from the first root, and each mode exposes
only the subset it permits:

```
                        ┌── fs:  FileSystem^{io}    read files; write with a full view
Runtime.rootIO  ──► io ─┼── mem: Memory^{io}        read memories; write/delete with a full view
                        ├── ex:  Exec^{io}          run permitted commands
                        └── net: Network^{io}       reach permitted hosts

Runtime.rootUser ──► user: UserIO^                  println · print · ask · setTodos · chat
```

`io` is the shared capture root for every exposed machine capability. Local and full modes expose it
as `IOCap^`. Because derivations are sandbox-internal, holding the root does not let agent code mint
capabilities omitted by the active mode. Command execution requires both full capabilities, `Exec^`
and `FileSystem^`; every mode that provides `ex` also provides a full `fs` under the same root.

| Capability | What it authorizes | Source |
|---|---|---|
| `IOCap` | No direct operations; serves as the capture root for machine capabilities | Preamble `io` |
| `FileSystem` | `read`, `ls`, `walk`, `grep`, and related reads; mutating calls (`write`, `append`, `delete`, `mkdir`) require a full view | Preamble `fs`, derived from `io` (`val ro: FileSystem^{fs.rd} = fs` yields a read-only view) |
| `FileEntry` | Handle to one file or directory, inheriting the access view of its originating `FileSystem` | `access(path)` |
| `Memory` | `recall`, `listMemories`, `searchMemory`, `recallClassified`, and related reads; mutating calls (`remember`, `rememberClassified`, `forget`) require a full view | Preamble `mem`, derived from `io` (`val rom: Memory^{mem.rd} = mem` yields a read-only view) |
| `MemoryEntry` | Handle to one memory key, inheriting the access view of its originating `Memory` | `memoryEntry(key)` |
| `Exec` | Process execution, paired with a full `FileSystem^` | Preamble `ex` (local and full modes) |
| `Network` | Outbound HTTP requests | Preamble `net` (full mode) |
| `UserIO` | Terminal output, user questions, TODO updates, and normal-model `chat` | Preamble `user` (always full) |

`UserIO` is decoupled from `IOCap` because communicating with the user is a conversation effect
rather than a machine effect, so reporting and questions remain available even in read-only mode.

### Read-only and full views

The stateful capabilities `FileSystem`, `FileEntry`, `Memory`, `MemoryEntry`, `IOCap`, and `UserIO`
each have two views under the Scala 3 nightly
[mutable-capability model](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/mutability.html):
the **bare** type (`FileSystem`, `IOCap`) is the **read-only** view, whereas `^` or `^{io}` (as
capable as `io`) is the **full** view. `Exec` and `Network` have no read-only view; a bare `Exec` is
already full. Mutating operations are declared as `update def` in the library and compile only
through a full capture set, enforcing read-only access at compile time rather than only at runtime:

```scala
val e: FileEntry^{fs} = fs.access("notes.md")   // as capable as `fs` itself
e.read()                                       // allowed through either view
e.write("hello")                               // compiles only with a full view
```

With a read-only `fs`, the compiler rejects the final line directly:

```
Cannot call update method write of e
since its capture set {e} is read-only.
```

The requirement propagates to user-defined helpers, so any `def` that mutates files must declare a
full capability in its signature
(`def save(path: String, text: String)(using fs: FileSystem^): Unit`).

### Capabilities cannot escape

Because capture checking tracks capabilities in *types*, the compiler tracks which values retain
which capabilities and rejects any value that would outlive its lexical scope. This static scope
discipline secures [`request*` blocks](#asking-for-more): a widened `FileSystem` lent to a block
cannot be stored in an outer `val`, returned from the block, or captured by an escaping closure.

The same type rules confine background monitors created with `addMonitor` (for watching a file,
build, or CI job and sending updates to the agent). A monitor may capture only `io`, capabilities
derived from `io`, and private state constructed inside its factory closure; it cannot print, ask
questions, request permissions, or retain a capability borrowed from a `request*` block. Monitors
run under configured permissions and session grants.

### Classified data

Capabilities restrict *effects*; confidentiality follows a separate, orthogonal boundary.
`readClassified(path)` returns a `Classified[String]`, whose `map` and `flatMap` callbacks may
capture only **read-only** capabilities (`T ->{any.rd} B`). Every untrusted outward channel requires
a *full* capability (`println`, `ask`, and normal-model `chat` require `UserIO^`; `write` requires
`FileSystem^`; `remember`/`rememberClassified`/`forget` require `Memory^`; `exec` requires `Exec^`
and `FileSystem^`; `httpGet` requires `Network^`), so none of them compiles inside `map`.

The agent can transform confidential data without observing it; `toString` always returns
`Classified(***)`. Authorized sinks are:

- `println` — displayed to the user as `[classified]` while the model sees `Classified(***)`
- `writeClassified` — writes to a classified path
- `rememberClassified` — stores in persistent classified memory
- `classifiedChat` — sends to an explicitly configured isolated `classifiedModel`
- `httpPostClassified` / `secretHeaders` — sends to an allow-listed host (any HTTP request carrying
  classified input returns a `Classified` response so a remote server cannot reflect a secret into
  plain output)

In the example below, `secrets/` is marked classified in project configuration, and the user asks
about a key the agent must not inspect:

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

● Your terminal shows the answer; on my side that line reads `Classified(***)`.
```

The type system enforces this boundary statically. Because every outward channel demands a full
capability while `map` admits only read-only captures, the compiler rejects leakage attempts across
terminal output, files, processes, and network requests:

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

`rs$line$3` is the REPL wrapper object for the preamble line that binds `user` (see
[the capability design](doc/capabilities-and-sandbox.md#the-capability-design)). Reading files inside `map`
compiles in every mode because reads need only the read-only view of `fs` and cannot exfiltrate the
secret.

### Runtime permissions

Types restrict which operations compile, but they do not encode your per-project policy. Every host
method therefore enforces the runtime permission policy for the target path, command, or host, and
rejects capabilities belonging to a closed `request*` scope. During compilation, an in-process
Scala 3 compiler plugin enforces a default-deny stdlib allowlist (blocking ambient I/O, processes,
networking, reflection, concurrency, and unsafe `catch` clauses via resolved compiler symbols and
types) in both safe and non-safe modes, and the sandbox class loader exposes only the JDK,
`scala.*`, and `atc.lib.*`. See [doc/capabilities-and-sandbox.md](doc/capabilities-and-sandbox.md#defense-in-depth) for
details.

---

## Modes: read-only, local, full

A **mode** controls which capabilities the REPL preamble binds in scope, limiting what agent code
can express before the runtime policy is even consulted:

| Mode | Capabilities granted |
|---|---|
| **read-only** | Read files and persistent memories, report output, ask questions |
| **local** | Also write files and memories, and run commands |
| **full** | Also make HTTP requests and use provider web search |

Restricting the mode removes capabilities from the preamble while keeping the conversation intact,
so the agent can still explain what it *would* do. The runtime policy enforces the same three levels
independently. Switch modes using `/mode`, **Shift-Tab** on an empty prompt, `--mode`, or `"mode"`
in configuration; changing modes restarts the REPL while preserving conversation history. The
default mode is `full`.

---

## Asking for more

Operations already permitted by configuration run immediately. When an operation is denied, the
error identifies the corresponding `request*` block, and the agent wraps only that operation:

```scala
requestFiles(".cache/atc", Access.Write, reason = "cache build outputs") {
  write(".cache/atc/out.txt", "done")     // a wider FileSystem^ is in scope inside the block
}
requestMemory("global/prefs", Access.Read, reason = "check user style preferences") {
  recall("global/prefs/scala")            // a wider Memory is in scope inside the block
}
requestExec(Set("npm *"), "install deps") { exec("npm", List("install")) }
requestNetwork(Set("api.github.com"), "check PRs") { httpGet("https://api.github.com/...") }
```

The interactive dialog offers five choices:

1. **Allow once** — grants access for this block only.
2. **Allow for this session** — keeps the grant active until ATC exits.
3. **Always allow in this project** — saves the rule to `.atc/config.json` (when eligible).
4. **Deny this request** — rejects the operation.
5. **Tell the agent what to change** — sends your feedback instead of granting access (for example,
   *"request only the first four commands; skip deployment"*), prompting the agent to revise its
   plan.

Granted capabilities cannot escape their block, and the host closes the scope on block exit.
`locked` rules cannot be widened, and `denyCommands` or `denyHosts` matches are rejected immediately
without prompting.

---

## Configuration

Configuration files are JSON documents merged across three layers:

| | Layer | File | Authority |
|---|---|---|---|
| 1 | global | `~/.atc/config.json` | May grant any permission |
| 2 | project | Nearest `.atc/config.json` at or above the working directory (`.atc/keys.properties` alone also marks a project) | May open **its own project** and tighten any rule |
| 3 | explicit | `-c <file>` | May grant any permission |

### Safe defaults and project trust

No permissions are built into the binary; anything not granted by configuration is denied. The
[global config template](app/resources/atc/config-template.json) sets safe defaults without opening
access: it defines provider presets, marks common credential paths as classified, isolates `.atc`,
denies `rm -rf *`, `sudo`, and bare shells, and grants no files, commands, or hosts. The
[project config template](app/resources/atc/project-template.json) opens a repository.

Because a project config lives inside the repository, it can grant file access only within that
repository, cannot relax global limits, and cannot alter a provider's endpoint or key. Grants
extending beyond the repository's files—pre-approved commands and hosts, `env` rules, a classified
model, provider web search, and project `.atc/keys.properties`—take effect only after ATC displays
them and you explicitly trust them; ATC re-prompts whenever those entries change. A project
configuration owned by another user is ignored. Exact merge semantics are documented in
[doc/configuration-and-providers.md](doc/configuration-and-providers.md#configuration-semantics).

### Example configuration

```json
{
  "model": "claude",
  "providers": {
    "anthropic": {
      "api": "anthropic",
      "models": {
        "claude": { "name": "claude-opus-5", "webSearch": true, "reasoning": "high", "contextWindow": "200k" }
      }
    },
    "ollama": {
      "api": "openai",
      "url": "http://localhost:11434/v1",
      "key": "ollama",
      "models": { "local": { "name": "llama3.1" } }
    }
  },
  "files": [
    { "path": ".",        "access": "write" },
    { "path": ".git",     "access": "read" },
    { "path": "secrets",  "classified": true },
    { "path": "~/notes",  "access": "read", "locked": true }
  ],
  "commands": ["git status", "git log"],
  "denyCommands": ["git push*", "git *--output*", "rm -rf *", "sudo", "sh", "bash", "zsh", "powershell"],
  "hosts": ["docs.scala-lang.org", "docs.oracle.com"],
  "mode": "full",
  "instructions": "Use 2-space indentation."
}
```

### Models and providers

A provider defines an endpoint (`api`, optional `url`, and `key`) along with its `models`; omit
`models` to discover models directly from the provider. Use `/providers` to enable, disable, or add
providers and models, `/model` to select a model, and `/effort` to adjust reasoning effort (both
persisted in the project config). `webSearch` enables provider-hosted web search where supported.

Choose **Refresh all models** in `/providers` or run `/providers refresh` to fetch the latest lists
and model details from enabled providers. Use `/providers refresh <name>` for one provider.
The VS Code **Providers** tab has the same controls. Refresh keeps your shortlist, aliases, and
explicit settings. If a provider fails, ATC keeps its last successful list.

Interactive ATC and VS Code refresh automatically discovered lists in the background at startup.
Providers with explicit model entries are checked on manual refresh. **Unavailable** means the
configured key is missing, the list request failed, or the provider omitted the model ID.
This is a warning. You can still select the model, or turn it off in `/providers` to hide it.

- **Keep real API keys out of config files:** Reference variables such as
  `"key": "${DEEPSEEK_API_KEY}"` from `.atc/keys.properties` or the environment, reserving literal
  keys for local placeholders like Ollama.
- **Classified model:** Configure `classifiedModel` only for an isolated deployment with no outbound
  network access; by default it is unset so classified data is never sent to a model. Use
  `/classifiedmodel` to select one or set `none`.

Every configuration option is documented in
[doc/configuration-and-providers.md](doc/configuration-and-providers.md#configuration-reference).

### Files, commands, hosts, and environment

- **Files:** Each rule specifies a gitignore-style `path` pattern (a bare name matches any path
  component; a pattern containing `/` resolves relative to the working directory, or the project
  root in a project config), an `access` level (`none`, `read`, or `write`), and optional
  `classified` and `locked` flags. Every rule covers the matched path and its subtree; effective
  access is the strictest matching ceiling, and unmatched paths receive no access.
- **Commands and hosts:** `commands` matches full command lines (`"git status"` also allows
  `git status --short`; `*` is a wildcard), and `hosts` matches hostnames by glob. `denyCommands`,
  `denyHosts`, and `denyEnv` override all allow rules, session grants, and open scopes. Because
  pre-approved commands run with your OS privileges outside file rules, allow specific subcommands
  rather than wildcards like `git *`, and inspect their options (`git diff` and `git blame` can read
  arbitrary files; `git log --output` can write them).
- **Child environment overrides:** Overrides passed via
  `exec(command, args, ExecOptions(env = Map("APP_ROOT" -> "./build")))`, `withEnv`, or `spawn` are
  governed by `env` (variable-name glob to allowed value glob or non-empty array of globs) and
  `denyEnv` (variable-name globs that can never be overridden without changing inherited values):

```json
{
  "env": { "APP_DIR_*": ["/nix/store/*", "./*"], "APP_MODE": "debug" },
  "denyEnv": ["APP_LOCKED", "LD_*"]
}
```

The global template blocks `LD_*`, `DYLD_*`, `PATH`, `BASH_ENV`, `GIT_CONFIG*`, `JAVA_TOOL_OPTIONS`,
`NODE_OPTIONS`, `PYTHONPATH`, and similar variables in `denyEnv`. Unmatched overrides require
separate `NAME=value command` authorization (via `requestExec(commands, reason, env = ...)`), and
the command itself always needs permission; treat `PATH`, `LD_PRELOAD`, and `GIT_CONFIG_*` with the
same caution as arbitrary code execution. Pattern semantics and Windows details are documented in
[doc/configuration-and-providers.md](doc/configuration-and-providers.md#file-rules-and-command-patterns).

### Conventions, skills, memory, and `/config`

- **Project instructions:** Accessible, unclassified `AGENTS.md` and `CLAUDE.md` files are loaded
  automatically as project conventions.
- **Reusable skills:** Markdown skills under `~/.atc/skills/` and `.atc/skills/` can be invoked as
  `/<skill> [args]`, loaded on demand via `readSkill` / `searchSkill`, or proposed via
  `createSkill`.
- **Persistent memory:** User-private memories live under `~/.atc/memory/` (partitioned into
  `project/...` per project and `global/...`), governed by `"memory"` rules and managed via
  `/memory`. Classified memories stay strictly out of plain recall, search, and the system prompt.
- **Session preferences:** Use `/config` to adjust non-policy settings (input prediction,
  notifications, web search, compaction, and API reference verbosity) for the current session or in
  either config file.

---

## Security model

The guarantees below rely on safe mode, the Scala compiler, the host implementation, and your
configured permission policy.

### Enforced restrictions

- **No ambient authority.** Agent-generated Scala can perform only effects authorized by the
  capabilities in scope. Calling an operation without its required capability fails at compile time.
- **Deny by default.** No policy is hard-coded into ATC. A file, command, or host is reachable only
  when explicitly permitted by configuration or a user grant.
- **Non-escaping scopes.** Widened capabilities lent to `request*` blocks cannot be stored,
  returned, or captured past block exit, and the host invalidates the scope on exit.
- **Typed confidentiality.** `Classified` values can be processed inside read-only computations
  without exposing their contents, and failures inside classified computations are contained rather
  than leaking as observable exceptions.
- **Deny precedence.** `denyCommands`, `denyHosts`, and `denyEnv` override every allow rule, session
  grant, open scope, and `--approve-all`.

### Assumptions and limits

- **You are trusted; the model is not.** ATC defends against a mistaken, confused, or
  prompt-injected *model* exceeding your granted permissions. It does not protect the machine
  against *you*: permissive configs, `--approve-all`, and interactive grants apply as specified.
- **Permitted commands run outside the sandbox with your OS privileges.** Capture checking governs
  agent-written Scala, not external binaries you authorize. Allowing `bash`, `sh`, `python`, `node`,
  `make`, or a `git` invocation that executes repository hooks grants unrestricted OS access outside
  capabilities, confidentiality tracking, and mode limits. **Pre-approve narrow subcommands
  (`git status`, `./mill app.test`); never grant a shell, interpreter, or broad wildcard (`git *`)
  over a tool capable of executing code.** Because even `git status` can invoke commands configured
  in repository metadata, keep every `.git` directory read-only (as the project template does). With
  git 2.38 or newer, ATC also configures git to reject implicit bare repositories.
- **Allowed hosts can receive data.** The agent can transmit any accessible data to an allowed host,
  including classified values through `httpPostClassified` and `secretHeaders`. Allow only hosts you
  trust to receive project data.
- **Your model provider receives non-classified context.** All non-classified context (prompts, read
  file contents, and command output) is sent to the configured provider. Set `classifiedModel` only
  for an isolated, effect-free deployment (such as a locked-down local model), or leave it unset.
- **Confidentiality tracking is termination-insensitive.** Capture checking blocks outward effects
  inside `Classified.map`, but pure code can still vary execution time, memory usage, or termination
  based on a secret. ATC does not defend against timing, resource, or termination side channels.
- **Trusted computing base.** The JVM, Scala compiler and capture checker, operating system,
  terminal library, host implementation, and ATC itself are trusted; a flaw in any of them (or in
  configuration) can weaken guarantees. Capture checking and safe mode are experimental Scala 3
  compiler features.

### Recommended practices

- Apply least privilege, and start in the most restrictive mode that fits your task (`readonly`,
  then `local`, then `full` when network access is required).
- Do not pre-approve shells or interpreters; list only the exact subcommands needed.
- Keep configurations concise and auditable; prefer targeted rules over broad wildcards.
- Keep credentials `classified`, keep `.atc` inaccessible to the agent (both templates do this), and
  leave `safeMode` enabled.
- Use `denyCommands`, `denyHosts`, and `denyEnv` to block sensitive operations unconditionally.
- For risky operations, prefer one-time grants over standing session grants. Reserve `--approve-all`
  for isolated sandboxes and CI environments.

---

## Using the terminal and CLI

### Shortcuts and output

| Key / Command | Action |
|---|---|
| `/help` | List all slash commands and shortcuts |
| `/` | Open inline slash-command completion (`Tab` cycles, `↑`/`↓` navigate, `Enter` runs) |
| `Shift-Tab` | Cycle sandbox modes (`readonly` / `local` / `full`) on an empty prompt |
| `Shift-Enter` | Insert a newline in the prompt |
| `Ctrl-C` | Interrupt the active turn |
| `Ctrl-D` | Quit ATC |
| `Ctrl-O` | Toggle expanded streaming of code, output, full diffs, and reasoning |
| `1`–`N` | Quick-select options in short dialogs such as permission prompts |
| `/output <n>` | Display any retained tool run in full |

Completed tool runs collapse to compact summaries with bounded inline diff previews for text file
edits.

### Steering, pastes, and images

- **Mid-turn steering:** While the agent is working, type and submit a steering message (edit or
  discard the draft with `Backspace`, `Ctrl-W`, `Ctrl-U`, or `Esc`); it is delivered before the next
  tool call.
- **Long pastes:** Large pastes collapse into clean placeholders such as
  `[Pasted text #1: 120 lines]` in the input buffer while sending the full text.
- **Image attachments & vision:** Attach images with `/image <path>` (alias `/attach`), `Ctrl-V`
  (clipboard), or drag-and-drop onto the terminal; the agent can also inspect readable, unclassified
  images from the REPL via `viewImage`. Large images are automatically resized and compressed,
  classified paths are guarded, and saved sessions replace binary payloads with compact metadata
  placeholders.

### Sessions, monitors, and terminal integration

- **Resumable sessions:** Interactive sessions auto-save after each turn, and the next interactive
  start in the same directory offers to resume.
- **Background monitors & footer:** Background monitor messages trigger a turn when the agent is
  idle and the prompt is empty; use `/monitors` to inspect or stop them. The status footer shows
  context usage, expanded-view status, and live process and monitor counts.
- **Notifications & titles:** ATC notifies you when a turn finishes or awaits input, emits Program
  Status Protocol updates for supporting terminals, and titles the terminal tab (and tmux window)
  `atc · <directory>` with live status indicators. Use `/title <name>` (or `setTitle`) to rename it
  for the session.

### Non-interactive mode (`-p`)

In `-p` mode, ATC never prompts: unpermitted operations fail immediately unless `--approve-all` is
passed (intended only for trusted environments). Pass repeatable `-i` / `--image <file>` flags to
attach images to a `-p` request (or pre-stage them on interactive startup). By default, the final
answer goes to stdout while notices, tool blocks, and statistics go to stderr; with `--output json`,
structured JSONL events (`start`, `tool_start`, `tool_end`, `delta`, `result`, …) are emitted to
stdout instead.

---

## Further reading & license

- [doc/development.md](doc/development.md) — architecture, capability design internals, full
  configuration reference, and building from source.
- [vscode/README.md](vscode/README.md) — VS Code extension settings, building, and packaging.
- [License](LICENSE) — Apache-2.0.
