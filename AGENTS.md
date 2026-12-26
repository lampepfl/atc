# AGENTS.md

Guide for coding agents and contributors working on **ATC (Agent with Tracked Capabilities)**.

## Project overview

ATC is a safety-first interactive coding agent for the terminal and VS Code. Instead of running raw shell strings directly, the agent executes small Scala 3 snippets in a persistent in-process REPL against a capability-typed API for files, processes, HTTP requests, persistent memory, skills, and user interaction.

- **Static checks (`lib/`):** Scala 3 capture checking and safe mode restrict which capabilities code can use or retain and block ambient JDK APIs. Secret files and memories remain wrapped in `Classified[T]`.
- **Runtime enforcement (`app/`):** The host enforces deny-by-default permission policies, path/scope boundaries, and secret isolation, while driving the LLM loop and the agent server (`--server`, alias `--ide`), whose JSONL protocol every client uses.
- **Terminal client (`tui/`):** Scala Native binary `atc-tui` that spawns the agent server and renders its events. It also compiles for the JVM, where the JAR runs it in-process beside the server (on Windows or when no native build is available).
- **Shared code (`shared/`):** Wire protocol and small helpers, compiled for both the JVM and Scala Native.
- **VS Code extension (`vscode/`):** TypeScript extension host and webview talking to `atc --ide`.
- **Launchers & docs:** Unix/Windows wrappers (`atc`, `atc.ps1`, `start.sh`, `start.ps1`), wrapper tests (`tests/`), user docs ([README.md](README.md)), and detailed architecture/design docs ([doc/development.md](doc/development.md)).

### Module layout

- `lib/src/atc/lib/` — capability types, data types, domain API traits, and `Interface` (compiled with capture checking; keep free of external dependencies).
- `shared/src/atc/` — `protocol/` (`ServerEvent`, `ClientMessage`, `Wire`), the `SlashCommand` table, text and lock helpers. `src-jvm`/`src-native` hold platform differences.
- `tui/src/atc/` — `client/` (`TerminalClient`, `Launch`) and `ui/` (`Tui` and its components); `tui/test/src/atc/` mirrors it and runs on both platforms.
- `app/src/atc/` — root entry points (`Main`, `Cli`, `SessionCore`, `SandboxRepl`, `Models`, `ApiReference`) and packages: `agent/`, `commands/`, `concurrent/`, `config/`, `host/`, `llm/`, `memory/`, `perms/`, `platform/`, `sandbox/`, `server/`, `skills/`.
- `app/test/src/atc/` — munit suites mirroring `app/src/atc/`.

Read [doc/development.md](doc/development.md) for architecture details, JVM settings, and subsystem docs before making deep changes.

## Build and verification

Requires **JDK 21+** (use `.\mill.bat` on Windows).

```bash
./mill app.compile
./mill app.test
./mill shared.jvm.test + tui.jvm.test
./mill shared.native.test + tui.native.test   # needs clang
./mill app.test.testOnly atc.sandbox.ReplInterruptionSuite
./mill __.checkFormat          # or ./mill __.reformat
./mill dist
./mill distTui                # native terminal program; needs clang
python3 tests/tui_pty_test.py --mode both
bash tests/atc_test.sh
npm --prefix vscode run typecheck && npm --prefix vscode run build && npm --prefix vscode test
```

Use the `echo` provider for local testing without API keys (`run: 1 + 1` exercises the REPL). Never print `.env` or key-file contents.

## Coding standards

### Modern Scala 3 style
- Use idiomatic Scala 3 syntax: indentation-based blocks (`if ... then`, `for ... do`, `match`), `enum`, `given`/`using`, extension methods, creator applications (omit `new`), and immutable data models.
- Respect strict compiler settings: `-Yexplicit-nulls` (check nullable Java results before `.nn`), `-Wsafe-init`, and capture checking in `lib/`.
- Follow `.scalafmt.conf` (120 columns, 2-space indent). Format `lib/src/atc/lib/*.scala` manually because Scalafmt's parser does not support capture-checking syntax.

### Clean, maintainable, and pragmatic design
- **Keep code clean and well-organized:** Keep classes, functions, and packages cohesive and place new code in the existing owning package.
- **Design for reuse, avoid over-engineering:** Reuse existing shared abstractions (`SessionCore`, `HostPaths`, `Platform`/`PlatformPath`, `ScalaSource`, `StateRef`, `LatestTask`, `Locks`) before adding new ones. Solve the concrete problem cleanly—do not introduce speculative layers, extra indirection, or premature abstractions.
- **Sources shared with Scala Native** (`shared/src`, `tui/src`) must also compile with a released Scala compiler (`Versions.scalaForNative`): avoid JLine, Ox, virtual threads, and `java.util.Locale` (use `Letters.lowerCase`).
- **Prefer immutable state and clear boundaries:** Keep Scala string literals (`ScalaSource.stringLiteral`), JSON encoding, shell quoting, and terminal escaping strictly separate.

### Comments
- Explain *why*, non-obvious invariants, contracts, and edge cases concisely—do not narrate what the code already says.
- Keep comments accurate and avoid verbose explanations or stale references.
- In `lib/src/atc/lib/*.scala`, document public API contracts with `// @...` directives (`@api`, `@short`, `@full`, `@code`, `@modes`, etc.), which `ApiReference` bundles into the model prompt (`ApiReferenceSuite` enforces coverage).

## Key invariants

- **Capabilities & `Classified`:** Capability-taking API methods use overloads rather than default arguments (default wrappers can evade capture checking). Preserve full capabilities on outward effects and the read-only capture contract of `Classified.map`. Nothing thrown inside a classified callback may escape as a plain exception or observable flag, except stop signals (`ThreadDeath`, `InterruptedException`).
- **Host & permissions:** Enforce path resolution, classification, and scope lifetime at host boundaries. Project grants apply only inside the project root; deny lists and locked rules always win. `.gitignore` affects listing visibility only.
- **Concurrency:** Prefer immutable snapshots in `StateRef`, Ox channels/virtual threads, and `ReentrantLock` (`Locks.withLock`) over `synchronized` monitors. Keep Scala compiler execution (`ReplSession`, `SandboxRepl`) and interruptible HTTP/2 SDK workers (`ModelRequest`, `LatestTask`) on platform threads.
- **Protocol:** A change to `shared/src/atc/protocol` also goes into `vscode/src/protocol.ts`; keep new fields optional, since the extension is released separately from the jars.
- **Conversation & terminal safety:** Preserve tool-call / tool-result pairing across trimming, compaction, interruption, and session restore. Sanitize external text only at terminal display boundaries while preserving original text for model-visible results and saved history.

## Tests and documentation

- **Tests:** Extend the suite that owns the behavior using shared fixtures (`TestEnv`, `ScriptedModel`, `ProcessFixture`, `LocalServer`, `TestTerminal`, `VirtualTerminal`, `FakeServer`, `ServerFixture`). Keep tests parallel-safe and offline (no real API keys or live internet). Run sandbox and capability suites after compiler or `lib/` changes.
- **Keep `README.md` simple:** Keep [README.md](README.md) concise and user-focused—only add information users genuinely need (installation, core usage, essential configuration, high-level safety model). Put detailed design rationale, internal settings, and implementation notes in `doc/` instead.
