# Testing, conventions, wrappers and releases

Back to [Development guide](development.md).

## Testing and conventions

Scala tests use munit under `app/test/src/atc`, organized into subpackages mirroring
`app/src/atc`. Extend the suite that owns the behavior rather than adding ad-hoc test files:

- `atc` (root): CLI parsing, startup/first-run setup, `--output json` reporting, `ApiReference`
  completeness, `Json`, `TextFiles`, and `Debug`.
- `sandbox/`: compiler boundaries, capture-checked capability rules, sandbox modes,
  `SandboxPlugin`/`SandboxPolicy` AST checks, classloader isolation, and REPL execution and
  interruption (`ReplInterruptionSuite` must also pass when run in isolation).
- `perms/`: policy algebra, file/memory/exec/network/env enforcement, scopes, and `.gitignore`
  visibility.
- `host/`: direct host API calls, text editing, classified boundaries, monitors, and process
  streaming/termination.
- `memory/` & `skills/`: persistent memory partitioning/privacy, skill discovery/expansion,
  `SkillManager`, and `SkillWriter` diffs/rollback.
- `config/`: config JSON parsing, `atc-config.schema.json` parity, layer merging, project
  trust, saved project rules, provider edits, presets, and conventions.
- `llm/`: model catalog, request cancellation, HTTP/SDK provider adapters against local
  servers, ChatGPT OAuth/refresh locking, Claude Code / Antigravity scripted CLI protocols,
  and image processing.
- `agent/`: pure in-memory loop contracts (`AgentCoreLoopSuite`), REPL-backed loop tests,
  end-to-end echo-model turns, completion policy, context fitting/compaction, prompts,
  tool output, input prediction, and session checkpoints.
- `commands/` & `server/`: slash command parsing/completion/execution, config/memory/skill
  command logic, end-to-end in-process server tests for the extension (`AgentServerSuite`)
  and for terminal-client protocols (`ServerTerminalSuite`), and cross-platform in-process
  `Launch` + `Tui` + `TerminalClient` + `InProcessServer` + `AgentServer` integration tests
  (`TuiIntegrationSuite`, driven over `VirtualTerminal`).
- `platform/`: platform path rules, owner-only files, and native process checks.

`shared/test` and `tui/test` run on the JVM and as native code from the same sources (with
platform-specific tests in `tui/test/src-jvm` and `tui/test/src-native`):

- `shared/test`: the wire format (`WireSuite`), formatting (`FormatSuite`), and shared CLI/case
  helpers (`CommandLineSuite`).
- `tui/test/src/atc/ui`: terminal components, layout/wrapping, Markdown/highlighting,
  menus/dialogs, the line editor (`LineBufferSuite`, `PromptHistorySuite`, `PromptReaderSuite`),
  live thinking/tool views (`ThinkingViewSuite`, `ToolBlockSuite`), and alerts/notifications,
  backed by `TestTerminal` and the 2D VT100 `VirtualTerminal`/`ScreenEmulator`.
- `tui/test/src/atc/client`: `TerminalClient` against a scripted `FakeServer`, `StagedImagesSuite`,
  and `LaunchSuite`.
- `tui/test/src-jvm` & `tui/test/src-native`: platform-specific terminal and child-process tests
  (`JvmTerminalSuite` and `ChildServerSuite`).

Shared test utilities live under `app/test/src/atc`:

- `TestEnv` & `ScriptedPrompter` — temporary root (cleaned on JVM exit via `TestEnv.tempDir`),
  recording host ports, `env.reset()` for per-test state isolation, `defaultDecision`,
  `env.scalaString(...)`, `TestEnv.noopHost`, and `TestEnv.reveal`.
- `TestHelpers.scala` — `TestPipe` (thread-safe in-memory byte pipe), `TestImages` (headless
  synthetic PNG/JPEG/GIF/BMP encoding), and `eventually` polling helper.
- `ReplAssertions` — `assertOk` and `assertFails` for sandbox REPL snippets.
- `ProcessFixture` (`TestProcess`) — portable child-JVM commands (`echo`, `cat`, `sort`,
  `sleep`, `fail`, `value`, `env`, `pwd`) and `ProcessFixture.javaCommand`; reserve OS-native
  commands for `platform.PlatformProcessSuite`.
- `agent.AgentFixtures` — `ScriptedModel`, `RecordingUI`, and `completion`.
- `llm.LocalServer` — local loopback HTTP server (`withServer`, `withHandler`, `start`) so
  provider and network tests never contact the internet.
- `server.ServerFixture` — an in-process agent server driven over JSONL.

Keep tests parallel-safe: never mutate process-global `System.out`, `System.err`, or shared
system properties in parallel suites (inject streams/lookups or isolate in a child JVM),
always close `ReplSession`, `StatusLine` and `Alerts` resources (`Using.resource`
or `afterAll()`), reuse suite-level REPL sessions where safe, and prefer latches/`eventually`
and injectable zero delays over blind `Thread.sleep` waits.

Launcher, PTY terminal-emulator, and extension tests:

- `tests/tui_pty_test.py` — general real-PTY terminal-emulator end-to-end suite (Python 3
  stdlib only, 2D VT100 screen emulator + POSIX PTY/job control) that drives both the Scala
  Native (`atc-tui-*`) and in-JVM (`atc.jar`) terminal clients through interactive REPL turns,
  menus, permission prompts with live `TIOCSWINSZ`/`SIGWINCH` resizes, Ctrl-L, Ctrl-C
  interruption, Ctrl-D exit, `SIGTERM` terminal restoration, native Ctrl-Z `SIGTSTP`/`SIGCONT`
  suspend/resume, and non-TTY/CLI passthrough modes (`--mode both|native|jvm`).
- `tests/atc_test.sh` — tests the Unix `atc` wrapper and `start.sh` using temporary files and
  stubbed downloads/Java.
- `tests/atc_test.ps1` — tests `atc.ps1` and `start.ps1` under Windows PowerShell 5.1 and
  PowerShell 7 without touching the registry.
- `npm --prefix vscode test` — runs VS Code extension unit tests (`hostSecurity`,
  `pathPolicyGuard`, `launcher`, `protocol`, `webview` modules) and live integration tests
  against `out/dist.dest/atc.jar --ide`.

Coding conventions:

- All Scala modules enable explicit nulls (`-Yexplicit-nulls`) and safe initialization
  (`-Wsafe-init`); check nullable Java results before `.nn`.
- Use `inline` only for small predicates, conversions and wrappers whose expansion removes a
  closure (such as `Debug.log`'s message); keep larger methods and capability boundaries
  ordinary, since an `inline` parameter is evaluated at each use.
- Use `Platform` and `PlatformPath` for OS decisions and `ScalaSource.stringLiteral` (never
  `ujson.write`) for generated Scala string literals. Keep model/provider escaping, shell
  quoting, and terminal sanitization strictly separate.
- Scalafmt uses a 120-column configuration preserving existing layout. `lib/src/atc/lib/*.scala`
  files are excluded because Scalafmt's parser cannot read capture-checking syntax; format
  them manually. Preserve capability regression tests when editing `lib/`.

## Wrappers, releases and CI

The Unix `atc` wrapper installs to `~/.local/bin` and keeps the JARs and the startup cache
in `~/.atc/jars`; `ATC_INSTALL_DIR` and `ATC_CACHE_DIR` override those locations. Release
downloads require SHA-256 digests for every asset. Releases also include a native terminal
binary per supported platform (`atc-tui-<os>-<arch>`), which is optional: if a release has no
binary for the current platform, or the binary cannot start on this host (for example due to an
older glibc), the wrapper falls back to the in-JVM terminal client. Metadata uses jq when available and a
field-order-dependent fallback otherwise. A cache marker records `release-id|tag`; verified
updates replace it with the downloaded artifacts. While the JARs are moved into place the
marker reads `incomplete`, which a launch refuses, so an interrupted update cannot start a new
application JAR with an old library JAR; a cache without a marker still launches. `atc setup`
appends a marked snippet that puts the install directory on `PATH` to each existing rc file
of the user's shell (`.zshrc` and `.zprofile` for zsh, `.bashrc`, `.bash_profile` and
`.profile` for bash, `.profile` otherwise), creates the first of them when none exists, skips
a file that already has the snippet or names the directory, and warns about a file it cannot
write; for fish, which reads none of these files, it prints the `fish_add_path` command.
Uninstall validates the cache root and removes only ATC-owned artifacts, the snippet from all
five files and the `self-check` stamp, keeping configuration and unrelated files. A
directory-name prefix alone does not prove ownership, so `dev.notes` and `download.notes`
stay, in a custom cache location too. Temporary download and development directories are
cleaned by the operation that creates them.

Interactive starts look for updates before Java launches. The check needs terminal stdin
and stderr and is skipped for `ATC_CHECK_UPDATES=0`, `-p`, help, version and initialization
flags. The release offer needs a recognized release marker (unknown and development markers
are left to `atc update`). GitHub metadata uses a two-second connection timeout and a
five-second total timeout, and lookup failures are ignored. Stable `vMAJOR.MINOR.PATCH`
tags are compared numerically, and a release without both JAR assets is not offered. The
prompt defaults to No, and approval installs the release that was shown without another
lookup. Download and checksum errors stop that upgrade before Java starts; declining or a
failed metadata check starts the current installation. The updater checks critical failures
explicitly because Bash conditional callers can disable `errexit`.

The same check then offers a newer wrapper, at most once a day (the `self-check` stamp is
touched before the check, so a failed download or a declined offer also waits a day) and
only when the running script is the installed one at `INSTALL_PATH` and neither is a
symlink, so a checkout's copy, also one `INSTALL_PATH` links to, is never overwritten. It
stages GitHub's `atc` with the download and `bash -n` check of `atc self update`, compares it
with `cmp`, and on `y` moves it into place; bash keeps reading the running script from its
old inode, so the new wrapper takes effect at the next start. A download that fails skips the
offer instead of ending the launch, and an interrupted download or prompt removes the staged
file. `atc dev <checkout>` copies an existing local distribution and records `dev|<checkout>`;
it does not build, and `atc update` replaces it with a release.

`atc setup` and `atc update` (also the first run's download and an accepted startup offer)
show their progress on the tower of the startup banner (`Banner.tower`), one part per stage
lit bottom up: the base for setup's checks (Java, the wrapper, `PATH`) or, for an update,
the installed release; the shaft for the download, filled in eighths of a row from the bytes
on disk against the assets' `size` fields; the cab for the checksums; the beacon once the
release is installed. A part waiting its turn is drawn with the thin twin of its glyphs, so
lit and unlit differ without color (`NO_COLOR` keeps bold and dim), and a successful run
ends on the banner's tower. The steps append `key=value` lines to a state file in a temporary
directory, and a background renderer redraws the rows that changed about 20 times a second
on stderr, so no step waits for a frame and a stalled download still animates; curl's own
meter is off while the tower is up. A failure turns the part it stopped at red, puts the
lights out and prints the error below the tower; an interruption (INT, TERM, HUP) dims it,
restores the cursor, removes the state directory and exits 130. The tower needs stdout and
stderr on a terminal and 54 columns; 24 to 53 columns get one status line per step, and a
pipe, `TERM=dumb`, `CI` or `ATC_NO_ANIMATION=1` get the plain progress lines. Glyphs follow
the banner: box drawing for a UTF-8 locale, its ASCII tower otherwise. The renderer is plain
Bash 3.2, and `tests/atc_test.sh` renders frames headlessly to check them.

The Windows wrapper, `atc.ps1` at the root, follows the Unix one. It runs under Windows
PowerShell 5.1 and PowerShell 7 and stays ASCII, since Windows PowerShell reads a script
without a byte order mark in the system code page. `setup` writes the wrapper and an
`atc.cmd` shim (which starts it with `-ExecutionPolicy Bypass`) to `%USERPROFILE%\.atc\bin`
and appends that directory to the user `Path` in the registry, keeping the value's
`REG_EXPAND_SZ` type and its unexpanded `%VARIABLE%` entries, then broadcasts
`WM_SETTINGCHANGE` so new terminals see it. It installs the two JARs in
`%USERPROFILE%\.atc\jars`, requires SHA-256 digests for both, and starts Java itself
(`Start-Atc`) with the JVM options of the Unix wrapper. The marker is overwritten with
`incomplete` before the verified files are moved into place and updated to the release key
after, and a run without a complete install downloads the latest release first. Windows does
not replace a JAR that a running ATC holds
open, so an update checks that the files can be opened exclusively before downloading, and
the startup offer is skipped while they cannot. The startup check has the Unix conditions.
There is no `dev` command, startup cache or daily wrapper check; `atc self update` replaces
the wrapper after parsing the download. Java runs in the JAR directory, and `Start-Atc`
passes the application arguments and the launch directory through private `ATC_INTERNAL_*`
environment variables, which keep the Unicode and quotes a Windows command line can lose.
`atc.ps1` draws the same tower, frame for frame (change both renderers together). Its
renderer, the `*-Tw*` functions, runs in a runspace of its own and reads a synchronized
hashtable that the steps update; `Save-Url` streams each download with per-hop HTTPS
redirect validation and counts its bytes there, waiting on asynchronous reads in short slices
so Ctrl+C still works on a stalled network. Box drawing needs a UTF-8 console output encoding
(`chcp 65001`); other code pages get the ASCII tower, and a console without VT support
(`$Host.UI.SupportsVirtualTerminal`) gets the plain lines. Setup continues without a usable
Java, as before, and keeps the Java segment red.

CI (`.github/workflows/scala.yml`) builds distributions and runs Scala tests (both full
`app.test` and isolated `atc.sandbox.ReplInterruptionSuite`) plus the VS Code extension
typecheck, unit tests, and live `atc.jar --ide` integration tests on Linux, macOS and
Windows. Linux and macOS also build the native terminal program, run the `shared` and `tui`
suites as native code, and run the real-PTY terminal-emulator test suite
(`tests/tui_pty_test.py --mode both`) against both the native binary and the JVM JAR. Linux
also checks Scala formatting, verifies that `vscode/package.json` matches
`Versions.atc`, and packages a `.vsix` artifact (`atc-vscode-vsix`) for non-release builds;
Unix jobs run the Bash wrapper tests (`tests/atc_test.sh`), and the Windows job runs the
PowerShell wrapper tests (`tests/atc_test.ps1`) under Windows PowerShell and PowerShell 7.
Published release tags must match `Versions.atc` and `vscode/package.json` (with an optional
`v` prefix). After the platform jobs succeed, `build-release-jars`, `build-release-tui`, and
`build-release-vsix` build the two JARs, one native terminal binary per supported platform (on
the oldest runner images for glibc/macOS compatibility), and the `.vsix` package in separate
cache-free jobs with read-only access. `build-release-tui` also runs on pull requests so build
regressions on release-only targets are caught before cutting a release. `publish-release`, the
only job with `contents: write`, uploads all assets to the GitHub release without running project
code—uploading the JARs last so launchers never observe a partial release. Once `publish-release` succeeds,
`publish-vscode-marketplace` (scoped to the `vscode-marketplace` GitHub environment with
`id-token: write` only, and running no project code) publishes the exact packaged `.vsix` to
the Visual Studio Marketplace via OIDC Trusted Publishing
(`vsce publish --oidc --skip-duplicate --packagePath ...`, adding `--pre-release` for
pre-releases). The workflow also supports manual `workflow_dispatch` with a release `tag`
(and optional `pre_release` flag) to build the tagged `.vsix` and publish it to the
Marketplace without re-running the full release pipeline. A release is public before its JARs
are attached; both wrappers then say to try again.
