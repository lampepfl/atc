# ATC development guide

This guide covers the build, architecture, implementation constraints and tests. The
[README](../README.md) covers installation, configuration and the agent-facing API.

## Contents

- [Building and running](#building-and-running) — JDK, Mill commands, start scripts and [JVM settings](#jvm-settings).
- [Architecture](architecture.md) — module map, `SessionCore`, agent turn loop, context fitting, compaction, sessions and input prediction.
- [Capabilities and sandbox](capabilities-and-sandbox.md) — capture-checking background, capability design, classified data, `SandboxPlugin`/`SandboxPolicy` defense in depth, REPL execution and the permission policy algebra.
- [Configuration and providers](configuration-and-providers.md) — layered merge semantics, project trust, full configuration reference, preset model catalog, file/memory/command rules and LLM provider adapters.
- [Host, memory and skills](host-memory-and-skills.md) — host file/process/network/parallel operations, background monitors, persistent user-private memory (`memory/`) and skill discovery/authoring (`skills/`).
- [Server, terminal and IDE](terminal-and-ide.md) — the agent server and its JSONL protocol (`server/`, `shared/`), the Scala Native terminal client (`tui/`), streaming/Markdown/menus and the VS Code extension (`vscode/`).
- [Testing and releases](testing-and-releases.md) — test suite organization, shared fixtures, coding conventions, Unix/Windows wrappers, CI and release publishing.

## Building and running

Use JDK 21 or newer and the included Mill launcher. `build.mill` pins Mill, the Scala
nightly compiler and dependencies. Capture checking and safe mode require that compiler;
compiler upgrades must pass the capability and sandbox suites.

```bash
./mill app.compile
./mill app.test
./mill app.test.testOnly atc.sandbox.ReplInterruptionSuite
./mill app.test.testOnly atc.sandbox.ReplSessionSuite
./mill app.test.testOnly atc.sandbox.ReplSessionSuite -- '*timeout*'
./mill app.jarTest.testOnly 'atc.llm.*'       # provider suites against the packaged jars
./mill __.checkFormat
./mill __.reformat
./mill shared.jvm.test + tui.jvm.test          # protocol and terminal client on the JVM
./mill shared.native.test + tui.native.test    # same suites compiled as native code
./mill dist
./mill distTui               # native terminal client binary
bash tests/atc_test.sh
./tests/atc_test.ps1          # Windows PowerShell / PowerShell 7
npm --prefix vscode run typecheck
npm --prefix vscode run build
npm --prefix vscode test
```

On Windows, replace `./mill` with `.\mill.bat`. Tests run serially there because Mill's
parallel queue can duplicate compiler-intensive suites. Mill waits a fixed 10 seconds for
its daemon to start, which a cold Windows runner sometimes misses, so CI runs Mill there
with `--no-daemon`. Pass that flag first whenever the daemon cannot start. The permission
and provider suites start local HTTP servers and need permission to bind a loopback socket.

`dist` writes `atc.jar` and `atc-lib.jar` to `out/dist.dest/`, the files a release carries.
The Unix `atc` wrapper and the Windows `atc.ps1` wrapper download them and start Java
themselves. The version comes from `atc/version.txt` in the application JAR. To keep `atc.jar`
compact while staying on the official `openai-java` and `anthropic-java` SDKs, `app` excludes
build-only/unused assembly entries (`.tasty`, Maven/Kotlin/native-image metadata, and
`scala3-repl`'s unused `io.get-coursier:interface` dependency) and runs build-time shrink-only
ProGuard (`-dontoptimize -dontobfuscate`, keeping `atc.**`, core SDK plumbing, and all members
of reachable SDK models) over the SDK JARs (`app.shrunkSdkJar`); `atc-lib.jar` keeps all
`.tasty` files intact for REPL compilation, and provider adapters construct the specific SDK
service implementations (`ResponseServiceImpl`, `ChatCompletionServiceImpl`, `MessageServiceImpl`,
`ModelServiceImpl`) directly from `ClientOptions` so unused endpoint trees stay unreachable.
`app.test` runs on the full SDKs, so `app.jarTest` runs the same suites on the packaged JARs; run
its provider suites after changing an SDK version, the ProGuard rules or the assembly exclusions.

`distTui` links the terminal client with Scala Native as `out/distTui.dest/atc-tui-<os>-<arch>`
for the host platform. It requires [clang](https://scala-native.org/en/stable/user/setup.html)
on Linux or macOS. Without a native binary everything still runs: the JARs include the same
terminal client for the JVM. Native modules use a released Scala compiler (`Versions.scalaForNative`)
because Scala Native does not publish a compiler plugin for the pinned nightly.

`./start.sh` and `.\start.ps1` rebuild stale distributions, load `.env`, and launch ATC
through the wrapper. `start.sh` also builds the native terminal client when `clang` is
installed, then invokes `atc run` with `ATC_CACHE_DIR` pointing at the
distribution, while `start.ps1` sources `atc.ps1` and calls `Start-Atc`. Before building,
both scripts read only `ATC_SKIP_BUILD` from the environment file so a Mill daemon started
during the build never inherits API keys. A distribution is considered stale when any file
under `build.mill`, `app/src`, `app/resources`, `lib/src`, `shared`, or `tui` (excluding tests) is newer than
`out/dist.dest/build.stamp`, written after each successful build (the stamp is used because
Mill skips rewriting JARs whose inputs are unchanged). Environment files contain literal
`KEY=value` pairs without shell expansion, and non-empty exported variables take
precedence. Application arguments pass through verbatim. Builds run inside the checkout,
while ATC retains the caller's launch directory unless `-C` overrides it.

| Variable | Purpose |
|---|---|
| `ATC_MODEL`, `ATC_CONFIG`, `ATC_CWD` | Start-script defaults for `-m`, `-c`, and `-C` |
| `ATC_ENV_FILE` | Alternative environment file |
| `ATC_SKIP_BUILD=1` | Skip the start script's rebuild check |
| `ATC_JAVA_OPTS` | Additional JVM flags for every launcher, applied after defaults and before CLI `-Xmx`/`-Xms` |
| `-Xmx<size>`, `-Xms<size>` (launcher arguments) | JVM heap flags stripped from application arguments by `atc` and `atc.ps1` (never from option values such as `-p`) and passed last to `java` so they take precedence |
| `ATC_TUI` | Path to a native terminal client binary, or `jvm` to run the in-JVM client (`atc`, `start.sh`) |
| `ATC_STARTUP_CACHE=0` | Disable the JVM startup cache (`atc`, `start.sh`) |
| `ATC_DEBUG` | Enable stack traces and stream/terminal diagnostics (terminal control sequences are stripped from logged text) |
| `ATC_ASCII` | Select ASCII terminal glyphs |

### JVM settings

Every launcher starts the JVM with `-Xms256m -Xmx2g -Xss4m -XX:-UsePerfData`
(`DEFAULT_JVM_OPTS` in `atc`, invoked by `start.sh`; matching `Get-JvmOptions` in
`atc.ps1`, invoked by `start.ps1`, and mirrored by `vscode/src/launcher.ts`).
`VERSIONED_JVM_OPTS` adds `--sun-misc-unsafe-memory-access=allow` on Java 23+ (because
Scala's `LazyVals` use `sun.misc.Unsafe`, which otherwise emits four JEP 471 warning lines
on every launch) and `--enable-native-access=ALL-UNNAMED` on Java 24+ (because the JVM
terminal client loads JLine's native library under JEP 472). With the distribution JAR and the echo model on
JDK 25, a 100-turn session of file reads, writes, and commands keeps 130 to 230 MB live and
runs down to `-Xmx192m`, leaving substantial headroom at 2 GB. The 2 GB cap also bounds
runaway sandbox allocations: a single snippet allocating a large vector reaches 5 GB under
the JVM's default quarter-of-RAM limit, whereas under 2 GB it throws `OutOfMemoryError`
within five seconds and the session recovers. `-Xss4m` gives the compiler's recursion guard
room to report a 3000-term expression that overflows Linux's 1 MB default stack; stacks are
only reserved in virtual address space.

The **startup cache** cuts cold startup roughly in half (from 2.6 s to 1.3 s, with 30%
less CPU over a session because the JDK 25 cache carries method profiles). It uses an AOT
cache on Java 25+ (`-XX:AOTCacheOutput=` to build, `-XX:AOTCache=` to load) and a dynamic
CDS archive on Java 21 to 24 (`-XX:ArchiveClassesAtExit=` / `-XX:SharedArchiveFile=`).
Because both formats bind strictly to the exact JARs, JDK, and JVM options (and stale CDS
archives produce JVM errors rather than regenerating), launchers load a cache only when it
is verified current. `~/.atc/jars/startup/key.txt` (`out/dist.dest/startup/` for
`start.sh`) records `java -version`, the release marker, default and version-gated JVM
options, `ATC_JAVA_OPTS`, and CLI `-Xmx`/`-Xms` flags; the cache is current when the key
matches and no JAR is newer. Otherwise a single echo-model training run (`-p 'run: 1 + 1'`
with output discarded) populates the cache under those exact options. If training produces
no archive, the key is still recorded to avoid retrying until the JDK, release, or options
change. The cache is purely an optimization: an unwritable cache directory falls back to
normal startup, and an interrupted training run removes its temporary directory. Java
version detection parses the ` version "` line of `java -version` because
`JAVA_TOOL_OPTIONS`, `_JAVA_OPTIONS`, and `JDK_JAVA_OPTIONS` emit a preceding `Picked up`
line. `atc self uninstall` removes the cache along with the JARs. `-XX:TieredStopAtLevel=1`
(60% less CPU, 50% slower steady-state compilation) and `-XX:+UseSerialGC` (200 MB lower
RSS, 5x GC pause time) were benchmarked and left configurable via `ATC_JAVA_OPTS`.

For development without packaging, use `./mill -i app.run`. For manual REPL checks,
`./mill app.test.runMain atc.Scratch file.scala` evaluates snippets separated by `// ---`.
An `echo` provider supports local testing: `run: <Scala code>` invokes the REPL; other
requests are echoed. It needs no API key or network connection.
