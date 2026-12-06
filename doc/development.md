# ATC development guide

This guide covers the build, architecture, implementation constraints and tests. The
[README](../README.md) covers installation, configuration and the agent-facing API.

The [type-system background](#type-system-background) explains the theoretical model;
the [capability design](#the-capability-design) maps it to ATC. The remaining sections
describe runtime enforcement, execution, configuration and maintenance.

## Building and running

Use JDK 17 or newer and the included Mill launcher. `build.mill` pins Mill, the Scala
nightly compiler and dependencies. Capture checking and safe mode require that compiler;
compiler upgrades must pass the capability and sandbox suites.

```bash
./mill app.compile
./mill app.test
./mill app.test.testOnly atc.sandbox.ReplSessionSuite
./mill app.test.testOnly atc.sandbox.ReplSessionSuite -- '*timeout*'
./mill __.checkFormat
./mill __.reformat
./mill dist
bash tests/atc_test.sh
```

On Windows, replace `./mill` with `.\mill.bat`. Tests run serially there because Mill's
parallel queue can duplicate compiler-intensive suites. Mill waits a fixed 10 seconds for
its daemon to start, which a cold Windows runner sometimes misses, so CI runs Mill there
with `--no-daemon`. Pass that flag first whenever the daemon cannot start. The permission
suite starts a local HTTP server and needs permission to bind a loopback socket.

`dist` writes `atc.jar` and `atc-lib.jar` to `out/dist.dest/`, the files a release carries.
The Unix `atc` wrapper and the Windows `atc.ps1` wrapper download them and start Java
themselves. The version comes from `atc/version.txt` in the application JAR.

`./start.sh` and `.\start.ps1` rebuild stale distributions, load `.env`, and launch ATC
through the wrapper: `start.sh` invokes `atc run` with `ATC_CACHE_DIR` pointing at the
distribution, while `start.ps1` sources `atc.ps1` and calls `Start-Atc`. Before building,
both scripts read only `ATC_SKIP_BUILD` from the environment file so a Mill daemon started
during the build never inherits API keys. A distribution is considered stale when any file
under `build.mill`, `app/src`, `app/resources`, or `lib/src` is newer than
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
| `ATC_STARTUP_CACHE=0` | Disable the JVM startup cache (`atc`, `start.sh`) |
| `ATC_DEBUG` | Enable stack traces and stream/terminal diagnostics (terminal control sequences are stripped from logged text) |
| `ATC_ASCII` | Select ASCII terminal glyphs |

### JVM settings

Every launcher starts the JVM with `-Xms256m -Xmx2g -Xss4m -XX:-UsePerfData`
(`DEFAULT_JVM_OPTS` in `atc`, invoked by `start.sh`; matching `Get-JvmOptions` in
`atc.ps1`, invoked by `start.ps1`). `VERSIONED_JVM_OPTS` adds
`--sun-misc-unsafe-memory-access=allow` on Java 23+ (because Scala's `LazyVals` use
`sun.misc.Unsafe`, which otherwise emits four JEP 471 warning lines on every launch) and
`--enable-native-access=ALL-UNNAMED` on Java 24+ (because JLine loads a native terminal
library under JEP 472). With the distribution JAR and the echo model on JDK 25, a 100-turn
session of file reads, writes, and commands keeps 130 to 230 MB live and runs down to
`-Xmx192m`, leaving substantial headroom at 2 GB. The 2 GB cap also bounds runaway sandbox
allocations: a single snippet allocating a large vector reaches 5 GB under the JVM's
default quarter-of-RAM limit, whereas under 2 GB it throws `OutOfMemoryError` within five
seconds and the session recovers. `-Xss4m` gives the compiler's recursion guard room to
report a 3000-term expression that overflows Linux's 1 MB default stack; stacks are only
reserved in virtual address space.

The **startup cache** cuts cold startup roughly in half (from 2.6 s to 1.3 s, with 30%
less CPU over a session because the JDK 25 cache carries method profiles). It uses an AOT
cache on Java 25+ (`-XX:AOTCacheOutput=` to build, `-XX:AOTCache=` to load) and a dynamic
CDS archive on Java 19 to 24 (`-XX:ArchiveClassesAtExit=` / `-XX:SharedArchiveFile=`).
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

## Architecture

| Component | Responsibility |
|---|---|
| `lib` | Agent-facing capability types, data types and `Interface`; compiled with capture checking |
| `app` | Configuration, models, permissions, host operations, REPL and terminal |
| `app` root package | `Main` and `Cli` parse the command line; `App` wires the parts together and runs the loop; `JsonReporter` emits `--output json` JSONL; `Setup` and `FirstRun` run the first start; `Models` holds the catalog and clients; `SandboxRepl` owns the REPL session |
| `commands/` | `SlashCommand` is the table of commands; `Commands` parses, dispatches and completes them; `ModelCommands`, `ConfigCommands`, `ProvidersMenu`, `SessionCommands` and `StatusCommands` implement them |
| `agent/` | Turn loop, completion decisions, history, context estimates, prompts and input prediction |
| `config/` | Configuration layers, validation, project trust, project conventions (`AGENTS.md` / `CLAUDE.md`), key bindings, provider edits and the model catalog |
| `host/` | File, memory, process, network, skill and user operations implementing `Interface` |
| `ide/` | Interactive `--ide` bidirectional JSONL stdio server (`IdeServer`, `IdeProtocol`) for IDE extensions |
| `llm/` | Provider-neutral messages and provider adapters |
| `memory/` | User-private, owner-only persistent memory store (`~/.atc/memory/`, partitioned into `plain/` and `classified/`) |
| `perms/` | Policy, permission scopes, path patterns, modes and gitignore visibility |
| `platform/` | OS behavior, path normalization and portable path globs |
| `sandbox/` | Compiler setup, REPL evaluation, validation, class loading and interruption |
| `skills/` | Discovery of `~/.atc/skills` and `.atc/skills`, `/<skill>` expansion, and user-approved `createSkill` writes (`SkillWriter`) |
| `ui/` | JLine input, streaming output, Markdown and syntax highlighting |
| `vscode/` | TypeScript VS Code extension (sidebar webview, status bar, commands, `.atc/config.json` JSON Schema) talking to `atc --ide` |

One turn follows this path:

```text
App → Agent → ChatModel.complete → CompletionPolicy
                  ↓ tool calls
          ScalaToolRunner → ReplSession → Host
                  ↑ execution result and permission decisions
```

`Agent` controls turn state. `Conversation` owns history and protocol repair;
`ContextManager` owns token estimates and history fitting. `ScalaToolRunner` decodes
`run_scala`, invokes the REPL, records execution time and renders results through
`ToolOutput`. `AgentMessages` holds the notices exchanged with the model and the UI.

Besides `code`, a tool call may include `texts`, a JSON object mapping names to strings
accessible via `texts("name")`. File contents, foreign-language snippets, and replacement
strings therefore reach the REPL verbatim using standard JSON escaping rather than Scala
literal escaping (`"""`, `\`, and `$`), avoiding JVM string-constant length limits. `Host`
binds the map for the duration of the evaluation (`withTexts`), so subsequent calls and
`/run` see an empty map. Malformed payloads are rejected before invoking the REPL, with an
example of the expected schema.

`ToolOutput.renderForModel` appends at most one failure-derived hint (for a safe-mode
rejection, missing capability, or failed command launch) and, after length truncation, one
snippet-derived hint (`codeHint`): inside a plain triple-quoted Scala literal, `\"` remains
a literal backslash followed by a quote, so a Python docstring written as `\"\"\"` writes
backslashes to disk. Both the hint and the system prompt steer such payloads into `texts`.
The Environment section indicates whether an interactive user is present
(`AgentEnvironment.userPresent`, false in `-p` mode where `ask` returns `None`), preventing
the model from waiting on unanswered questions. `ProcessResult.toString` displays only the
exit code and stream lengths so snippets that print stdout/stderr and end with the result
value do not duplicate output in the REPL echo.

`Host` implements `Interface` by composing file, process, network, and interaction traits,
with `HostPaths` centralizing path resolution and permission checks. `App` or a test suite
supplies the `HostOutput`, `HostLlm`, and `HostUi` ports. Because the REPL shares library
classes with the application, host calls require no serialization layer.

## Type-system background

### Authority, effects and retained capabilities

A capability is a reference that authorizes an operation. Passing `FileSystem` to a
method provides file access through that object. A `using` parameter makes the dependency
explicit in the method signature, but implicit argument passing alone does not prevent a
closure or object from retaining the reference. Capture checking tracks that retention.

In ATC, capability types and runtime permissions answer different questions. The type
system determines whether code can read, write, execute or communicate at all. The policy
determines which concrete files, commands and hosts an available capability may access.
For example, a write can compile in full mode and still fail because its path is locked.
A write in read-only mode fails before the policy receives an operation.

### Capture sets and subcapturing

`T^{c}` describes a value that may retain capability `c`; `T^{c, d}` permits both.
Subcapturing expresses coverage: `{c}` is covered by `{c, d}`. Coverage can also follow a
reference's declared captures, so a handle typed `FileEntry^{fs}` is accounted for by
`fs`. For ordinary capturing types, a smaller permitted capture set gives a more specific
type. Capture sets describe possible dependencies, not a list of operations already run.

Function types make the distinction explicit:

| Type | Capabilities retained by the function |
|---|---|
| `A -> B` | None |
| `A ->{c} B` | Those covered by `c` |
| `A => B` | A general capturing function, written `A ->{any} B` |

See the compiler's [capture-checking basics](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/basics.html)
for the subcapturing rules and function notation.

This helper expresses an ATC callback's dependency directly:

```scala
def printer(using user: UserIO^): String ->{user} Unit =
  (text: String) => println(text)
```

The callback retains the supplied `user`. Its return type is `Unit`, but that does not
make it pure: purity depends on captured capabilities. Converting an effectful method to a
function must preserve this dependency. The default-argument regression discussed below
follows from it.

### Scope and capture polymorphism

`T^` abbreviates `T^{any}`, but `any` is scoped. It is not one unrestricted global
permission that can absorb capabilities introduced in deeper scopes. Scoped capability
parameters and restrictions on result captures prevent a callback from returning a
resource whose lifetime ends when the callback returns. This includes returning a
closure, collection or object that indirectly retains the resource. The upstream
[scoped-capability rules](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/scoped-capabilities.html)
describe the role of lexical scope.

ATC's `requestFiles` also preserves the caller's access mode with a capture-set parameter.
Its full overload is declared in `Interface` as:

```scala
def requestFiles[T, C^](path: String, access: Access, reason: String)
                      (using UserIO^, FileSystem^{C})
                      (op: (FileSystem^{any.rd, C}) ?=> T): T
```

`C^` abstracts over a capture set. The contextual callback receives an inner file-system
given that includes the caller's captures. It therefore retains a full view when the caller
has one and remains read-only for a read-only caller. The scoped component prevents the
temporary capability from escaping in `T`. This is ATC's use of
[explicit capture polymorphism](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/polymorphism.html).

Within an initialized ATC REPL, the following returns ordinary text successfully:

```scala
val copiedText = requestFiles(".", Access.Read, "inspect project") {
  read("notes.txt")
}
```

Returning the temporary file system instead is rejected:

```scala
val escaped = requestFiles(".", Access.Read, "inspect project") {
  summon[FileSystem^]
}
```

The first result does not retain the temporary authority. It may still contain confidential
information, so lifetime checking alone is insufficient for data protection; `Classified`
provides that separate constraint.

### Read-only views and stateful capabilities

ATC's `Cap` extends `Stateful` and `ExclusiveCapability`. For that combination, a bare
capability type receives a read-only capture set. `x.rd` restricts access through `x`;
an `update` method requires full access. This is an access restriction on the same runtime
object, not a copy of the object or proof that nobody else can mutate it.

The ordinary rule that smaller capture sets yield subtypes needs this qualification:
stateful read-only sets also express access permissions. A full reference can be used
through a read-only view without erasing its tracked dependency. The compiler represents
this distinction internally with a reader qualifier. See
[stateful capabilities](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/mutability.html).

```scala
val ro: FileSystem^{fs.rd} = fs
ro.access("notes.txt").read()           // permitted when the file policy allows it
ro.access("notes.txt").write("changed") // compile error: read-only receiver
```

`Exec` and `Network` extend only `ExclusiveCapability`. They do not support `.rd`; a bare
`Exec` is already a full capability. The bare-`FileSystem` convention does not extend to
every capability type. `CapabilitySuite` tests this distinction.

### Safe mode and the trusted implementation

Capture tracking requires APIs to expose their real dependencies. An apparently pure
method that secretly reads a global file handle would invalidate that reasoning. Safe mode
restricts untracked casts, reflection, unsafe annotations and access to global components.
`@assumeSafe` admits a trusted library definition; it is a responsibility of the library
author, not a proof generated for the implementation. `@rejectSafe` excludes selected
definitions from safe code. See the compiler's
[safe-mode reference](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/safe.html).

ATC compiles `lib` with capture checking, explicit nulls and safe initialization checks.
The host implementation in `app` uses ordinary Scala signatures and Java I/O. Consequently,
the implementation of each admitted API must preserve the interface contract manually:
use the supplied capability, check the appropriate scope and policy, and keep classified
values out of ordinary outputs and exceptions.

The online language documentation follows newer nightlies. The executable examples above
were checked against the compiler pinned in `build.mill`; use ATC's compiler suites to
resolve differences during upgrades. Theoretical properties of capture checking do not
constitute a formal verification of ATC, its dependencies or its runtime environment.

## The capability design

The build bundles all `lib/src/atc/lib/*.scala` files (listed in `/atc/api/sources.txt`)
for the system prompt and `/interface`. `Interface` composes domain traits (`SkillsApi`, `MemoryApi`,
`FilesApi`, `ProcessesApi`, `NetworkApi`, `MonitorsApi`, `UserApi`, `ClassifiedApi`)
defined across separate files alongside `Capabilities.scala` and `Json.scala`. Add
operations to the appropriate domain trait and host together, document them with `// @api`
directives (`ApiReferenceSuite` verifies every public `Interface` method is documented),
and verify their required capabilities.

`ApiReference` builds what the model reads exclusively from `// @...` directive comments,
never by scanning for Scala keywords:

- `// @order <int>` orders files when assembling the reference (default `100`, ties broken by path).
- `// @section <title>` starts a section and sets default `@modes` / `@views` for entries in it; empty sections are omitted automatically.
- `// @api <Name>` or `// @api <Owner.member>` defines a top-level symbol or attaches a member to its enclosing `@api <Owner>`. Unannotated code (`Cap`, `@assumeSafe`, companion objects, method bodies, imports, `Runtime`, `JsonCodec`) is never shown.
- `// @modes <m1>, <m2>, ...` restricts sections, types, tools, or individual members (such as `FileEntry`'s `update def` methods) to `readonly`, `local`, or `full`. Both the system prompt and `/interface` filter by the active mode.
- `// @views <v1>, <v2>, ...` restricts visibility across `compact`, `full`, and `help` (all three by default).
- `// @short ...` and `// @full ...` supply concise and complete documentation. The setting `apiReference` chooses `compact` (the default, showing `@short` and marking entries that also define `@full` with `…`) or `full` (showing `@full`, falling back to `@short`).
- `// @code <line>`, `// @nocode`, or `// @show` ... `// @end` controls displayed code. Overloaded capability-taking methods use `@code` to present a single signature with default parameter values while keeping separate overloads in real Scala code for capture-checking soundness.

`help(name)` returns full documentation for a method, a type with its active-mode members,
or `Type.member`. When queried for a symbol excluded by the active mode, it notes which
mode is required alongside the documentation; for an unknown name it suggests similar ones.

| Mode | Machine capabilities supplied by the preamble |
|---|---|
| `readonly` | `io: IOCap`, `fs: FileSystem^{io.rd}`, `mem: Memory^{io.rd}` |
| `local` | `io: IOCap^`, `fs: FileSystem^{io}`, `mem: Memory^{io}`, `ex: Exec^{io}` |
| `full` | the local capabilities plus `net: Network^{io}` |

Every mode also supplies `user: UserIO^`, which is independent of the machine root, so
output, questions, TODO updates and normal `chat` calls remain available in read-only mode.
Command operations require both `Exec^` and `FileSystem^`, including when redirection
writes a file.

Capability constructors are private to ATC. `Runtime` and `Derivations` provide the
sandbox's internal bootstrap API and are marked `@rejectSafe`. Agent code cannot derive
missing capabilities from a root it holds.

The preamble defines each capability as a strict `implicit val` at the top level, each in a
separate REPL round. A `given` would be a lazy val, and the checker charges a closure that uses
a lazy val with the whole line wrapper that holds it, a reference no capture set names: a
callback bounded by `{io}` could then use none of them. A strict val is the path
`wrapper.fs`, charged as `fs` and covered by `io` through its type.

Two behaviors of the pinned compiler require workarounds in `lib`, covered by regression
tests in `CapabilitySuite`. First, a stateful class without an `update` method has every
use charged as read-only even when passed to a full `T^` parameter, which would allow
`println(s)(using user)` and `write(p, s)(using fs)` inside a pure `Classified.map`; `Cap`
therefore declares a private `update` member (`chargedInFull`) so full uses are charged
properly. Second, calling an `update` method on a handle returned by a non-update method
(`fs.access(p).write(s)`, `mem.entry(k).write(s)`) is charged only as the read that produced
the handle; `FileEntry`'s and `MemoryEntry`'s `update` methods therefore also require a full
`FileSystem^` or `Memory^`. Remove both workarounds once the compiler charges these uses directly.

### Classified data

`ClassifiedImpl` stores a `Try` so every computation failure remains confidential. HTTP
requests carrying classified headers or bodies return `Classified` responses, preventing a
peer from reflecting secrets into plain output. Validate public parameters and permissions
before inspecting classified values, and keep subsequent failures inside the classified
result or user-only output. Public filesystem state must not depend on the secret either:
`writeClassified` creates its target file before inspecting content, ensuring `exists`
produces the same result whether the computation succeeded, failed, or yielded unencodable
text. `rememberClassified` preserves the same invariant for persistent memory: it checks
permissions, validates public options (`kind`, `summary`, `tags`), enforces scope capacity,
and reserves the entry in the `classified/` partition before inspecting `content: Classified[String]`,
keeping content size/encoding/computation failures inside `ClassifiedImpl.attempt` and routing
errors exclusively to user-only output. Classified memories are stored in a dedicated
`classified/` directory under `~/.atc/memory/` (`0600` owner-only) and never appear in plain
`recall`, `listMemories`, `searchMemory`, or the system prompt index.

Confidentiality rests on both halves of the API. `map` never reveals a plain value, and its
callback cannot capture a full output capability, so a `Boolean` derived from a secret
remains `Classified[Boolean]`. Permitting `println`, a mutable file handle, or an untrusted
model call inside `map` would leak information regardless of the callback's return value.

Because reads need only the read-only view of `fs`, callbacks can read files in every mode:

```scala
classify("notes.txt").map(path => read(path))
```

The `printer` callback defined above is rejected in the same position:

```scala
classify("private").map(printer) // requires UserIO^, which map cannot capture
```

Exception containment is integral to this boundary. A callback can throw an exception
carrying a secret, or trigger a fatal error or control throwable conditionally on one (such
as `StackOverflowError`, a non-local `return`, or a direct `NonLocalReturnControl`). `map`
and `flatMap` trap every throwable inside the classified value except the stop signals
`ThreadDeath` and `InterruptedException`, which propagate so interrupts and timeouts still
terminate evaluation. Nothing else thrown by a classified callback escapes, preventing
agent `catch` or `finally` blocks from observing secret-dependent failures. Authorized
output sinks apply the same containment to user-defined rendering (`toString` and
`getMessage`), routing failures to user-only text. Because REPL evaluation captures
`System.out` and `System.err` for the model and `Throwable.printStackTrace` writes there
without a capability, capture suppresses output from any thread executing classified code
(`ClassifiedImpl.running`, propagated to worker threads spawned via `parallel`).

`classifiedChat(String)` is treated as pure under the assumption that the configured
classified endpoint is isolated and side-effect-free; ATC cannot verify that property for
an arbitrary remote endpoint. Timing, termination, and resource-consumption side channels
are outside the confidentiality guarantees.

Callback purity depends on the compiler tracking every mutable object a callback could
mutate. In `safeMode = true`, Dotty's safe mode enables `strictMutability` (tracking local
`var`s, mutable fields, and `Array`s as capabilities) while ATC's compiler plugin
(`SandboxPlugin` + `SandboxPolicy`) closes the remaining untracked mutable stdlib leaks
(`StringBuilder`, collection `Builder`s / `Growable` / `Shrinkable`, `LazyList` / `Stream`,
Java streams, regex `Matcher`, RNGs, `Locale.Builder`, and `Throwable` mutators such as
`addSuppressed`, `initCause`, `setStackTrace`, `fillInStackTrace`). `Iterator` remains
usable in safe mode because Scala idioms such as `linesIterator` rely on it, so an
iterator allocated outside `Classified.map` is not tracked as a mutable capability.

**Use overloads instead of default arguments on capability-taking API methods.** Default
argument synthetic wrappers have allowed effectful closures to evade capture checking when
passed to `Classified.map`. `CapabilitySuite` covers this regression; retain those tests
across changes to callback signatures, capability requirements, or preamble structure.

### References

The pinned compiler implements experimental
[capture checking](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/index.html),
[safe mode](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/safe.html),
and [mutable capabilities](https://nightly.scala-lang.org/docs/reference/experimental/capture-checking/mutability.html).
ATC's design is derived from [TACIT](https://github.com/lampepfl/tacit).

## Defense in depth

Capture checking and ATC's in-process Scala 3 compiler plugin (`SandboxPlugin` +
`SandboxPolicy`) enforce the static capability and stdlib boundary. Before `ReplDriver`
interprets a `Parsed` snippet, `SandboxPreCheck` rejects `//> using` directives (via
`UsingDirectivesParser`), `language.*` imports, and `import $...` directives before
`ReplDriver` can act on them. During compilation, `SandboxCheckPhase` runs on typed ASTs
after `collectTopLevelImports` and before `posttyper`, inlining, staging, and bytecode
generation:

- **Default-deny stdlib allowlist in both modes**: every external symbol, type reference,
  expression result type, `classOf` constant, `import`/`export` target, and user-written
  annotation is resolved by the Scala 3 typer and checked against `SandboxPolicy`. This
  eliminates lexical false positives (user identifiers shadowing stdlib names) and lexical
  evasions (import aliases, type aliases, parameterized aliases, opaque types, match types,
  splits, or comments). In `safeMode = true`, `import language.experimental.safe` stays
  active for `strictMutability` and `SafeRefs` defense-in-depth, while `SandboxPolicy`
  closes `SafeRefs` gaps (`scala.util.Properties`, `scala.runtime`, `Object.getClass`,
  `InterruptedException`, `@nowarn`, and untracked mutable types) and explicitly
  `@assumeSafe`s curated pure JDK helpers (`System.{currentTimeMillis, nanoTime,
  lineSeparator}`, `java.util.Base64`, `StandardCharsets`, read-only `Charset`, and
  `scala.util.control.NonFatal`). In `safeMode = false`, the same default-deny allowlist
  still blocks ambient I/O, processes, networking, reflection, class loading, concurrency,
  and unlisted JDK APIs while opening mutable collections, `StringBuilder`, `Random`,
  `LazyList`, `java.util.stream`, `Matcher`, and read-only `Thread` inspection.
- **Type-aware `try/catch` safety**: every `catch` arm must be a typed pattern
  (`case e: IllegalStateException =>`) whose resolved, dealiased, and JVM-erased type
  cannot match `Error`, `ControlThrowable`, `NoStackTrace`, `ThreadDeath`, or
  `InterruptedException`. Bare catch-alls, `PartialFunction` handler values (`try ... catch h`),
  extractors (`case NonFatal(e) =>`), stable-identifier patterns, structural/capability
  marker types (`{}`, `scala.caps.*`), type parameters, abstract type members, and
  unreduced match types are rejected. Catch-helper utilities (`scala.util.control.Exception`,
  `Breaks`, and `NonLocalReturns`) are excluded from the allowlist because they catch
  inside library code.

`SandboxLoader` shares `scala.*` and `atc.lib.*` with the application while excluding
compiler internals. All other classes resolve through the JDK platform class loader. Class
resources are hidden so REPL instrumentation cannot redefine shared API classes.

The host enforces runtime permissions on every operation. Scope validity is checked even
when a locked rule determines access. Command and host deny rules remain active inside
temporary scopes and after session grants. External commands execute with the user's OS
privileges; ATC's file and HTTP policies do not constrain their internal behavior.

## The sandbox

`SandboxRepl.warm` initializes the REPL on a daemon thread as soon as ATC is ready for
input (after the resume prompt in interactive mode, or before the turn in `-p` mode) so
the ~2-second preamble compilation overlaps user input and model generation.
`SandboxRepl.ensure` adopts the warming session on the first Scala tool call or `/run`,
displaying a "starting sandbox" status only when waiting, or initializes a session
directly if none is warming. `Agent.turn` and `ScalaToolRunner` accept the session
by-name so text-only turns never pay compiler startup cost, and `ensure` checks
cancellation after initialization before evaluating code. `SandboxRepl.replace` (`/reset`,
`/mode`, `/new`) terminates active processes, discards both live and warming sessions, and
begins warming a replacement; a daemon thread closes any discarded warming session once
its initialization completes so mode switches do not block.

`ReplSession` retains definitions until reset, session change, or mode switch. Safe mode
is imported after the trusted preamble (when enabled), and `SandboxPlugin` is activated
right after the preamble finishes so agent code is checked while the preamble can wire
`atc.lib.Runtime`. Non-local `return` warnings are escalated to errors in the REPL, and
the sandbox plugin rejects `@nowarn` so agent code cannot suppress them. Diagnostics and runtime output return as `ExecutionResult`, with uncaught exceptions
recorded by `CappedRendering` marking evaluation failure (plain output containing the word
`error` does not mark a run failed).

Evaluations execute on a daemon worker with an optional timeout. `ExecutionClock` pauses
during nested waits for user input, external processes, and model requests that manage
their own timeouts. Interrupts raise the REPL stop flag and interrupt blocking calls. A
stop signal arriving before or during validation or parsing still prevents execution,
checked via the turn's cancellation predicate passed to `run`. Interruption waits up to a
two-second grace period (matching timeout recovery) even if host code ignores interrupts;
uncooperative evaluations remain detached on their background thread. Pattern matching in
host code (such as pathological globs or regexes from agent code, config, or `.gitignore`,
like `*a*a*...*b`) wraps input in `Interruptible`, which aborts matching upon thread
interruption. Tight loops inside standard library code (`LazyList.from(0).iterator.size`)
remain uninterruptible. `skipInvalidWrapper` advances past potentially incomplete wrapper
classes, including when an exception escapes the REPL driver (for example, from a value's
`toString` during result printing); such exception messages are evaluated on the worker
thread. Completed file, process, or network side effects are not rolled back after
interruption or timeout. Timed-out results retain printed output captured before the
deadline (excluding the stop-signal trace) so the model observes partial progress, whereas
interrupted results stay empty because the turn ends immediately.

Because evaluation temporarily redirects `System.out` and `System.err`, a process-wide
lock serializes output capture and `Runtime` host installation, including lazy preamble
initialization. Lock acquisition is bounded by a timeout so a wedged evaluation cannot
block subsequent requests indefinitely; recovering from a permanently stuck evaluation
requires restarting ATC.

After an interruption or timeout, the stopped wrapper is excluded from future imports
while preserving earlier definitions. Because the REPL driver may already have incremented
`objectIndex`, incrementing it blindly would skip a registered index and break later
definitions with `key not found`. Recovery compares pre-evaluation and returned indexes
and invalidates only the stopped wrapper. Run `ReplInterruptionSuite` in isolation as well
as inside the full suite, because unrelated compiler sessions can populate Scala's shared
wrapper-name table and mask regressions.

REPL output capture is capped at 4 MiB with explicit truncation reporting; top-level value
echoes have a separate 2000-character cap. User-visible prints enter capture as well, and
the TUI retains a bounded prefix to subtract already-displayed output from result panels.
Leading whitespace must be preserved in capture because subtraction matches exact text.
For the same reason, host and runtime stack frames are stripped only from uncaught REPL
exception traces (`CappedRendering.renderError`); printed text (which may contain command
stack traces) reaches the model verbatim.

`/reset` and `/mode` reset the REPL and kill its spawned processes, with `/mode` binding
the newly selected capabilities. `/new` additionally clears conversation history, queued
notes, usage counters, task notes, TODOs, retained tool output, session grants, and
terminal scrollback. REPL restarts queue a notice for the next turn. `/run` queues both
user code and its output because definitions share state with the agent. Closed sessions
reject further evaluations. Input predictions are invalidated on state changes and before
shutdown.

## The permission model

`Policy` combines configured file rules, session grants and temporary permission scopes.
For a canonical path, matching granting rules supply access and every matching rule imposes
an access ceiling. The strictest ceiling wins; unmatched paths have no access.
Classification and locking apply if any matching rule enables them. Temporary and session
grants may widen access but cannot remove classification or exceed a locked rule.

### Policy algebra

Access levels form the finite order `None < Read < Write`. For canonical path `p`, let
`M(p)` be all matching rules and `G(p)` the subset allowed to grant at `p`. A global or
explicit rule can grant anywhere it matches; a project rule can grant only inside its
project. `Policy.configPerm` computes `config` and `Policy.effective` the rest:

```text
grant(p)   = maximum explicit access in G(p), default None
ceiling(p) = minimum explicit access in M(p), default Write
config(p)  = min(grant(p), ceiling(p))

scoped(s,p) = maximum matching file grant in s and its ancestors, default None
access(s,p) = config(p)                         when p is locked
              max(config(p), scoped(s,p))       otherwise
effective(s,p) = min(access(s,p), Read)          in read-only mode
                 access(s,p)                    in other modes
```

A missing rule access field imposes no access ceiling; it may independently set
classification or locking. For example, a project-wide write rule plus a read rule on
`src` yields read access in `src`. An additional classification rule on `src/private`
changes how content may be observed without changing that read level. A temporary write
grant may raise the read level only when no matching rule locks it.

`matchingRules` caches immutable matches, including inherited ancestor matches, in a
bounded LRU map. It does not cache temporary grants or mode-dependent decisions, so opening
or closing a scope cannot leave stale effective permissions. The scope must be resolved
even for locked paths; otherwise a closed capability could remain usable under a locked
read rule.

### Scope lifecycle

A `request*` call opens a child scope, and its capability carries that scope's ID. Closing
the block closes the scope and kills processes owned by it. Process handles require an
open originating scope; `runningProcesses` filters by scope visibility.

At runtime, a request resolves its parent scope, checks mode and deny restrictions, and
asks only for permissions not already held. The child scope holds only what the prompt
asked for, and nothing when no prompt was needed, because what is held is not always covered
by a grant of the same text: a file grant would also raise every stricter unlocked rule below
its path, and `./run.sh` is held under `*.sh` but as a pattern would also allow arguments.
`AllowOnce` applies to the child scope; `AllowSession` also records the grant on
`ScopeId.Base`. `AllowAlways` does the same and persists the grant to the project config:
`App.askAndPersist` offers it where `ProjectRules.plan` finds a writable target, and
`ProjectRules.save` writes it after the user chooses it (downgrading to `AllowSession` if
saving fails so the model is never told a failed write persisted). Commands and hosts join
the config's lists; a file grant becomes a `./`-anchored rule, offered only inside the
project root, outside `.atc`, for a path without glob, control, or trailing-whitespace
characters, and when no configured rule caps the path below the request
(`FileRequest.ceiling`), since the saved rule would grant nothing. The config is created in
the working directory when no enclosing project config (distinct from `~/.atc`) exists;
nothing is offered in the home directory or inside `~/.atc`, and symlinked or foreign-owned
`.atc` paths are refused. `ObjectText.withAppended` appends entries while preserving
hand-formatted list layout, and `ProjectRules.save` validates the edited config in memory
before writing and rolls back on failure. A trusted project stays trusted with the exact
validated addition; an untrusted project stays untrusted, so saved commands and hosts take
effect in later sessions only after the user trusts the project. Denial throws before a
child scope is opened. The callback runs through `Host.inScope`, whose `finally` block
terminates scoped processes and closes the scope. The compiler's lifetime checks and the
host's scope IDs therefore enforce complementary parts of the same request contract.

Permission requests display numbered command or host rows, and a `note` row when a command
pattern holds `*`, which allows any arguments and so, for an interpreter, any code, and
another when one sets a variable (`NAME=value command`), which can change what the command
runs. The
policy sorts and deduplicates requested patterns so the displayed order agrees with decision
notes. `Policy.sessionGrants` provides the current grant list; `/perms revoke` selects from it
and `Policy.revoke` removes the selected grant from future checks. Configuration rules and
open-scope semantics remain separate. Revoking a command grant does not terminate an existing
process; `/kill` does that. The agent receives a queued notice after a user revokes a grant.

`Decision.Revise(instructions)` records user feedback without granting access or opening a
scope. The pending request throws a permission error. `ToolOutput` appends the complete,
JSON-quoted instructions after the bounded execution output. A revision is distinct from
`Deny`: the model should change its plan and may submit a narrower permission request.
Neither decision adds a permanent deny rule; configured deny rules remain unchanged.

File patterns match a path or any ancestor. Bare component globs match at any depth;
relative patterns containing `/` resolve against the layer's base directory; absolute
patterns and `~` resolve to absolute paths. `PathGlob` evaluates slash-based globs
identically across platforms. Canonicalization resolves symlinks, including dangling write
targets, ensuring no path component of the evaluated result is a symlink so the checked
path matches the opened path. When the OS rejects a lookup due to symlink depth,
`PlatformPath.canonical` resolves components step by step under a real parent; symlink
loops or chains exceeding 40 additional links throw `FileSystemException`. Unresolvable
symlinks are omitted from listings and cannot be deleted or moved through the file API.
Each `FileEntry` operation re-resolves its path and re-checks policy on that target, so a
symlink planted after `access` is evaluated against its current target. A path whose final
component is a symlink (and symlinks in listings) keeps the link's path while being
authorized against its target; `delete` and the source side of `move` remove the link
itself after verifying write access at both the link location and its target (so deleting
a tree leaves symlink targets intact and a symlink cannot be replaced beneath a read-only
rule). When access to a symlink is denied, the suggested request names the link's parent
directory because requesting the link directly would resolve to its target. Directory
traversal never follows symlinked directories or Windows junctions. Filesystem checks and
subsequent I/O are not an OS-level transactional sandbox. On Windows and macOS
(`Platform.caseInsensitivePaths`), patterns, exact paths, and anchored glob roots compare
names case-insensitively because canonicalization normalizes case only for existing
entries (a new `.ATC` or `SECRETS` directory aliases `.atc` or `secrets` on
case-insensitive filesystems and must match the same rules). Because this behavior is
selected per platform rather than per volume, a case-sensitive APFS volume also matches
rules case-insensitively, widening grants as well as restrictions. Agent paths targeting a
UNC share other than the working directory's are rejected before canonicalization to
prevent outbound SMB contact even under a read-only file system.

`GitIgnore` controls visibility in listings and recursive searches independently of
permissions. It parses repository and nested `.gitignore` files, caches rules per session,
and always hides `.git`. Ignored paths remain accessible by explicit name when policy
permits. Because `.gitignore` rules affect visible public listings, a `.gitignore` file is
read only when the base scope can read its canonical target and the target is not
classified. The base scope covers configured rules and session grants (not temporary
request scopes); a symlinked `.gitignore` is authorized by its target. Denial is cached
only until session grants change, so a `.gitignore` takes effect on the first listing
after a session grant.

Host patterns are case-insensitive and normalize numeric IP literals (including octal and
hexadecimal IPv4 forms and IPv6 zone identifiers). DNS resolution is never performed, so a
`denyHosts` entry for an IP address does not cover hostnames resolving to that address.
Deny rules are enforced at every use, even if a matching pattern was previously granted.
Each permission decision is included in tool output so the model knows whether access was
granted once, granted for the session, saved to the project config, or denied.

### Request blocks from the agent's side

`requestFiles` works in every mode: the file system it lends the block is exactly as
capable as the one the caller already holds, so read-only callbacks remain read-only, and
command execution, which needs `FileSystem^`, still compiles only in local and full mode.
`requestExec` widens only `Exec^`; a command that also needs a file permission that is not
configured needs a nested `requestFiles` block. The result of a request tells the agent
what the user decided, so "once" needs another request next time while "for the session"
and "always in this project" do not. In the pop-up, **Tell the agent what to change** sends
the typed text back instead of a grant: the original request receives nothing and the
remaining tool calls of that batch are skipped. Empty or cancelled feedback returns to the
menu. Without a menu-capable terminal the prompt accepts exact `y`/`yes`, `s`/`session`,
`a`/`always` (only when saving is offered), and `n`/`no` denials, and any other non-empty
answer is `Decision.Revise`, so "yes, except the deployment command" is feedback, not
approval; EOF and an empty answer deny. A `-p` run never prompts: a request fails unless
`--approve-all` approves it for the session (`App.permissionPrompter`).

## Host operations

Text helpers use UTF-8. `TextFiles` accepts LF, CRLF and CR and preserves the first newline
style and final-newline convention during line edits. Listings return paths relative to the
working directory when possible; API paths use `/` separators on every platform.

`sed` counts and rewrites in one pass and rejects zero matches. `replaceLines` returns the
replaced text; callers must account for line-number changes between edits. `copy` and `move`
stream data, check both paths and avoid truncating a file copied onto itself or a hard-link
alias. `move` checks source write permission before copying but is not atomic.
`replaceExact` requires one non-empty literal occurrence and validates it before any write;
it does not interpret regex or replacement escapes.

`readRange` returns at most 1000 lines and `cat` prints at most 400 numbered lines; both
stream the file, keep at most 2000 characters of a line and mark a cut line with
` ... [+N chars]`. `readRange` and the range form of `cat` stop after scanning two million
characters and then report a read limit, distinct from the end of the file. Plain `cat`
scans up to 64 million characters to count the lines after the window, and both `cat` forms
name the call that shows the next lines.

`search` uses lazy descendant traversal and `FileEntryImpl.scanLines`, which closes its
stream when the callback stops or a character budget is reached. `SearchOptions` bounds
matched rows, scanned files, lines per file, line prefixes and characters read per file.
Regex matching examines retained prefixes only. `limited` says the search was not
exhaustive: a cap left a line, file or match unexamined or unreported. A budget that runs
out exactly at the end of the input leaves it `false`. Listings apply the gitignore
visibility rules and sort their entries; traversal does not follow directory symlinks or
enter classified trees.

Successful unclassified file operations report `FileChange` through `HostOutput`. Snapshots
cover files of at most 64000 bytes; binary and larger files get a summary without a text
preview. The preview uses common line prefixes and suffixes and one replacement block,
capped at 40 lines. Classified writes and deletions never enter this preview path, and
changes made by external commands are not captured.

`CommandLine` parses quoted arguments, pipelines, `<`, `>`, `>>` and `2>&1`. It rejects shell
control operators and does not expand variables or globs. Explicit argument sequences are
passed verbatim. Each pipeline stage and redirected file is checked separately; a redirection
must be written on the stage it applies to (`<` on the first command, `>`/`>>` on the last),
and anything else is refused like the other shell forms rather than moved. A command needs
read access to the directory it runs in and to an input file, and write access to an output
file, and none of them may be classified. `WindowsExecutable` resolves bare commands from
absolute PATH entries and validates batch arguments before launch.

Commands do not inherit the variables that hold provider keys (`Configuration.keyVariables`:
the `${VAR}`s of `key` and `headers`, `keyEnv`, and the secrets the SDK reads from the
environment for a provider without a `url`, whatever spelling of its `api` it uses), since a
command that prints its environment would hand them to the model. They lose the SDK
variables even when a key is configured, because a key whose variable is unset lets the SDK
read them. They also lose the `ATC_INTERNAL_*` variables in which the Windows wrapper passes
the original command line.

`withEnv` hands its block an `ExecImpl` with the parent's scope and the merged variables, and
`requestExec` passes them on to its child capability. It opens no scope: every command is
authorized with its variables at use ([command patterns](#file-rules-and-command-patterns)),
so nothing depends on the capability staying in its block, and a process spawned inside keeps
running after it. The variables are put after the key and launcher variables are removed, and
on Windows replace any inherited spelling of the same name. Values are passed as given, and
no operation reads the environment back.

`Processes` drains stdout and stderr concurrently into buffers of at most 8 Mi characters
each; `TextSink` decodes UTF-8 and BOM-marked UTF-16 output incrementally. Foreground
commands retain prefixes; spawned processes retain recent output. Results use the rightmost
non-zero pipeline exit code. `readUntil` consumes through a regex match; on timeout it throws
and keeps output unread. `waitFor` returns `None` on timeout. Process termination includes
pipeline stages and descendants. Shutdown kills registered processes. Descendants are found
through the stages while they run: a process that a stage leaves behind when it exits (a
launcher that daemonizes a server) is reparented, and neither `/ps`, `/kill`, scope exit nor
shutdown reaches it. Java offers no portable process group to close that gap.

`parallel(tasks)` runs the tasks on a pool of at most eight daemon threads created for that
call. A nested call, made from one of those threads, runs its tasks one after another on
that thread, because a pool per level would multiply the threads of a recursion and a pool
shared by the levels could starve them. The results come back in task order once every task
has ended. A failed task does not cut the others short, since their effects must not outlive
the snippet; the first failure in task order is rethrown, and a fatal throwable wins over
ordinary exceptions so that the REPL's stop signal reaches the evaluation thread. Every
instrumented REPL class checks the stop flag on every thread, so an interrupt or timeout
stops busy tasks too, and interrupting the calling thread interrupts workers blocked in a
host call. An interrupted call returns once its workers have ended, or after two seconds, so
the stop flag is still raised while they finish: until then the evaluation holds the lock that
a later evaluation, or a monitor's run, needs to lower it. Shared host state is thread-safe: the TUI's output methods are synchronized,
`Policy`, the process registry and the TODO list lock their mutable state, and
`Tui.popupBlock` shows questions and permission prompts from several tasks one at a time.

The tasks are declared `Seq[() ->{C} A]` with a capture-set parameter `C^`. A function inside
a `Seq` is boxed, and the checker charges a boxed closure's captures only where it is
unboxed, which is inside the trusted host; with `Seq[() => A]`, a task could run `exec` on a
secret inside `Classified.map`. The parameter charges the caller with `C`, so
`Classified.map` keeps its rules and pure tasks still compile inside it. `CapabilitySuite`
covers both cases.

### Monitors

`addMonitor(name, schedule)(using user: UserIO^, io: IOCap)(create: () ->{io} Monitor^{fresh})`
invokes `create` synchronously inside the snippet and schedules the resulting `Monitor` in
the background, calling `run(send)` on each tick. The capture bound `{io}` admits `io` and
the preamble capabilities derived from it (`fs`, `ex`, `net`), while excluding `user` (so
monitors cannot print, ask questions, or open `request*` scopes), temporary request
capabilities, and mutable state from outer scopes. The `fresh` cap admits mutable state
allocated inside `create` (such as a `var`, array, or spawned process) to survive across
ticks; a bare `^` would fail because the pinned compiler interprets it as the enclosing
call's `any`, which cannot observe state created inside the closure. Because `Monitor` is
a SAM trait, `create` can return a lambda `send => ...`.

The `send: String => Unit` callback is an impure function that cannot be captured by a
pure `Classified.map` or stored in monitor state, preventing secrets from leaking to the
agent; `addMonitor` itself requires a full `UserIO^` so it cannot be called inside `map`
either. Accepting `io` as a read-only view keeps one signature across all modes (in
read-only mode, `fs` has type `FileSystem^{io.rd}` so monitors can only read). This bound
relies on preamble capabilities being strict `val`s
([the capability design](#the-capability-design)). Monitor state is constructed on the
evaluation thread and accessed exclusively on the monitor's single-thread executor, which
establishes happens-before visibility.

Monitors execute under the base scope (configured rules plus session grants). Because
one-time grants expire when their `request*` block exits, any additional permission a
monitor requires must be granted for the session; even if a monitor retained a scoped
capability, the closed scope would reject it. `CapabilitySuite`, `ModeSuite`, and
`MonitorSuite` test both static typing and runtime enforcement.

Each monitor owns a single-threaded scheduled executor with fixed-delay scheduling so a
stalled tick never blocks other monitors. Stopping a monitor shuts down its executor and
interrupts any running tick; CPU-bound agent code ignores thread interruption and terminates
via the REPL's class-loader stop flag, which stays raised after the REPL closes. Because
Ctrl-C raises that flag even between evaluations, `ReplSession.readyForMonitor` performs a
non-blocking `tryLock` on the evaluation lock before each tick: acquiring it confirms no
evaluation is active, so a stale stop flag can be safely cleared. If an evaluation is
running, the flag belongs to that evaluation and a tick interrupted by it exits without
counting as a failure. Unhandled tick exceptions are reported to the agent (only the first
in a consecutive failing streak), and three consecutive failures automatically stop the
monitor. Monitor messages are capped at 4000 characters.

`Host.output` routes a monitor tick (and any `parallel` tasks it spawns) to a
`MonitorOutput`. Other host ports assume the agent evaluation is the caller: files edited
by a monitor report as monitor events rather than previews inside the agent's open tool
block, monitor commands do not stream live output, and they do not pause an active
evaluation's `ExecutionClock` (`whileCommandRuns`; `SandboxRepl.withClockPaused` checks
`Host.inMonitor` for `classifiedChat`). Process lifecycle events still render as usual.

`HostOutput.monitorMessage` enqueues messages on `Agent` (bounded to 50 entries, evicting
the oldest). The queue drains alongside user steering messages before each model request;
`Conversation.deliver` appends them without recording them as user requests and uses a
monitor-specific bridge marker when closing an interrupted exchange. Unlike user steering,
monitor messages never cancel an in-flight model request, skip remaining tool calls in a
batch, or extend a turn that produced a final answer. Between turns, `App` initiates a new
turn for pending monitor messages: `Tui.wake` interrupts the prompt reader thread so JLine
exits cleanly and preserves any partial input as the next prompt's draft. Waking is
suppressed while the user has non-empty prompt text (such as typing `/monitors stop` to
silence a noisy monitor), delivering queued monitor messages alongside the user's submission
instead. After an unfinished turn (interrupted, budget-limited, blocked, or failed) or
Ctrl-C at the prompt, monitor messages wait for the next user message so Ctrl-C silences
noisy monitors and failing models are not retried automatically. Waking is verified on
macOS terminals; on terminals where thread interruption does not unblock reads, messages
wait for the next input. Non-interactive `-p` runs exit immediately after their single turn.

Because monitor ticks execute agent code outside an active REPL evaluation (when
`System.err` points directly to the terminal) and `Throwable.printStackTrace` writes to
`System.err` without a capability, each session wraps `System.err` once under the
evaluation lock in a filtering stream that discards output from monitor threads; active
evaluation capture filters it as well.

`SandboxRepl.replace` (`/reset`, `/mode`, `/new`) and shutdown stop all monitors, and the
restart notice informs the agent. `/monitors` lists active monitors and `/monitors stop`
terminates them and notifies the agent. At most eight monitors may run concurrently, with
a minimum interval of one second each.

HTTP operations validate the scheme, host and headers (secret header names too; only their
values stay inside the classified boundary), do not follow redirects, and cap response
bodies at 8 MiB. `httpGet` and `httpPost` throw for status codes of 400 or higher;
`httpRequest` returns raw status and body. Classified request handling retains subsequent
transport and response failures within `Classified`.

## Configuration semantics

Layers load in this order: global, nearest project, explicit `-c` file. A project is the
nearest ancestor containing `.atc/config.json` or `.atc/keys.properties`. One whose `.atc`
directory or project files belong to another user is passed over, with a warning, for the
next one above (`Config.foreignProjects`): in a shared directory such as `/tmp` anyone can
put a config above where ATC runs, and its file rules and instructions need no trust. Files
of the administrator (`root`, and on Windows the Administrators group, `SYSTEM` and
`TrustedInstaller` by their English names) count as the user's own, as does everything on a
file system that records no owner. When the project config in use lies above the working
directory, the start names it. A file named twice, compared by canonical path so that a link
to it counts as the same file, retains its first role. Project rules are anchored to the
directory containing `.atc` and grant access only within it; their restrictions apply
wherever they match.

| Setting | Merge rule |
|---|---|
| Providers | Merge by provider name; model entries merge by alias, replacing a repeated alias. A project layer may set only `models` of a provider a granting layer defines, and turn it off with `enabled: false` |
| Model selection, instructions, other ordinary settings | Later layer wins |
| Commands, hosts, env | Additive across active layers |
| File rules | Retain each rule and its layer base |
| Deny commands, deny hosts, deny env | Accumulate across layers |
| Mode and numeric limits | Granting layers set values; project layers may only tighten them |
| Safe mode, gitignore visibility | Project layers may enable, but cannot disable, an enabled restriction |

A project layer's `commands`, `hosts`, `env` and `classifiedModel`, a `webSearch: true` at its top
level or on a model entry, and its `keys.properties` reach beyond its own files, and a cloned
repository can ship them. Provider web search is an outbound channel that `hosts` and
`denyHosts` do not govern. `ProjectTrust` records a SHA-256 fingerprint of exactly these per
project root in `~/.atc/trusted-projects.json` (owner-only), along with a non-secret snapshot of
the trusted grants (never key values) so later changes can be shown as a compact colored diff;
web search enters the fingerprint only when on, so fingerprints recorded without it still match.
Older hash-only entries remain readable and fall back to showing all current grants on change. A
`classifiedModel` enters with what the project's providers say about it, the entries of its alias
and the providers turned off, so an edit that changes the provider, model id or settings it names
is put to the user again. `Config.load` leaves these grants out while the fingerprint is not
recorded, judging that on the same reading of the files that the layer and the keys come from, so
every reload agrees with the decision. `Setup.load` shows every entry they grant—plain on first
trust, or highlighting additions and removals with their source file when a trusted config
changed—escaped like permission details, and offers Trust, Run without these grants, or Quit; it
says whether the config is new or has changed since it was trusted. Trust records the fingerprint
of what was shown, so a file that changed meanwhile stays untrusted. A `-p` run warns and goes without them unless
`--approve-all` is given, which takes them unrecorded. Configs ATC writes itself (`--init`,
the offered starter config) are trusted as they are written, unless the directory already
waited for trust, such as for a `keys.properties` the repository shipped: the prompt then
shows the starter config's grants with it. Neither writes the home directory's
`.atc/config.json`, which is the global config, nor through a symbolic link at `.atc`, its
`config.json` or its `.gitignore`. The commands that edit a project config (`/model`,
`/effort`, `/classifiedmodel`, `/config`, `/providers`) refuse a linked `.atc` or
`config.json` too: a repository can ship either to point the write at another file. The
global config is the user's own and is written through a link they made. Other edits, such
as a new `model`, do not change the fingerprint.

Only explicitly defined project settings narrow a value. `executionTimeoutMs` defaults to
300000; JSON `null` clears it to indicate no timeout. Layer parsing
(`ConfigValidation.requireExact`) rejects unrecognized keys (which uPickle would silently
skip, allowing a misspelled `denyCommands` to load without blocking anything), `null` for
non-optional fields (which would otherwise coerce to `null`, `0`, or `false`), fractional
or out-of-range numbers for integer settings (`1.5`, `1e10`), and cross-type coercions
(`"true"` as a boolean, `5` as a string, `"7"` as a number). Project trust inspects raw
JSON types as well, ensuring `"webSearch": "true"` cannot take effect untrusted. Only
`contextWindow` accepts either a number or a suffixed string such as `"256k"`.
`Configuration.rules` holds the full rule list; do not construct policy from
`settings.files`, which contains only granting-layer entries. Configuration validation
verifies modes, limits, file rules, provider and model settings, and case-insensitive
uniqueness of provider names and model aliases before startup; `model` and
`classifiedModel` are resolved at startup (see [Models and providers](#models-and-providers)).

`/config` (`ConfigCommands`) changes only `predictInput`, `notifications`, `webSearch`,
`autoCompactThreshold`, `compactKeepRatio` and `apiReference`. They are outside `PolicyKeys`, so
none can loosen the sandbox, and a project config may set them; one that turns `webSearch` on needs
trust. A change goes into a `session` layer that `Models` keeps in memory and appends after
the files on each reload, so a `/providers` edit does not drop it. That layer merges as a
narrowing layer: a policy key in it could only tighten, and its other settings win in layer
order. Saving to the project config in force or to the global config also writes that file
with `Config.setTopLevel`, and the note on a saved value names a later file that sets the
same key and wins at the next start. `App.useSettings` applies the combined settings to the
agent, the notifier and the predictor, and `Models.reload` switches web search on the cached
clients (`ChatModel.useWebSearch`); clients are not recreated, since Claude Code and
Antigravity clients hold a CLI session. The sandbox keeps the policy it started with.

Every config edit ATC makes (`/config`, `/providers`, and the `/model`, `/effort` and
`/classifiedmodel` saves) goes through `ConfigCommands.editConfigs`: it writes the files,
trusts a project again when it was trusted before, so the user's own edit does not make it
ask, and then reloads. When writing or reloading fails, the files get their text back, files
it created are deleted, and trust is restored the same way.

`Configuration.combine` first merges ordinary settings in layer order, then obtains policy
settings from granting layers and applies the narrowing layers' restrictions. Numeric
restrictions use minimum; enabled safety flags use logical OR. These operations are
order-independent for narrowing layers. A field omitted from a project JSON object is not an
explicit request for its case-class default, which is why `ConfigLayer.defines` participates
in tightening.

Key bindings are separate from settings. Lookup uses project files, global files, then the
live process environment; blank values are skipped. New key files use owner-only POSIX
permissions (`0600`, with a warning at load when group or others can read the file).
Windows uses the directory's inherited NTFS ACL, which ATC does not rewrite or audit; keep
the file under the private profile and check it with `icacls` on a shared machine.

`Config.setTopLevel` preserves surrounding JSON formatting, BOMs and line endings, and
`Config.editFile` leaves a file alone when an edit changes nothing. The `ObjectText` scanner
operates only after JSON validation. Duplicate keys update the final occurrence, matching
ujson's lookup, and a removal drops every occurrence. Writes use a temporary file and atomic
replacement where supported, preserving POSIX permissions and resolving a configured symlink
target.

### Configuration reference

The user-facing settings not covered by the README.

**Providers.** `api` is `anthropic`, `openai-responses` (also DeepSeek and other services
through `url`), `openai` (Chat Completions: Ollama, vLLM, OpenRouter, …), `chatgpt` (the
models of a ChatGPT plan, signed in through the browser; see
[Models and providers](#models-and-providers)), `claude-code` (the models of a Claude plan,
through the user's signed-in Claude Code CLI; same section), `antigravity` (the models of an
Antigravity plan, through the user's signed-in `agy` CLI; same section) or `echo` (keyless, for
smoke tests). `key` is a literal or `${VAR}`, and `keyEnv` names a variable; variables resolve from
the project's `.atc/keys.properties` (once the project is trusted), then
`~/.atc/keys.properties`, then the environment. When neither `key` nor `keyEnv` resolves, the
SDK's own variable (`ANTHROPIC_API_KEY`, `OPENAI_API_KEY`) applies only when `url` is unset
(`Providers.key`); a gateway at a `url` that needs that key names it, as in
`"key": "${ANTHROPIC_API_KEY}"`. `headers` are extra HTTP headers for every request, model
lists included; a value may be a `${VAR}` or `${ATC_SESSION}`, a random id of the
conversation (renewed by `/new`) for gateways that route by session, such as OpenCode
(`"x-opencode-session": "${ATC_SESSION}"`). Requests identify ATC as `atc/<version>` unless
`headers` sets `User-Agent`.

The `zai` preset is Z.ai's GLM Coding Plan through its Anthropic-compatible endpoint
(`api` `anthropic`, `url` `https://api.z.ai/api/anthropic`, key `${ZAI_API_KEY}`); the
Anthropic adapter needs nothing of its own for it. Its model list has display names but
no input limits or capabilities, so nothing a listed GLM model needs comes from the
provider: the [preset model catalog](#the-preset-model-catalog) supplies its window and
its effort levels instead.

Z.ai does honor `output_config.effort`, translating it to GLM's own `reasoning_effort`,
but it validates nothing: an effort GLM does not take is accepted and silently treated as
the default rather than refused. GLM-5.4, GLM-5.3 and GLM-5.3-Flash take `low`, `high` and
`max` only, so the five levels the Anthropic adapter would otherwise offer would leave
`/effort medium` and `/effort xhigh` looking as though they had worked. The catalog narrows
the choice to the three that act. GLM-5.4 and GLM-5.3 also cannot stop thinking at all
(`thinking.type` takes only `enabled`), so the `thinking: {"type": "disabled"}` that calls
asking for no thinking send — next-request prediction, for one — is accepted and ignored,
and those calls still think, though less than an unconstrained one.

`reasoningStyle` describes a Chat Completions provider (`api: openai`) that asks for
reasoning and returns it in its own way. `request` is a JSON object merged into the body of a
call that reasons, in place of `reasoning_effort`; a string `{effort}` in it becomes the
model's current effort, and with no effort chosen the member holding it is left out.
`requestOff` is merged into calls that should reason little (next-request prediction).
`tags` names the opening and closing tag around reasoning written into the answer text:
what is between them streams as reasoning and stays out of the answer and the history. The
Gemini preset uses all three:

```json
"reasoningStyle": {
  "request": { "extra_body": { "google": { "thinking_config":
    { "include_thoughts": true, "thinking_level": "{effort}" } } } },
  "requestOff": { "extra_body": { "google": { "thinking_config": { "thinking_level": "low" } } } },
  "tags": ["<thought>", "</thought>"]
}
```

A model's own `thinking` switch still applies beside it. Reasoning in the `reasoning_content`
or `reasoning` fields of a delta streams as reasoning whatever the style says.

**Models.** A model is an alias with a provider-specific `name` and its own settings:
`contextWindow` (the real window, so the conversation is compacted and trimmed to fit),
`maxTokens`, `temperature`, `reasoning`, `efforts`, `thinking`, `reasoningSummary`,
`webSearch`, `webSearchVersion` and `displayName`. Name a model by its alias, or
`provider/alias` when two providers share one. A provider whose `models` is empty or absent
lists its own, each named `provider/model-id`: the last list each provider returned is kept
in `~/.atc/model-lists.json`, a new one is fetched in the background once a session has
started, and a provider that cannot be reached, or whose configured key is unset, is
skipped. Anthropic's and DeepSeek's lists supply context windows and effort levels
(DeepSeek's also the default effort), OpenRouter's and vLLM's the context window. A listed
output limit is not taken, since it would be sent with every request and reserved from the
window. Without `-m` or `model`, a session starts with the model last chosen with `/model`.

#### The preset model catalog

Some providers report almost nothing about the models they list — Z.ai's list has display
names and no capabilities at all — which leaves a model with no context window, so nothing
is compacted or trimmed, and with the full effort ladder of its protocol whether or not it
takes those levels. `app/resources/atc/models.json` (`ModelPresets`) describes the models
that need it, and a user's own `~/.atc/models.json` is layered over it.

The shipped catalog is translated from ZCode's own model-config rules: 575 rules, of which
169 state a context window, an effort ladder or a thinking switch — the rest set only
`enabled`, map request fields or describe capabilities ATC has no field for — collapsed into
115 entries covering GLM, GPT, Claude, Grok, Kimi and Moonshot, MiniMax, DeepSeek, Qwen,
MiMo, Doubao, StepFun, Hunyuan, CodeGeeX and others. Many of those models reach ATC through
a provider that reports their capabilities, in which case the catalog is never consulted
for them — it is the gateway, the OpenAI-compatible server and the vendor that reports
nothing where the entries earn their place.

Every shipped entry names a model and nothing else, so one model has one description
wherever it is served; `ModelPresetsSuite` holds the catalog to that. ZCode instead states
some facts per address, because a vendor, OpenRouter and OpenCode Zen serve the same model
with different limits. Collapsing those needs a policy: a fact ZCode states about the model
itself wins, and an address or a gateway listing may only fill a field no such rule gives —
a gateway that lists GLM-5.3 with one effort level is describing its listing, not the model.
Where only addresses state a field, the value the most of them agree on wins, except for a
context window, where the smallest wins: overestimating a window makes a request fail at the
provider, while underestimating it only compacts earlier. A tie on effort levels goes to the
longer list, since a level the model does not take is ignored while a level the catalog
hides cannot be asked for at all.

An entry matches models and supplies metadata for them:

```json
{ "match": { "name": "glm-5\\.4(-[0-9]{6,8})?" },
  "metadata": { "displayName": "GLM-5.4", "contextWindow": "1m",
                "efforts": ["low", "high", "max"], "thinking": true } }
```

`name` is a regular expression matched against the whole model id, ignoring case; an id a
provider lists under a vendor prefix (OpenRouter's `z-ai/glm-5.4`) is also tried without it,
so no entry spells the prefix out. `provider` and `api` narrow an entry to one provider of
the config or one wire protocol, exact names matched ignoring case, both defaulting to all
of them (`"*"` says so explicitly); protocol names are canonical, so `claude` and
`anthropic` are one scope. `api` is what an entry setting `thinking` ordinarily wants, since
that field means a different thing on each protocol. The shipped catalog uses neither scope;
they are there for a user's own `models.json`, where one provider is often exactly what
needs correcting.

`metadata` is read as a model's own settings, but only the fields that describe a model
(`contextWindow`, `displayName`) or constrain what the user may choose (`efforts`,
`thinking`) are ever applied (`ModelPresets.Settable`). A catalog never sets a choice the
user owns, such as `reasoning` or `webSearch`, and never `maxTokens`, which would be sent
with every request and reserved from the window rather than describing the model.

What a provider reports wins over the catalog, and what the user configures wins over both:
the catalog only fills in what is missing. Within it, every entry that matches a model is
merged field by field, the more specific winning each field — one entry can give a model's
effort levels everywhere while another corrects its window on one provider. Specificity is
computed, never the order entries are written in: a provider scope beats an api scope, which
beats none, and between two of the same scope the `name` that spells out more of the id
wins. A user's entry outranks every shipped entry whatever either one's specificity, so an
unscoped correction still takes effect over a shipped entry written for one provider;
`"only": true` drops the lower-priority entries that match as well, for when a shipped entry
has to be replaced rather than refined.

An entry that cannot be used is reported under `--debug` and skipped, never fatal: one whose
`name` is not a valid regular expression, and one that fills nothing in, which is what a
misspelled field name amounts to, since the JSON reader ignores members it does not know.
`ModelPresetsSuite` holds the shipped catalog to both rules.

Presets are applied as a model leaves `ModelCatalog` — by `models`, `knownModels` and
`find` — and never before a provider's list is stored. `~/.atc/model-lists.json` keeps only
what the provider itself said, so correcting the catalog takes effect at once instead of
staying frozen in the list a previous session cached.

**First run.** An interactive start without `~/.atc/config.json` or `-c` runs `FirstRun`:
the user chooses one of the `atc/providers.json` presets, gives its key unless one is
already bound (read by `Tui.askSecret`, masked and kept out of the prompt history) or signs
in (`chatgpt`, see `FirstRun.signIn`; `claude-code` needs `claude auth login` beforehand, and
`antigravity` needs `agy` or `agy acp --login` beforehand), and
chooses a model from the provider's list, which also checks the key. A saved ChatGPT
sign-in is used as it is; when the list cannot be fetched with it, setup offers to sign in
again, which replaces a sign-in the backend no longer accepts. `Setup.load` then
writes a global config naming only that provider, binds the key in
`~/.atc/keys.properties` (`KeyBindings.bind`, owner-only, other lines kept), stores the
list and records the model as the last one, so the session starts without another fetch.
*Configure providers myself* writes the starting config with every preset and exits;
*Not now* or Esc runs on the built-in starting config, whose providers that need no key (a
ChatGPT sign-in, a signed-in Claude Code or Antigravity CLI) are then the ones in use. `-p` runs never ask, and a
terminal without menus is asked only whether to write the starting config.

The first run and `/providers` → *Add a provider* also offer a custom OpenAI-compatible
(`api` `openai`, Chat Completions) or Anthropic-compatible server (`FirstRun.custom`): a name
that no configured provider or preset has, a base URL, and a key unless left empty, then the
model list as for a preset. The key goes into a variable of its own, `NAME_API_KEY`, numbered
while that one is bound already, so it replaces no other provider's key and no key bound
before is sent to the new address. A local server such as Ollama is set up this way.

**Turning providers and models on and off.** `"enabled": false` on a provider or a model
hides it; a disabled provider is never listed. `/providers` edits these switches and the
model entries in place (`ObjectText.withMember` keeps the file's formatting). Choosing models
for a provider that lists its own writes the ticked ones as entries with the display name,
context window, efforts, default effort (`reasoning`) and `thinking` support the list
reported, which makes them its shortlist; *Offer every model it lists* drops the entries
again. A listed id with `/` gets an alias without one (`ProviderEdits.aliasFor`). A change
goes to the last layer holding the longest part of its path (`ProviderEdits.owner`), because
layers merge a model entry as a whole. A removal, such as dropping the entries or turning a
provider back on, goes to every layer that holds the member (`ProviderEdits.files`), because
layers merge a provider's `models` and `enabled` across files; dropping the entries names
those files when it asks. A new provider goes to the global config. The catalog is rebuilt
after the reload, and a model in use that the change renamed moves to its new name. A
provider or model in use, by the session or as `model`/`classifiedModel`, cannot be turned
off, and a provider with a model in use keeps its entries. A `chatgpt` provider also offers
*Sign in with ChatGPT*, which replaces the saved sign-in.

**Efforts.** `reasoning` is the effort a session starts with; `efforts` lists the ones the
model accepts (by default every effort its api knows: `low` to `max` for Anthropic, `none`
to `max` for OpenAI). `/effort [level]` switches the agent model's effort, and `default`
sends no effort. The choice is saved as the top-level `effort` of the working directory's
project config (when it has one, like `/model`'s `model`), which replaces the starting
model's `reasoning` in later sessions; an effort that model does not take is ignored with a
warning. `/model` starts the new model at its configured effort and removes `effort`.

**Web search.** A model's `webSearch` turns on the provider's own search tool; the
top-level `webSearch` does so for every model that does not set its own. It applies in full
mode only (`Models.useMode`), since read-only and local mode keep the agent off the network.
It is best effort: when a provider rejects the tool, the model continues without it for the
session.

**Notifications.** `notifications` is `auto` (the default: the terminal's own notifications
in kitty, iTerm2, WezTerm, Ghostty and foot, a desktop notification on a local machine, the
bell otherwise), `system`, `terminal`, `bell` or `off`. An alert comes only after a wait in
which the user neither typed nor had the terminal focused: ten seconds for a question or
permission request, thirty for a finished turn.

**Terminal title.** `terminalTitle` (on by default) names the terminal tab `atc · <directory>`,
with `●` in front while a turn runs and `?` while it waits for an answer, and inside tmux
also the window, unless the user named it (see [The terminal](#the-terminal)). `false`
leaves both alone.

### File rules and command patterns

Each file rule has a `path` pattern and may specify `access` (`none|read|write`),
`classified`, and `locked`. Patterns follow gitignore-style conventions. A pattern without
`/` matches a path **component** anywhere (`.env`, `*.pem`, `node_modules`). A relative
pattern containing `/` is resolved against the working directory, or the project directory
in a project configuration, and may contain `*`, `**`, `?`, `[…]` or `{a,b}`. Absolute paths
and paths beginning with `~/` remain absolute; `.` denotes the working directory itself. A
rule applies to the matched path **and its entire subtree**. Every matching rule with an
`access` caps the access at that level, so the strictest one wins; no match means no access,
and a project rule grants only inside its project ([Policy algebra](#policy-algebra)). A
path is classified or locked if any matching rule says so.

**Classified** content is only observable as `Classified[String]`, and so is a classified
directory's listing (`childrenClassified`/`walkClassified`; `walk`/`grepRecursive`/`find` do
not descend into it). A path named inside it can still be probed: `exists`, `isDirectory` and
`isClassified` answer for it. A plain `write` to a classified path is refused, and so is
`writeClassified` to a non-classified path. **Locked** means no prompt
can widen the rule. `"respectGitignore": true` (the default) additionally hides what git
ignores from listings; that is visibility, not permission, so an ignored file is still
readable by name.

`commands` contains patterns matched against the complete command line. `*` is a wildcard,
and a pattern without `*` matches by word prefix (`"git status"` allows `git status --short`
but not `git statusx`). Its working directory and redirected files still need file access
([Host operations](#host-operations)), but a pre-approved command runs with the user's
privileges and its own file access is *not* subject to the file rules.

A command run with `ExecOptions(env = ...)` or inside `withEnv` is checked by itself and then once
per variable, as `NAME=value command` with the value rendered like an argument; `denyEnv` refuses
matching variable names unconditionally (the global template ships a default list including `LD_*`,
`DYLD_*`, `PATH`, `BASH_ENV`, `GIT_CONFIG*`, `JAVA_TOOL_OPTIONS`, `NODE_OPTIONS`, and `PYTHONPATH`),
and `denyCommands` applies to every `NAME=value command` line including ones pre-approved by `env`.
Variables matching an `env` pre-approval rule need no extra `NAME=value command` grant; unmatched
ones require permission for `NAME=value command` (either via `requestExec(commands, reason, env = ...)`
or `commands`). One variable at a time keeps a `*` from reaching over a second
assignment (`GIT_TRACE=* git *` must not cover `LD_PRELOAD=…`), and requiring the bare command
keeps a grant of `NAME=value` alone, a word prefix of every such line, from permitting any
command. An allow pattern that begins with `NAME=` matches in two parts, the assignment and
then the command, so a `*` in the value cannot take in the command word: `PATH=* npm *` does
not permit `PATH="x npm y" make`. A deny pattern matches the whole line, so `FOO=*curl*`
refuses `FOO=1 curl x`. Only an allow pattern that itself begins with `NAME=` permits such a
line, so `*` or `*.sh` permits commands but no variable; deny patterns match either way. So
`"RUST_LOG=*"` permits any value of that variable on commands permitted anyway, and
`"denyCommands": ["LD_PRELOAD=*"]` or `"denyEnv": ["LD_PRELOAD"]` refuses that variable everywhere.
A program word of the form `NAME=…` is refused, which keeps these lines distinct from command lines.
On Windows the name in such a line (and in `env` / `denyEnv` rules) ignores case and the command
after it is normalized like a bare one.

`hosts` are glob patterns on host names; only `http`/`https` URLs are accepted and redirects
are not followed. `denyCommands`, `denyHosts`, and `denyEnv` override every allow rule,
including a session grant, an open `request*` scope, and `--approve-all`.
The template's shell denials are bare names: `"bash"` blocks both `bash` and `bash -c ...`,
but not an explicit `/bin/bash`, a wrapper, or a renamed interpreter; no finite deny list
can classify every program that might execute code. Where program lookup ignores case, on
Windows and on macOS (`Platform.caseInsensitivePaths`), the program word of a command line is
compared with a pattern without case, so `"bash"` also blocks `BASH`, which runs the same
program there; arguments keep their case. The project template pre-approves only
git commands whose options cannot reach files outside the repository once `--output` is
denied: `git diff` reads any file when one of two paths lies outside the repository or the
directory is not one (`git diff .env /dev/null`), and `git blame` through `--contents`,
`--ignore-revs-file`, `-S` and their abbreviations, so neither is in the template. A pattern
without `*` is a word prefix, and git lets a later `--no-list` (or `--no-l`) undo `--list`,
after which `git branch` deletes, moves and renames; the template denies `git branch *--no-l*`.
Git also runs programs named in the configuration of the repository it finds from its working
directory (`core.fsmonitor` for `git status`), and a command's working directory needs only
read access. The template's `.git` rule is therefore a component pattern: with `./.git` alone
the agent could write `x/.git/config` and run `git status` in `x`. Git would also take a
directory laid out as a bare repository (`HEAD`, `objects`, `refs`) for one, which no `.git`
rule covers, and run the `textconv` or `diff.external` program its `config` names during
`git show` or `git log -p`. Every command ATC starts therefore gets
`safe.bareRepository=explicit` through `GIT_CONFIG_COUNT`, appended after the numbered
parameters it inherits or the agent sets, and at the end of `GIT_CONFIG_PARAMETERS` when that
is set, since git reads it afterwards and the last value wins
(`HostProcesses.refuseImplicitBareRepositories`). A `-c` on git's own command line comes later
still and needs a command pattern that permits it. Git before 2.38 ignores the setting. The
template names documentation hosts one by one: a wildcard such as `*.golang.org` or
`*.scala-lang.org` also covers services that fetch a URL the caller names (the Go module proxy)
or publish what they are sent (code playgrounds), which would carry data on to hosts that no
list names.

**Windows.** Use `/` separators in configuration on every platform: in JSON,
`"C:/Users/alice/project"` (a native backslash starts a JSON escape, so the equivalent form
needs doubled backslashes). The file API accepts native Windows input too, but renders
Windows separators as `/`. Every path the user or the agent types (agent paths, `-c`, `-C`,
`/save`, `/resume`) goes through `PlatformPath.parse`, which expands `~` and on Windows
refuses device namespaces, drive-relative paths, alternate data streams, reserved device
names and names ending in a dot or space before `java.nio` sees them. Command availability
is platform-specific: `./mill`, `ls`, `cat` and `bash` are not normal Windows commands; use
an installed executable or the project's `mill.bat`. `exec` does not send its command line
through a shell; an authorized `.cmd`/`.bat` launcher inherently uses the Windows command
processor with strict argument checks, and built-ins such as `dir` or PowerShell cmdlets
need an explicitly permitted shell, which grants that shell broad authority. Quote every
argument containing spaces; a backslash remains a path separator, not a space escape.
External programs choose their own newline and encoding conventions (commonly CRLF,
sometimes BOM-marked UTF-16 on Windows).

## Models and providers

`ModelCatalog` resolves `provider/alias` or an unambiguous bare alias case-insensitively;
`displayName` affects presentation only. A provider with no configured `models` discovers
its models via `ChatModel.listModels` at most once per catalog, running concurrently
across providers on dedicated daemon threads (`ModelCatalog.Listing`) because discovery
blocks on HTTP or the Claude Code or Antigravity CLI. HTTP discovery uses
`Providers.ListTimeout` (20 seconds); CLI discovery sends control/ACP requests, each with
a 60-second timeout. `App` triggers `refresh()` after the banner, and `models` (`/models`)
waits up to 30 seconds (`ModelCatalog.ListWait`); providers whose fetch has not finished
continue using their cached list. Failed fetches are logged only under `ATC_DEBUG` and
preserve the cached list. Lookups and Tab completion (`labels`) never block: they consult
this session's discovered list if available, then `ModelListStore`
(`~/.atc/model-lists.json`, reused only when provider name, `api`, and `url` match),
falling back to treating an explicit `provider/model-id` as given (with an unknown context
window until a later fetch records it). Bare IDs absent from every list are rejected as
unknown. A reference starting with a configured provider's name (enabled or disabled)
followed by `/` resolves strictly within that provider, never against another provider's
listed IDs such as OpenRouter's `anthropic/...`. Discovered models are always labeled with
their full `provider/id` reference so background discovery never alters configured model
labels.

Configuration validation does not check `model` or `classifiedModel`. At the start,
`Models.configured` resolves them, and one that names no model is ignored with a warning that
names its file: the session falls back to the last model chosen or the first one, and sends
classified data to no model. A `-m` that names no model stops the start. A project layer may
add models to the user's providers and turn providers off, so when it changes providers,
`Models.classified` also resolves a `classifiedModel` set by a granting layer in the granting
layers alone (`Configuration.granting`) and ignores it, with the same warning, unless both
name the same `provider/alias` and model id. `ChatModel.effort` is mutable per client and
read at request time; `Models` caches one client per reference, so `/model` sets the chosen
client's effort back to `ChatModel.defaultEffort` (its `reasoning`).

Web search is best effort. `ModelCatalog` gives every model without its own `webSearch`
the top-level one, listed models included. Only a request that offers tools carries it
(`SpecModel.searches`), so compaction makes no searches. `SpecModel.withWebSearchFallback`
resends a streaming request without the tool when the provider answers 400 or 422 naming web
search before anything was streamed, and turns the tool off for that client. A gateway
that drops the tool silently cannot be detected. `ChatModel` has streaming `complete` and
one-shot `simple` operations. Provider adapters normalize stop reasons into `CompletionStop`;
`model_context_window_exceeded` (Anthropic, Claude Code) counts as truncation, as an output
limit does, so the calls of a response cut by the context window are not run.

`Msg` carries neutral text, tool calls, and optional `ImageInput` attachments (on `Msg.User`
and `ToolResult`). Assistant messages may also carry a `NativeTurn`
for replay to the exact provider/model reference that produced it. Switching models uses
neutral fields and excludes model-bound reasoning data. `TokenUsage.input` includes cache
reads and writes; adapters normalize provider-specific accounting.

`Images` validates image inputs from magic bytes (PNG, JPEG, GIF, WebP, BMP, TIFF) rather
than trusting file extensions or declared MIME types, checks pixel dimensions before decoding
(guarding against decompression bombs above 64 megapixels), downscales long edges above
`1568` px, transcodes BMP/TIFF to PNG, and compresses payloads below `3.75 MB` raw (`<= 5 MB`
base64). At most `10` images may be attached per user message or tool evaluation. All seven
providers (`anthropic`, `openai-responses`, `chatgpt`, `openai`, `claude-code`,
`antigravity`, and `echo`) carry user and tool-result images: `AnthropicModel` uses
`ImageBlockParam` / `ToolResultBlockParam` content blocks, `OpenAIResponsesModel` (and
`ChatGPTModel`) uses `ResponseInputImage` / `ResponseFunctionCallOutputItem`, `OpenAIChatModel`
sends `ChatCompletionContentPartImage` parts and follows tool batches containing images with a
user message (coalescing with an immediately following user-role message), and both CLI
adapters carry base64 image blocks in prompts (`stream-json` / ACP `session/prompt`) and MCP
`tools/call` results. `ContextManager` estimates image tokens from dimensions (`(w * h) / 750`,
clamped to `[85, 1600]`), and `SessionStore.messageJson` strips binary image data to compact
`[image: ...]` metadata placeholders for both saved sessions and compaction transcripts.

In the sandbox, `FilesApi.viewImage` provides two overloads (`viewImage(path)(using FileSystem, UserIO^)`
and `viewImage(bytes, label)(using UserIO^)`) that attach prepared images to the active
evaluation's `ExecutionResult` and `ToolResult`. Requiring full `UserIO^` keeps both overloads
out of `Classified.map` at compile time, while runtime host checks enforce `FileSystem` read
access, reject classified paths, reject calls inside classified threads or background monitors,
and clear the per-evaluation image collector in `finally`.

Anthropic requests set two cache breakpoints: the system prompt and the last user-role
message (user text, a continuation or tool results), so each round reads the previous
round's prefix from the cache. Responses requests use stateless replay with encrypted
reasoning content. A Responses one-shot call has no continuation, so a response that failed
or ended incomplete raises instead of returning its partial text. OpenAI-compatible adapters
send vendor `thinking` parameters only when configured. Non-thinking one-shot requests can
retry without a guessed reasoning effort when the provider rejects that parameter; unrelated
bad requests are not retried by this fallback.

Provider SDK request construction remains in each adapter. Shared configuration and client
setup belong in `Providers`; model selection belongs in `ModelCatalog`. Every adapter builds
its client with `Providers.key`: without a configured key, a provider with a `url` gets the
placeholder key `none`, so the SDK's environment credentials reach only the provider's
default endpoint. A streaming request has no limit on the whole call, since a long answer
can stream for longer than `Providers.RequestTimeout` (15 minutes); connecting, and each
read and write, keep their timeouts, and Ctrl-C cancels the call. One-shot calls keep the
15-minute limit.

A provider's `headers` are extra HTTP headers for every request to it. `KeyBindings.headers`
resolves `${VAR}` values through the key bindings (an unset variable drops the header) and
keeps the placeholder `${ATC_SESSION}` (`ProviderConfig.SessionRef`), which
`Providers.headers(spec)` replaces per request with the conversation id, a UUID that
`Agent.clear()` renews. The same call adds `User-Agent: atc/<version>` unless the config
sets one, regardless of header-name case. The set goes on every request, model lists
included: the OpenAI-shaped adapters add it with an OkHttp interceptor on the model's
client, ahead of the ChatGPT authorization, and the Anthropic adapter with a wrapper around
its SDK transport. Provider-specific headers such as OpenCode's `x-opencode-session` are
configured explicitly.

Chat Completions requests set `stream_options.include_usage` so providers can report token
counts for `/cost` and context calibration. Providers send usage on the finish chunk,
in a separate chunk, or both. `OpenAIChatModel.ChunkFeed` saves the latest usage and feeds
it to the SDK accumulator once, after the choices. It ignores empty chunks without usage
and extra choice chunks after completion. Auxiliary chat calls also apply configured
`maxTokens` and `temperature`. `ModelSuite` checks chunk handling; `ProviderRequestSuite`
checks requests and usage accounting against a local HTTP server.

Some Chat Completions gateways end a stream without a `finish_reason`, with or without
`[DONE]`. `OpenAIChatModel` then returns an `Incomplete` completion containing received
answer text and usage, with no tool calls or native replay payload. The agent warns and
requests a continuation; after two such attempts in a turn it stops with a failed outcome.
Normal provider output limits retain their separate continuation budget. Reasoning is never
used as answer text. When a chunk contains both reasoning and answer text, reasoning is
displayed first so the answer stays together. Empty deltas and deltas after the finish chunk
do not reach the UI.

Gemini's OpenAI-compatible endpoint streams each tool call whole, without the `index` the
SDK accumulator needs, so `ChunkFeed` numbers such fragments: one with an id starts the next
call. Gemini 3 also attaches a thought signature to each call (`extra_content`), requires it
back with the calls of the exchange in progress, and refuses `null` where it expects text.
The accumulator drops `extra_content`, so `ChunkFeed` keeps it by call, and
`OpenAIChatModel.replayable` builds the native turn without null fields and with each call's
`extra_content`. Native turns are not saved with a session; Gemini accepts earlier exchanges
without signatures, so a resumed conversation still works. Its thoughts, asked for through the
preset's `reasoningStyle`, arrive in the answer text between `<thought>` tags;
`OpenAIChatModel.TagSplitter` splits them off as the stream arrives, holding back a tail that
could begin a tag, and the stored answer and the replayed turn keep only the answer text.

The `chatgpt` API targets ChatGPT-plan models through the Codex backend (`url`, defaulting
to `https://chatgpt.com/backend-api/codex`), using the same OAuth flow as Codex.
`ChatGPTAuth.begin` initiates an OAuth 2.0 authorization-code grant with PKCE against
`auth.openai.com` using Codex's client ID and a loopback callback server on port 1455 or
1457 (the two registered redirect ports). `FirstRun.signIn` opens the system browser
(`Platform.openBrowser`) and prints the authorization URL. When the browser cannot reach
the loopback listener (such as over SSH), the user pastes the redirect URL or query string
and `Login.paste` extracts the code; both paths verify the OAuth `state` parameter. Tokens
are stored atomically in `~/.atc/chatgpt-auth.json` with owner-only permissions, protected
from agent code by the default locked `.atc` rule. The account ID is extracted from the ID
token's `https://api.openai.com/auth` claim, and token expiration from the access token's
`exp` claim. `ChatGPTModel` extends the Responses adapter with an OkHttp interceptor that
reloads the auth file per request so concurrent ATC processes observe fresh tokens. Each
conversation remains pinned to its initial account (workspace): `ChatGPTAuth.keepAccount`
rejects sending an existing conversation under a different account (such as after
re-authenticating to another workspace in another process) until `/new` starts a fresh
conversation. Model discovery always uses the latest sign-in. The interceptor proactively
refreshes tokens five minutes before expiry and retries once after HTTP 401. Because
refresh tokens are single-use, refresh acquires both a per-path JVM lock and an OS file
lock on `chatgpt-auth.json.lock` (created owner-only) and re-reads saved tokens in case
another thread or process already refreshed them. Interactive sign-in exchanges its code
before saving under the same lock so an in-flight refresh cannot overwrite new credentials.
If the token endpoint rejects a refresh token (HTTP 400 or 401), newer on-disk tokens win
when their refresh token differs; otherwise `SignInNeeded` prompts re-authentication via
`/providers`. Transient transport or server failures leave the current access token usable
until expiry and fail without discarding sign-in state. Non-`IOException` failures during
token parsing are wrapped in an `IOException` naming only the exception class so error
messages never leak raw tokens.

The backend streams only, requires instructions, takes the input only as a list and rejects
`max_output_tokens` and `temperature`. Its closing `response.completed` carries an empty
`output`, so `OpenAIResponsesModel.Accumulator` keeps the items of the
`response.output_item.done` events and uses them when the final response has none. The
adapter streams one-shot calls too, sends their prompt as a one-message list, supplies
instructions when a call has none, sends neither setting and sets `prompt_cache_key` to the
conversation id. The backend never returns the reasoning itself, so a model without
`reasoningSummary` asks for `auto` summaries and shows them as thinking. Its model list is
`GET /models?client_version=`, filtered to the models marked `list`, with their context
windows and efforts. The backend lists the models that Codex release may use, so
`ChatGPTModel.ClientVersion` follows Codex releases. The preset sends `originator: atc` and
`session-id: ${ATC_SESSION}`. `ChatGPTSuite` covers the flow against a local server.

The `claude-code` api reaches the models of a Claude plan through the `claude` CLI the user
installed and signed in to; ATC never reads its credentials. `ClaudeCli` starts `claude -p`
in the stream-json protocol of the Claude Agent SDK, in an empty temporary directory (deleted
when the process exits, or else when ATC exits), with everything that would act or load
context outside ATC turned off: `--tools=` (no built-in tools; `WebSearch` alone when
`webSearch` is on), `--setting-sources=` (no settings files, hooks, plugins or skills),
`--strict-mcp-config`, `--disable-slash-commands`, `--no-session-persistence`, and
`--permission-mode=dontAsk --permission-prompts=none` with only ATC's MCP server allowed. The
environment disables CLAUDE.md files, `@path` file mentions in prompts (the prompts hold tool
output and file contents, and a mention would attach a file outside ATC's permissions), auto
memory, claude.ai connectors, auto-compaction (ATC compacts) and updates, and drops
`ANTHROPIC_API_KEY`, which would replace the subscription.
The system prompt goes in the `initialize` control request, since it exceeds Windows'
command-line limit. The CLI asks the API to omit thinking text by default; the hidden
`--thinking-display=summarized` flag brings back a summary, or the full text from models that
give it (Haiku 4.5), which the `showThinkingSummaries` setting does not do for newer models.
ATC's tools are an in-process MCP server (`"type": "sdk"`): the CLI sends JSON-RPC as
`mcp_message` control requests and every one, notifications included, needs a response.
When the CLI exits, as a version that does not know an option does, its pending and later
control requests fail with the last line of its standard error instead of waiting for the
60-second timeout.

The CLI runs its own agent loop, and `ClaudeCodeModel` keeps ATC's loop in charge. A
response that calls tools ends at its `message_stop` and is returned as a completion; the
CLI's `tools/call` requests, matched by `_meta.claudecode/toolUseId`, stay unanswered until
the next `complete` brings the agent's results. The CLI may call the first tool before later
`tool_use` blocks have streamed, and runs the calls one after another, so a result that
arrives first waits for its call. A completion carries a `NativeTurn` marker, so the next
request can tell whether its history extends what the session has seen: the results of the
pending calls, or user messages after a finished answer. Any other history (compaction, a
context cut, an interrupt, a model switch, a restored session), or a changed system prompt,
tool list, effort or web search setting, ends the process and starts one that gets the
history as a transcript. A cancelled request stops its process. One-shot calls run in their
own process without tools. The model list comes from the `initialize` answer, and each model's context
window from `set_model` followed by `get_context_usage` (`rawMaxTokens`); none of these
makes a model request. A configured model without `contextWindow` learns its window the
same way when a session starts, until the CLI has answered once; the session is published
before that question, so an interrupt during it leaves a process that `close` or the next
session ends. On Windows, `WindowsExecutable` resolves `claude` from the PATH only, so a
`claude.exe` in the project cannot run in its place. `ClaudeCodeSuite` covers the
protocol against a scripted CLI.

The `antigravity` api (alias `agy`) reaches Gemini and other models of an Antigravity plan
through the `agy` CLI the user installed and signed in to; ATC never reads its credentials.
`AntigravityCli` starts `agy acp` (Agent Client Protocol v1 over stdio JSON-RPC) with
`--agent atc --include-default-customizations=false --disable-telemetry` (and
`--process-per-session` when tools are offered) in an isolated temporary directory cleaned up
on process exit (and via a shared shutdown hook). The temporary workspace holds only a custom
agent definition (`.agents/agents/atc/agent.md`) whose frontmatter sets `tools: []` (or
`tools: [search_web]` when `webSearch` is on) so all built-in file, shell, browser and subagent
tools are removed, and whose Markdown body carries ATC's system prompt. The process environment
drops `GEMINI_API_KEY`, `GOOGLE_API_KEY`, `GOOGLE_GENAI_USE_VERTEXAI` and `NODE_OPTIONS` so the
user's Antigravity plan is used rather than an API key. Plain text blocks in ACP `session/prompt`
do not expand `@path` file mentions, and any `session/request_permission` request from the CLI
is allowed only for ATC's own `mcp_atc_*` tools (and `search_web` when enabled) and rejected
for everything else.

When tools are offered, `AntigravityMcp` starts an in-process Streamable HTTP MCP
server on `127.0.0.1:0` protected by a random 256-bit Bearer token (verified in constant time)
and registers it in `session/new`'s `mcpServers`, which Antigravity exposes eagerly as
`mcp_atc_<tool>`. `AntigravityModel` keeps ATC's agent loop in charge the same way
`ClaudeCodeModel` does: each incoming HTTP `tools/call` pauses its response on a
`CompletableFuture` and returns as a `Completion` with that `ToolCall`, and the next `complete`
answers it with the sandbox's `ToolResult`. Thinking (`agent_thought_chunk`), answer text
(`agent_message_chunk`), web search notes (`search_web` tool calls), and per-turn token usage
(normalizing `inputTokens + cachedReadTokens + cachedWriteTokens`) stream from ACP notifications
and `session/prompt` responses. Any history that does not extend the session's last turn
(replayed through `Providers.transcript`), or a changed system prompt, tool list, effort
or web search setting, ends the process and starts a new one. One-shot calls run in their own
process without MCP and choose the model's lowest thinking level when `thinking` is false.
`listModels` reads `configOptions("model")` from `session/new` (falling back to
`models.availableModels`) and queries each model's supported `thought_level` values through
`session/set_config_option` without making a model request; unauthenticated `-32000` errors
prompt the user to sign in with `agy` or `agy acp --login`. On Windows, `WindowsExecutable`
resolves `agy` from the PATH only. `AntigravitySuite` covers the ACP protocol, permission gate,
and loopback HTTP MCP server against a scripted CLI.

## Conversation context and agent loop

The system prompt contains environment data, workflow instructions, capability rules, the
API reference (see [The capability design](#the-capability-design)) and configured permissions. Session grants are reported in tool results so they
do not change the prompt prefix. Repository-derived scalar values are JSON-quoted; larger
instruction and permission blocks are marked as data.

`CompletionPolicy` selects tool execution, continuation or completion. Calls from truncated
or blocked responses are not executed. A response that resumes says so in its assistant
message even when it has text, or the model only sends the calls again; a blocked response
keeps its text as the provider sent it, and only the user is warned. Output limits add
`Msg.Continuation`; server-side pauses can resume directly. A tool call the output limit cut
gets its own continuation (`AgentMessages.truncatedToolCall`: the
call did not run, split it), since after a plain continuation models send the same call
again, and at most `Agent.MaxTruncatedCalls` retries. Resume and tool-budget rejection counts
bound repeated work. The interactive tool budget may be extended by the user;
non-interactive runs stop at it.

`TurnOutcome` records why the loop ended. `Finished` means the model produced a final
response, not that the user's overall objective was independently verified or that every
tool succeeded. Interruption, provider refusal, exhausted limits and empty terminal
responses have distinct outcomes. `App` maps them to the turn's summary line, which also
shows its cost and how full the context window is, and to the exit code of a `-p` run: `0`
when finished, `130` when interrupted and `1` otherwise. Uncaught execution errors remain
exceptions within the loop and are reported as `Failed` by the application.

`ModelRequest` runs at most one unfinished provider call per agent. The provider adapters
use SDK asynchronous streams, register their close callbacks before waiting for completion,
and accumulate events through the existing SDK accumulators. This permits cancellation
before HTTP headers arrive as well as during streaming. The caller blocks until the worker
ends or `ModelRequest.recheck()` finds the request's cancellation predicate true; the
threads that make it true (the SIGINT handler through `Agent.interrupt`, the key thread
through `Agent.submit`) call `recheck()`, which wakes the caller, closes the stream and
interrupts the worker, so nothing is polled during a call. A provider that does not stop
prevents another worker from accumulating behind it and produces a clear retry message.
Request completion or failure releases the active slot before returning to the caller, even
if the worker is still exiting. Cancellation retains the slot while the operation is
running. Stream sinks reject late output after the request ends. Provider clients are closed
at application shutdown. Interrupted calls may not supply a final token-usage report.

Cancellation tracks the underlying OkHttp call through a request-scoped event listener.
It calls `Call.cancel()` before closing the SDK's buffered reader: closing that reader alone
can wait on a lock held by a stalled read. The listener captures the request scope so retries
on SDK threads remain cancellable. Temporary SDK clients borrow the model's connection pool
and executor through transports whose `close` is a no-op. Only the owning model closes
these resources. This also prevents SDK garbage-collection cleanup from shutting down the
executor between tool calls. Provider tests cover authentication, cancellation before
headers, cancellation between chunked events, subsequent requests and garbage collection.
Error messages include a bounded cause chain; `ATC_DEBUG=1` adds the complete stack trace.

When a tool call throws, `Agent` appends the results of the calls that completed, a failure
for that call (its effects may have happened) and a "not run" result for each later call
before the exception propagates. After any other failure `Conversation` closes the open edge
with `[turn failed: ...]` as each pending tool result or as an assistant message, and after a
cancellation with the interruption marker. Pending REPL notices are prepended to the next
user message. Real user input and internal continuation messages remain distinct for
context fitting and prediction.

Input the user submits during a turn enters a concurrent queue. While a model is
generating, it cancels that request without a marker; while Scala is running, it waits for
the call to return, and the remaining calls of that completion receive skipped results.
`Conversation.steer` then adds the correction as a user message, closing the open edge and
inserting an assistant bridge after tool results when needed, so the next model request
sees the correction before choosing another operation. When the user interrupts the turn
instead, queued text goes back to the prompt as a draft (`Agent.takeQueuedInput`,
`Tui.draft`), with text typed but not sent on a line after it, rather than starting another
turn.

When a permission prompt returns feedback, `ScalaToolRunner` sets `ToolResult.needsReplan`
from the recorded decision, even if the snippet caught the permission exception. `Agent`
then skips the remaining tool calls in that completion and supplies an error result for
each skipped call, preserving the provider's request/result pairing. The next completion
can issue revised calls normally. This scheduling flag is internal and is not serialized
by provider adapters. It does not roll back earlier effects or stop code that continues
inside the same snippet after catching the permission exception.

### Context fitting and compaction

`ContextManager` estimates tokens from text and replay payloads, then calibrates against
provider counts. It reserves output capacity and drops complete older exchanges at real user
boundaries, computing message sizes and prefix sums once. It never cuts between a tool
request and its results or drops part of the latest exchange, and `Msg.Continuation` is not
a boundary, so an automatic resume cannot remove the user request it continues. A cut
rewrites the first message, which ends every cached prompt prefix, so it goes down to three
quarters of the budget (`ContextManager.CutTarget`) and the next rounds fit without another
one. An unavoidable overflow produces a warning once per user turn. Changing models resets
calibration.

The estimator starts at approximately one token per four UTF-16 characters, plus message
framing. For a configured context window `W`, it reserves
`max(W / 8, configured maximum output tokens)`; `ContextManager.inputAllowance` is the
window less that reserve and serves fitting, compaction and the automatic compaction
threshold. Completed requests with at least 200 input tokens update the provider/estimate
ratio, clamped to `[0.25, 8.0]`. Estimates include only native payloads eligible for replay
to the selected model and avoid counting native and neutral assistant content twice. This
is an estimate, not provider tokenization.

`HostInteraction` retains immutable `TaskNotes` (goal, constraints, completed work and
remaining steps), limited to 16000 characters, which `/task` shows. The agent prompt asks
the model to maintain these alongside TODOs. `Conversation` separately retains the first
user request and up to eight recent requests, bounded to 8000 characters each. When history
is cut, `ContextManager` reserves room for a JSON representation of the task notes, bounded
recent instructions and TODO state, and inserts it with the cut notice. This leaves the
stable system prefix intact. Current user instructions and actual permissions take
precedence over working notes.

`Agent.compact` implements `/compact [focus]` (`/compact preserve debugging findings`) with
a tool-free request to the selected model through `ModelRequest`. `ContextCompaction`
serializes neutral transcript data and builds a user/assistant summary exchange, including
retained task context. It commits only complete, nonempty summaries smaller than the older
prefix they replace; the result is an `Agent.CompactOutcome` (compacted, nothing to
compact, summary not smaller) so `/compact` can say which. Pending notes, user request
tracking, task state, permissions and REPL definitions are unchanged; the usage is listed
under **context compaction** in `/cost`, and summaries are saved with the session like any
message. Before the summary request is sent, the transcript is estimated against the
model's input allowance; if it cannot fit, the error suggests a larger model or `/new`.
Ctrl-C cancels the request with history unchanged. A summary is lossy; task notes and files
keep what must survive it.

`autoCompact` runs at the top of every round of `Agent`'s turn loop, after queued input is
accepted and before `ContextManager.prepare` fits the request: before the first request of a
turn and between tool rounds, so a long tool loop can be summarized while it runs. It never
runs between a tool request and its results, which would make the history invalid, and
never after the final answer, where a `-p` run would pay for a summary it never uses. It
compares calibrated next-request usage with `contextWindow * autoCompactThreshold`, or with
the input allowance when that is smaller, since trimming keeps every request within the
allowance and a higher threshold would never be reached; without a context window it does
not run. The threshold defaults to `0.8`, accepts `[0, 1]`, uses zero to disable automatic
compaction, merges with later-layer precedence, and is shown and changed by `/config`. When
the exchange in progress is itself summarized (nothing fits the retention budget), a
`Msg.Continuation` (`AgentMessages.compactionContinuation`) closes the request so that the
model continues from the summary instead of being asked to complete an assistant message.

Both manual and automatic compaction use `ContextManager.splitForCompaction` to retain the
largest suffix of whole user exchanges within
`((inputAllowance / calibration) - fixedTokens) * compactKeepRatio` (where `inputAllowance`
is the context window minus the output reserve). The ratio defaults to `0.2`, accepts `[0, 1]`,
and follows normal layer precedence. Estimates include native payloads replayable by the current
model. Tool results and continuations cannot create cut boundaries. An oversized latest exchange
is summarized too; an unknown window or zero ratio retains no verbatim suffix. When all
history fits, no summary request is made. The replacement summary precedes the untouched
suffix, and (together with any mid-turn continuation message) must be smaller than the older
prefix.

An automatic attempt that fails or produces no smaller summary warns once, leaves the
request to ordinary trimming, and is not repeated until calibrated usage has grown by a tenth
of the window past the failed attempt (`compactRetryAt`, reset by any successful
compaction, a model switch and `/new`). Ctrl-C during the summary request interrupts the
turn like any other request, with history unchanged; queued input skips the attempt so the
next round can accept it first.

### Sessions

`SessionStore` writes versioned JSON snapshots with neutral messages, pending notes, task
state and TODOs. It excludes SDK replay payloads, REPL definitions and permission grants.
Files are limited to 8 MiB, created exclusively and owner-only on POSIX systems. `/save
[file]` writes a new file and never overwrites one; without a name it writes beside the
automatic saves, outside the project, where a transcript cannot be committed with the
repository. `/resume [file]` validates the file before clearing current state, checks
tool-call/result pairing, creates fresh permission and REPL state, and adds explicit notices
about lost definitions and grants. It retains the currently selected model and never
executes saved tool calls; restored state waits for a new user request before any model or
tool runs.

Interactive terminal sessions save after every turn and again when the session ends, by
`/quit`, its aliases, Ctrl-D or an error, so a closed terminal or a signal loses at most the
turn in progress. `SessionStore.autoSavePath` hashes the canonical working directory with
SHA-256 to select a checkpoint under `~/.atc/sessions/`. This works with read-only project
directories and keeps different working directories separate. Startup offers to resume that
checkpoint; bare `/resume` opens an interactive picker over saved sessions in
`~/.atc/sessions/` (with this directory's checkpoint first, or restores it directly when
menus are unavailable). Empty sessions leave it unchanged, so declining
the startup offer and immediately quitting does not erase previous work; `/new` deletes it,
so the next start does not offer the conversation the user discarded. Conversation
messages, pending notes from `/run`, task notes or TODOs make a session non-empty. Scripted
runs and redirected input neither save nor offer to resume.

`SessionStore.checkpoint` writes an exclusive temporary file with the usual size limit and
permissions, then replaces the previous save with an atomic move, or a replacement move where
the file system has none. Failed writes leave the previous checkpoint intact; temporary
files are removed. A save checks tool-call/result pairing as `/resume` does, so a history
that could not be resumed never replaces the previous checkpoint, and a turn that fails, by
a fatal error too, first answers its open tool calls. Concurrent instances in one directory
share the checkpoint, so the last successful save becomes the resume point. A missing or
invalid checkpoint never prevents
startup. No shutdown hook saves the session, so a forced termination loses the turn in
progress.

### Input prediction

After each interactive turn, `InputPredictor` sends recent conversation text to the agent
model on one daemon worker, and the main prompt shows the predicted next request as ghost
text that Tab or → accepts (`"predictInput": false` disables it). A generation counter
prevents stale publication; at most one job runs and one waits. The model returns
`[NO_PREDICTION]` when it has no useful suggestion; that marker and empty responses never
reach the prompt. Predictions are reduced to visible single-line text and reported
separately in usage. Answer and key fields show none, so Tab or → cannot insert a
prediction there, and the redraw a read leaves on screen has no ghost text, so a suggestion
never looks sent after Ctrl-D or Enter.

## The terminal

`Tui` implements `AgentUI` and owns the turn lifecycle, prose, the TODO panel, input and
the framing of pop-ups. It composes parts that live in their own files: `Screen` (writes
that track line boundaries, styles, width, live regions and the spinner; its monitor is the
TUI's lock), `Banner` (the start-up ATC tower emblem, title, aligned metadata rows and key
hints, stacking on narrow terminals), `StatusLine` (the footer and the window title), `TmuxWindow` (the name of the
tmux window, which follows the title), `ToolBlock` (one tool call's
block, its live output, its summary and the `/output` history), `ThinkingView` (the
reasoning window), `Dialogs` (what pop-ups show and read, through `ListMenu`), `KeyReader`
(the key thread during a turn), `PromptReader` (the JLine line reader and its bindings),
`PastedText` (the placeholders of long pastes) and `Alerts` (notifications and focus
tracking). `Format` holds the short number, duration and plural forms of status and summary
lines. `Glyphs` chooses Unicode or ASCII markers, menu
markers and control separators included: ASCII with `ATC_ASCII` or on a terminal that
reports no UTF encoding. `Ansi` removes terminal controls from external text before display.
Keep model-visible capture text unchanged; sanitize only at display boundaries. A `-p` run
uses a dumb UTF-8 terminal on standard error, and writes the model's own answer to standard
output (`Screen.writeAnswer`), without bullets or indentation, so a script can take the answer
alone. Notices, progress lines, tool blocks and the statistics go to standard error. The two
streams share one line position, so a terminal that shows both looks as before. With
`--output json`, `JsonReporter` instead writes newline-delimited JSON events (`start`,
`status`, `thinking`, `tool_start`, `file_changed`, `tool_end`, `delta`, `note`, `info`,
`warn`, `error`, and `result`) to standard output while suppressing terminal tool/print output.
A run that took its model itself, because neither `-m` nor a config named one, says which.

`Continuation` handles open brackets, strings and comments for `/run`. Shift-Enter and
backslash followed by Enter insert a newline. An empty line submits a code block; Ctrl-C
cancels block input. During a turn, a separate reader collects corrections and unsent
draft text (supporting Backspace, Ctrl-W to delete the last word, and Ctrl-U or lone Esc
to discard the draft) and handles escape sequences, stopping on timeout or EOF. Menu reads
pause that reader.

Slash-command menus follow a consistent navigation model through `Tui`. Single-selection
pickers (`/model`, `/effort`, `/perms revoke`) apply the chosen option and close.
Repeating menus (`/providers`, `/config`) use `menuLoop`, rebuilding rows after each edit
to reflect updated state and ending with a `Done` entry. Nested submenus use
`chooseOrBack`, ending with a `Back` entry; destructive confirmations inside commands use
the same submenu pattern with one action entry. Completing an action returns to the
enclosing looping menu, while choosing `Back` or canceling a nested step navigates up one
level. `Esc` always navigates up one level with matching footer hints (`Esc back`,
`Esc cancel` for agent questions, and `Esc deny` for permission prompts).

All menus are rendered by `ListMenu` inside a `LiveRegion` with raw-mode input;
`MenuState` encapsulates pure selection, filtering, and viewport state, while `MenuKey`
shares escape-sequence decoding with `KeyReader`. Dialog menus (permission requests,
questions, and confirmations) omit a title row because their prompt text stands directly
above, indenting rows and the final selection summary (`› Yes`) beneath the prompt.
Slash-command menus display a title and at most twelve visible rows (fewer on short
terminals) so the menu never overflows viewport height, scrolling around the cursor with
off-screen counts. Longer lists filter incrementally by whitespace-separated substrings.
Checkmarks are indexed by item identity so selections survive filter changes, and initially
checked items appear first. Menus open on the active value (or the last chosen item in
`menuLoop`) and print a one-line summary upon exit. Short non-filterable single-choice
menus (2 to 9 options) number their rows and accept `1` through `N` as direct selection
shortcuts. Menus handle focus reports and redraw on terminal resize. Bracketed paste is
enabled while reading so pasted newlines or digits cannot act as confirmations, and both
Enter and number shortcuts are ignored for 300 ms after opening (`ListMenu.EnterDelayNanos`,
restarted by premature confirmations or unsolicited typing in non-filterable menus) so
stray input typed as a permission dialog opens cannot accidentally approve an option.
Permission detail rows dim field labels, keep `reason:` values unstyled, tint target paths
or commands yellow, and bold-highlight `note:` warnings. Project
trust dialogs default to running without untrusted grants and display each classified
model's resolved `provider/alias` and model ID. If a permission request has more detail
rows than fit on screen (which would scroll initial patterns out of view), the dialog
warns explicitly and opens with `Deny` preselected. After any dialog closes, the turn key
reader exits paste mode in case the dialog consumed the closing paste sequence.

While the main prompt holds a single word starting with `/`, `PromptReader` lists the
matching `Commands.commandTable` rows (built-in commands, their aliases when matched via an
alias as `usage (/alias)`, and discovered skills) in JLine's `post` area under the buffer,
with an exact name or alias preselected. Tab goes through the list as a shell's menu completion does: the first Tab
fills in the selected name and each further one the next, around the list, and Shift-Tab goes
back. The list stays the one for the text typed before the first Tab until another edit, and
the names get no space, which would read as a choice made; typing one makes it. A first Tab
on a name already typed in full moves on at once, so the key always changes the line. The
only match is filled in with a space when the command takes arguments, and Tab then completes
those, which JLine's menu goes through in the same way. ↑/↓ move the selection, and fill it in
too once Tab has started; Enter replaces the word with the selected name before accepting. A
line that ↑/↓ recalled from history is not listed until it is edited, so the arrows keep
browsing history. Answers, block input and dumb terminals get no list. Enter runs the selection, so
no alias may be a prefix of another command's name. A line is a command when its first word
starts with `/` and holds no other `/`: a mistyped name is reported as an unknown command,
and a line that starts with an absolute path goes to the agent.

A bracketed paste exceeding three lines or 800 characters (`PastedText.isLong`) would
crowd the prompt and scroll the conversation out of view, so main prompts and answer
fields display a numbered placeholder such as `[Pasted text #1: 120 lines]`.
`PromptReader` substitutes the placeholder in the JLine buffer and expands it back on
submission: the returned text and prompt history store the full content (since only the
active read tracks placeholder mappings), while the rendered line on screen retains the
placeholder. Placeholders use a distinct style and behave as ordinary buffer text for
movement, kill, and yank; Backspace immediately after a placeholder removes it as a unit,
whereas an edited placeholder is sent literally. `/run` evaluates continuation rules
against the expanded text rather than the placeholder. Code blocks and masked secret
prompts display pasted text directly. `PastedTextSuite` tests placeholder handling and
`PromptReaderSuite` tests prompt integration.

`PastedImages` uses the same inline chip model (`[Image #1: shot.png 1280x720]`) for terminal
image input: `Ctrl-V` (and `Alt-V`) reads clipboard images via `Clipboard` (`osascript` on
macOS, `wl-paste`/`xclip` on Linux, and `powershell.exe -STA` on Windows, avoiding AWT
initialization and macOS Dock icons), and bracketed paste in `PromptReader.beginPaste`
auto-detects dragged or pasted local image paths (`Images.parsePastedPaths`, skipped inside
slash commands). Backspace removes an image chip atomically and drops its attachment.
`/image` (alias `/attach`, implemented by `ImageCommands`) manages staged images for the next
turn, and `-i`/`--image` attaches images from the CLI; all local file entry points guard paths
marked `classified` by policy before reading.

During a turn, Enter submits a steering message while unsent text previews in the status
line. Bracketed pastes preserve newlines without submitting individual lines, and the
footer refreshes when the paste finishes or pauses rather than on every byte. The footer
uses JLine `Status` to reserve a terminal row for the active operation, elapsed time,
mode, model, and directory; spinner output and footer updates share the TUI lock. The
footer row is reserved before the first content line so adding it never scrolls the banner
away. Its activity indicator replaces a standalone spinner whenever the terminal exposes
the scroll-region and cursor capabilities listed in `StatusLine.FooterCapabilities` (JLine
silently skips status rendering otherwise). When idle, the footer shows the mode (green `read-only`, cyan `local`, yellow `full`),
model (cyan), and directory (dim) on the left and right-aligns current context usage at the
right edge (tinted green below 70%, yellow from 70%, and bold red from 90% when a context
window is known, dim when only an estimate is available, and kept on the right during active
turns, truncating the left side first on narrow terminals); menus and answer prompts replace
it with active key hints, and unsent mid-turn drafts show `Enter send · Esc clear`. Live
spawned process and monitor counts (`· 2 processes · 1 monitor`, magenta) and a dim
`expanded` badge when Ctrl-O is active append to the left side, including during active turns.
`StatusLine.draw` parses ANSI SGR attributes via `AttributedString.fromAnsi` after
sanitizing all untrusted text segments individually.

The host pushes count updates through `HostOutput.backgroundChanged` whenever a process
starts, exits, or is killed and whenever a monitor starts or ends, rather than letting the
footer query host state directly. Because `spawn` reports startup while holding the
process-registry lock, querying the registry under the screen lock would risk lock-order
deadlock; the host therefore dispatches count updates after releasing its locks. When a
process or monitor terminates while the prompt is active, JLine owns footer redrawing, so
`Tui.backgroundChanged` updates the footer inside a reader widget (`PromptReader.whileReading`,
invoked via `callWidget`), acquiring the reader lock before the screen lock just like key
widgets do.

Every footer update flows through `StatusLine.draw`, which flushes the terminal writer
after JLine's `Status.update`: JLine leaves the closing synchronized-output sequence
(`ESC[?2026l`) buffered, and terminals honoring DEC mode 2026 freeze rendering until it is
flushed (`StatusLineSuite` verifies the closer is emitted). Before clearing the screen
(`/new`, Ctrl-L), `Screen.beforeClear` resets the footer's scroll region and clears its
row so terminals such as VS Code move the entire viewport into scrollback rather than only
rows inside the scroll region.

Resize signals update the footer even while a menu has paused the turn's key reader.
`Screen` measures the terminal once per resize, since the views ask for the width for every
line, and the footer is resized to that measurement. JLine's line reader takes the resize
signal while it reads, so `Tui` measures again when a prompt or pop-up returns and redraws
what depends on the size if it changed. A live region redraws in place at the new width.
Terminals that reflow on a narrower width (most do, VS Code's included) rewrap the region's
old rows, so a shrink can leave some of them above the redrawn region.

Streaming text is flushed at the end of each incoming update. Nested rendering helpers share
that flush instead of flushing every gutter and style fragment. Live regions compare their
rows with the previous view and repaint from the first row that changed. `LiveRegion.redraw`
cuts every row to one terminal row, measured from column 0 with its gutter and tab stops,
with newlines shown as spaces, since a row that wrapped would take two terminal rows and
shift every later redraw. `Screen.fit` stops scanning once the row is full, so a very long
output line costs no more than a short one. Live regions erase lines, never to the end of
the screen, so updating one cannot erase the footer. Footer work runs on state changes and
the input loop's clock; writing text does not redraw the footer. `ScreenSuite` checks preview
growth, replacement, shrinkage and clearing while preserving a footer outside the owned
rows. Process events wait while a pop-up is open, and during a turn until a tool block
opens, where they join its output, or the turn ends, since written into streaming prose
they would land mid-line. Between turns they use `LineReader.printAbove` while the prompt
reads, so they do not overwrite the user's input.

`Notifier` sends the `notifications` alert when a turn ends, a permission request or
question opens, or the tool budget runs out. `Alerts` holds it for `QuestionDelayMillis`, or
`TurnDelayMillis` for a finished turn, and drops it when the user types, answers, presses
Ctrl-C or focuses the terminal; nothing is sent while the terminal is known to be focused.
Focus reports (`ESC[?1004h`) are on only while a raw-mode reader runs (the prompt's line
reader or `KeyReader`), because in line mode the terminal driver would echo them as `^[[I`.
Focus counts only once the terminal has sent a report, since JLine assumes support for every
`xterm*` type and such a terminal may send none. There are no alerts for `-p` runs or dumb
terminals. Under the title `atc · <directory>`, a turn's alert shows the start of its last
prose block, or the outcome with the error or duration when the turn did not finish
normally (`Alerts.turnText`); permission and question alerts show the request or the
question. Terminal alerts are OSC 9, 99 (kitty) or 777 sequences, chosen from `TERM`,
`TERM_PROGRAM` and `KITTY_WINDOW_ID`, wrapped for tmux passthrough and written as style text
so they leave the line tracking alone. System alerts start `osascript`, a Base64-encoded PowerShell toast
script or `notify-send` on a daemon thread, passing the text as arguments (after `--` for
`notify-send`, so a body starting with `-` is not an option) or quoted script data, and ring
the bell if the command cannot start. Alert text is sanitized, put on one line and capped at
200 characters.

`StatusLine.refreshTitle` sets the window title (OSC 0) from `busy` and the pop-up depth
whenever the status refreshes, on one line, writing only changes. The previous title is
pushed onto xterm's title stack (`CSI 22;0t`) before the first title change and popped
(`CSI 23;0t`) by `close` only when it was pushed; terminals without the stack keep ATC's
title until the shell sets its own. The title is
`atc · <directory>`, or the name that `/title <name>` or the agent's `setTitle` gave the tab
for the session, whichever came last (an empty name gives the directory's back).
`setTitle` needs the full `UserIO^`, so no classified data reaches the title, which a
command can read back from tmux. `"terminalTitle": false` leaves the title alone; it is not
set before the config is read.

Inside tmux (`TMUX` and `TMUX_PANE`) the title only becomes the pane's title, and what tmux
shows as a window's tab is its name, which `automatic-rename` takes from the pane's command:
`java`. `TmuxWindow` therefore names the window with every title (`tmux rename-window`),
provided `#{automatic-rename}` is on, so a window the user named keeps its name. Naming a
window turns `automatic-rename` off for it; `close`, and a shutdown hook for an exit by
signal, hand the naming back by unsetting the window's option, or setting it on when the
window had one of its own. The escape sequence for a window name (`ESC k`) is not used: tmux
ignores it unless `allow-rename` is on, which it is not by default. The commands run on one
daemon thread, with two seconds each, so the screen's lock never waits for tmux.

The refresh of the title also sends the program status (OSC 7501, the Program Status
Protocol) when it changes: `idle` at start, `working` with the footer's operation during a
turn, `blocked` with `permission`, `question` or `auth` while a pop-up waits during one,
then `done` or `error` with the turn's alert text, or `idle` after an interruption, until
the next turn. `close` clears it. ATC
sends it without querying for support, since terminals ignore an OSC they do not know, and
does not wrap it for tmux, where the status would belong to the pane rather than the window.

`TextLayout` wraps complete lines by terminal cell width, preserving ANSI styles and whole
Unicode code points. It scans long lines once, with word boundaries preferred over hard
breaks. Rows written after a gutter or indent pass its width as `origin` to `TextLayout.wrap`
and `Screen.breakLines`, since the terminal counts tab stops from column 0, not from the
gutter. Help and banner fields retain aligned continuation lines; when their value column
would be too narrow, values move below labels. Tool code, diagnostics, permission details
and TODOs use the same wrapping rules.

`MarkdownStream` incrementally renders supported Markdown (tiered `#`/`##`/`###` headings,
lists, quotes, rules, fenced code blocks with dim language labels on tagged fences, tables,
and inline `**bold**`, `*italic*`, `~~strikethrough~~`, `` `code` ``, and `[label](url)`
links) and buffers tables until column widths are known. It wraps paragraph, heading, list and quote text at word boundaries to the
width, a list item or quote continuing under its text, since the terminal's own wrapping
would continue a long line at column 0, outside the prose gutter, and break inside words.
The word being written, and the spaces before it, are held until the word ends, since only
then is it known whether it fits; without a column limit (tests) text passes through at
once. Markdown tables retain their natural columns when they fit. Wider tables cap column
widths and wrap individual cells. A table with three or more columns switches to labeled
records when wrapping would leave fewer than 24 cells per column on average; tables whose
minimum column widths cannot fit use the same fallback, so long identifiers and sentences
do not become narrow strips.

`Highlight` uses the compiler's Scala scanner. A fenced Scala line is highlighted with
preceding lines as context: the last eight lines, or up to 200 lines back while
`Continuation.unclosed` reports an open block comment or triple-quoted string, because the
compiler's syntax colors reset after the last highlighted character and do not indicate
unclosed delimiters.

In compact view (the terminal default), an active tool block renders in a single
`LiveRegion`: the header, up to eight lines of code, and the last ten lines of output,
trimmed further so the region always fits on screen and redraws cleanly in place. When the
call finishes, the region collapses into a summary showing the title, first line of code,
changed files (with bounded colored inline diff previews for text edits up to
`ToolBlock.CompactDiffRows`, and consecutive preview-less identical changes coalesced into
one counted row), and verdict (either output size or the first failure line from
`ToolBlock.firstProblem`, simplifying compiler headers and `java.lang` exception names).
Opening
a dialog or writing external output freezes the region and continues the block below.
Output produced by `parallel` tasks while a dialog is open buffers up to one million
characters and flushes when the dialog closes. Ctrl-O clears the live region and prints
the active block in full; at a prompt, `PromptReader` binds Ctrl-O (overriding JLine's
accept-and-hold default) to toggle the view mode for subsequent blocks. Shift-Tab binds
mode cycling only at the main prompt so answer and secret fields never receive `/mode` as
input. Expanded view and plain terminals render every block completely, including the
result panel and full colored file diffs; expanded view wraps long output lines inside the
gutter via `Screen.breakLines`, maintaining column state and active SGR styles across chunks. Result
lines wrap inside the gutter as well, truncating compiler header divider rules to fit.

The TODO panel updates once per tool call. A new list renders in full; when only item
statuses change, the header shows progress (`· 3 of 7 done`) and only modified items are
printed so incremental status updates stay compact. `/todos` always prints the full list.

`ToolHistory` retains up to 200 results (matching the default per-turn `maxToolCalls`)
within an 8-million-character memory budget. Each entry caps output at two million
characters alongside bounded code, texts, and file previews; live command output has a
separate one-million-character cap. Live views accumulate text in `TailBuffer`, which
grows to 1.5x its cap before compacting so small appends stay amortized O(1). `/output`
lists retained runs in columns, and `/output <n|last> [line]` replays an entry in expanded
layout without re-executing code: code, texts, output or error, command output, diff-colored
file previews, and verdict. Lines are numbered continuously and paginated 200 lines at a
time, with truncated pages printing the command for the next page. Terminal-only
classified output never enters history, and `/new` and `/resume` clear it. Retained
records are for interactive inspection only and are omitted from saved sessions.

`PromptReader.readAnswer` consumes JLine's preserved input-cancellation interrupt so the
next menu can read normally. A plain yes/no confirmation (`Tui.confirm`) takes only `y` or
`yes`. Question menus always include a custom-answer option. Questions wrap with their
continuation lines under the question text, like permission details. For multiple
selections, chosen answers retain their display order and custom text is appended. User
input is returned to the host's `ask` call; only its terminal display is sanitized.

The prompt history is owner-only on POSIX systems and rejects final symlinks. The main
prompt and `/run` blocks add to it; answers and secrets typed into pop-ups stay out.

## Testing and conventions

Tests use munit under `app/test/src/atc`, organized into subpackages mirroring `app/src/atc`.
Extend the suite responsible for the behavior:

- `sandbox/`: `CapabilitySuite`, `ModeSuite`, `SandboxSuite`, `SandboxPolicySuite`,
  `ReplSessionSuite`, `ReplInterruptionSuite`: compiler boundaries, capability requirements,
  the class loader, the compiler-plugin stdlib allowlist and `try/catch` safety rules, and
  REPL state and interruption recovery.
- `perms/`: `PolicySuite`, `PermissionSuite`, `GitIgnoreSuite`: permission rules, exec and
  network enforcement, and ignored paths.
- `host/`: `HostSuite`, `HostEditingSuite`, `ClassifiedSuite`, `MonitorSuite`, `ProcessesSuite`:
  host effects, literal replacements, bounded reads and searches, classified values, background
  monitors, and process output.
- `platform/`: `PlatformProcessSuite`, `OwnerOnlyFilesSuite`: platform-specific process behavior
  and owner-only file writes.
- `config/`: `ConfigSuite`, `LayerSuite`, `ProviderEditsSuite`, `ProjectConventionsSuite`:
  configuration files, layers and project trust, key bindings, `/providers` edits, and
  auto-loaded conventions.
- `llm/`: `ModelSuite`, `ModelRequestSuite`, `ProviderRequestSuite`, `ProviderCancellationSuite`,
  `ChatGPTSuite`, `ClaudeCodeSuite`, `AntigravitySuite`, `LlmJsonSuite`, `ImagesSuite`: the model catalog,
  provider requests and cancellation, SDK JSON conversion, image processing, and each provider's adapter.
- `agent/`: `AgentCoreLoopSuite`, `AgentLoopSuite`, `AgentSuite`, `CompletionPolicySuite`,
  `ContextManagerSuite`, `AgentMessagesSuite`, `ToolOutputSuite`, `PromptsSuite`,
  `InputPredictorSuite`, `SessionStoreSuite`: loop decisions, transcript repair, context fitting
  and compaction, tool results, the system prompt, input prediction, and saved conversations.
- `commands/` and `skills/`: `SlashCommandSuite`, `ConfigCommandsSuite`, `SkillsSuite`: slash
  commands, `/config` settings, and skills.
- `ui/`: one suite per terminal component (`TuiSuite`, `BannerSuite`, `ScreenSuite`,
  `StatusLineSuite`, `TmuxWindowSuite`, `PromptReaderSuite`, `KeyReaderSuite`, `DialogsSuite`,
  `ListMenuSuite`, `ToolBlockSuite`, `ToolHistorySuite`, `RenderSuite`, `TextLayoutSuite`,
  `PastedTextSuite`, `AlertsSuite`, `NotifierSuite`).
- Top-level `atc`: `MainSuite`, `FirstRunSuite`, `JsonReporterSuite`, `ApiReferenceSuite`,
  `JsonSuite`, `TextFilesSuite`, `DebugSuite`: command-line parsing, first-run setup,
  `--output json` JSONL reporting, the bundled API reference, the agent-facing JSON type,
  text-file decoding, and error reporting.

`TestEnv` supplies a temporary root with a scripted permission prompter (`ScriptedPrompter`),
recording host ports and the host's capabilities as givens; `TestEnv.tempDir` creates the
temporary directories that the test JVM deletes when it exits. `agent.AgentFixtures` holds
`ScriptedModel`, `RecordingUI` and `completion`, `llm.LocalServer` stands in for a provider over
local HTTP, and `ui.TestTerminal` builds the terminals of the ui suites. `ReplAssertions` checks
snippets. Prefer `ProcessFixture` over host shell commands for portable process tests; reserve
native commands for `platform.PlatformProcessSuite`.
`tests/atc_test.sh` uses temporary files and stubbed downloads/Java to test the Unix wrapper
and checkout environment loading; `tests/atc_test.ps1` does the same for the Windows wrapper
without touching the registry.

All Scala modules use explicit null checks where configured; Java APIs may require `.nn`.
Use `inline` only for small predicates, conversions and wrappers whose expansion removes a
closure, such as `Debug.log`'s message, and keep larger methods and capability boundaries
ordinary, since an `inline` parameter is evaluated at each use (see the
[Scala 3 inline guide](https://docs.scala-lang.org/scala3/guides/macros/inline.html)).
Use `Platform` and `PlatformPath` for OS decisions and `ScalaSource` for generated Scala
literals. Keep model/provider escaping, shell quoting and terminal sanitization separate.
Scalafmt uses a 120-column configuration that preserves existing layout. `lib/src/atc/lib/*.scala`
files are excluded because the formatter cannot parse their capture-checking syntax; format
them by hand. Preserve tests for capability contracts when editing them.

## Wrappers, releases and CI

The Unix `atc` wrapper installs to `~/.local/bin` and keeps the JARs and the startup cache
in `~/.atc/jars`; `ATC_INSTALL_DIR` and `ATC_CACHE_DIR` override those locations. Release
downloads require SHA-256 digests for both JARs. Metadata uses jq when available and a
field-order-dependent fallback otherwise. A cache marker records `release-id|tag`; verified
updates replace it with the downloaded artifacts. While the JARs are moved into place the
marker reads `incomplete`, which a launch refuses, so an interrupted update cannot start a new
application JAR with an old library JAR; a cache without a marker still launches. `atc setup`
appends a marked snippet that puts the install directory on `PATH` to each existing rc file
of the user's shell (`.zshrc`
and `.zprofile` for zsh, `.bashrc`, `.bash_profile` and `.profile` for bash, `.profile`
otherwise), creates the first of them when none exists, skips a file that already has the
snippet or names the directory, and warns about a file it cannot write; for fish, which
reads none of these files, it prints the `fish_add_path` command. Uninstall validates the
cache root and removes only ATC-owned artifacts, the snippet from all five files and the
`self-check` stamp, keeping configuration and unrelated files. A directory-name prefix
alone does not prove ownership, so `dev.notes` and `download.notes` stay, in a custom cache
location too. Temporary download and development directories are cleaned by the operation
that creates them.

Interactive starts look for updates before Java launches. The check needs terminal stdin
and stderr and is skipped for `ATC_CHECK_UPDATES=0`, `-p`, help, version and initialization
flags. The release offer needs a recognized release marker (unknown and development markers
are left to `atc update`). GitHub metadata uses a two-second connection timeout and a
five-second total timeout, and lookup failures are ignored. Stable `vMAJOR.MINOR.PATCH`
tags are compared numerically, and a release without both JAR assets is not offered. The
prompt defaults to No, and approval installs the release that was shown without another
lookup. Download and checksum errors stop that upgrade before Java starts; declining or a
failed metadata check starts the current installation. The updater checks critical
failures explicitly because Bash conditional callers can disable `errexit`.

The same check then offers a newer wrapper, at most once a day (the `self-check` stamp is
touched before the check, so a failed download or a declined offer also waits a day) and
only when the running script is the installed one at `INSTALL_PATH` and neither is a
symlink, so a checkout's copy, also one `INSTALL_PATH` links to, is never overwritten. It
stages GitHub's `atc` with the download and `bash -n` check of `atc self update`, compares it
with `cmp`, and on `y` moves it into place; bash keeps
reading the running script from its old inode, so the new wrapper takes effect at the next
start. A download that fails skips the offer instead of ending the launch, and an
interrupted download or prompt removes the staged file. `atc dev <checkout>` copies an
existing local distribution and records `dev|<checkout>`; it does not build, and
`atc update` replaces it with a release.

`atc setup` and `atc update` (also the first run's download and an accepted startup offer)
show their progress on the tower of the start-up banner (`Banner.tower`), one part per stage
lit bottom up: the base for setup's checks (Java, the wrapper, `PATH`) or, for an update,
the installed release; the shaft for the download, filled in eighths of a row from the bytes
on disk against the assets' `size` fields; the cab for the checksums; the beacon once the
release is installed. A part waiting its turn is drawn with the thin twin of its glyphs, so
lit and unlit differ without colour (`NO_COLOR` keeps bold and dim), and a successful run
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
(`Start-Atc`) with the JVM options of the Unix wrapper. The marker is removed before the
verified files are moved into place and written after, and a run without a complete install
downloads the latest release first. Windows does not replace a JAR that a running ATC holds
open, so an update checks that the files can be opened exclusively before downloading, and
the startup offer is skipped while they cannot. The startup check has the Unix conditions.
There is no `dev` command, startup cache or daily wrapper check; `atc self update` replaces
the wrapper after parsing the download. Java runs in the JAR directory, and `Start-Atc`
passes the application arguments and the launch directory through private `ATC_INTERNAL_*`
environment variables, which keep the Unicode and quotes a Windows command line can lose.
`atc.ps1` draws the same tower, frame for frame (change both renderers together). Its
renderer, the `*-Tw*` functions, runs in a runspace of its own and reads a synchronized
hashtable that the steps update; `Save-Url` streams each download and counts its bytes there,
waiting on asynchronous reads in short slices so Ctrl+C still works on a stalled network.
Box drawing needs a UTF-8 console output encoding (`chcp 65001`); other code pages get the
ASCII tower, and a console without VT support (`$Host.UI.SupportsVirtualTerminal`) gets the
plain lines. Setup continues without a usable Java, as before, and keeps the Java segment
red.

CI builds distributions and runs application tests plus the VS Code extension typecheck, unit
tests, and live `atc.jar --ide` integration tests on Linux, macOS and Windows. Linux also checks
Scala formatting, verifies that `vscode/package.json` matches `Versions.atc`, and packages a
`.vsix` artifact (`atc-vscode-vsix`) for non-release builds; Unix jobs run the Bash wrapper tests,
and the Windows job runs the PowerShell wrapper tests under Windows PowerShell and PowerShell 7.
Published release tags must match `Versions.atc` and `vscode/package.json` (with an optional `v`
prefix). After the platform jobs succeed, `build-release-jars` and `build-release-vsix` build the
two JARs and the `.vsix` package in separate cache-free jobs with read-only access. `publish-release`,
the only job with `contents: write`, uploads all three assets to the GitHub release without running
project code. Once `publish-release` succeeds, `publish-vscode-marketplace` (scoped to the
`vscode-marketplace` GitHub environment with `id-token: write` only, and running no project code)
publishes the exact packaged `.vsix` to the Visual Studio Marketplace via OIDC Trusted Publishing
(`vsce publish --oidc --skip-duplicate --packagePath ...`, adding `--pre-release` for pre-releases).
The workflow also supports manual `workflow_dispatch` with a release `tag` (and optional
`pre_release` flag) to build the tagged `.vsix` and publish it to the Marketplace without re-running
the full release pipeline. A release is public before its JARs are attached; both wrappers then say
to try again.

## IDE protocol and VS Code extension

`atc --ide` runs `atc.ide.IdeServer` over UTF-8 newline-delimited JSON (`JSONL`) on stdin/stdout
so editor extensions can drive a persistent REPL session without scraping terminal escape codes.
`Main.runIde` captures the original `System.in` and `System.out` streams and redirects
`System.out` to `System.err` before starting the server, ensuring REPL output-capture swaps or
stray library prints never corrupt stdout JSONL framing.

A dedicated reader thread decodes client commands continuously: prompt responses
(`permission_response`, `ask_response`, `skill_response`, `continue_response`, `trust_response`),
`cancel`, and mid-turn `steer` messages resolve immediately without waiting on the active turn,
while turn and command actions run sequentially on the server loop thread. Closing stdin
cancels pending prompts, interrupts any active turn, kills child processes and monitors, and
exits cleanly.

All security boundaries match the terminal UI: untrusted project configs emit `trust_request`
before `ready` and fail closed unless explicitly trusted (or `--approve-all`); permission prompts
escape every model-supplied value through `PermissionRequest.visible`, pause the REPL timeout
clock, and serialize concurrent `parallel` prompts; skill creation never accepts session-wide
grants; and `tool_print` tags `Classified` output separately from model-visible `Classified(***)`.

The TypeScript VS Code extension lives in `vscode/`:

```bash
cd vscode
npm install
npm run typecheck
npm run build
npm test            # unit tests + live integration against out/dist.dest/atc.jar --ide
npm run package     # builds a local .vsix package
```
