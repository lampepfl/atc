# Capabilities, sandbox and permission model

Back to [Development guide](development.md).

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
- `// @section <title>` starts a section and sets default `@modes` for entries in it; empty sections are omitted automatically.
- `// @api <Name>` or `// @api <Owner.member>` defines a top-level symbol or attaches a member to its enclosing `@api <Owner>`. Unannotated code (`Cap`, `@assumeSafe`, companion objects, method bodies, imports, `Runtime`, `JsonCodec`) is never shown.
- `// @modes <m1>, <m2>, ...` restricts sections, types, tools, or individual members (such as `FileEntry`'s `update def` methods) to `readonly`, `local`, or `full`. Both the system prompt and `/interface` filter by the active mode.
- `// @short ...` and `// @full ...` supply concise and complete documentation. The setting `apiReference` chooses `compact` (the default, showing `@short` and marking entries that also define `@full` with `…`) or `full` (showing `@full`, falling back to `@short`).
- `// @code <line>` or `// @show` ... `// @end` controls displayed code. Overloaded capability-taking methods use `@code` to present a single signature with default parameter values while keeping separate overloads in real Scala code for capture-checking soundness.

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
`FileSystem^` or `Memory^`, and both implementations validate the caller's scope as well as
the handle's own scope. Remove both workarounds once the compiler charges these uses directly.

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
generation (caching verified symbols/types per compilation unit and installing curated
`@assumeSafe` annotations once):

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
compiler internals (`scala.quoted.runtime.impl.*`, `scala.tools.*`, `scala.runtime.coverage.*`).
All other classes resolve through the JDK platform class loader. Class resources are hidden
so REPL instrumentation cannot redefine shared API classes.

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
`/mode`, `/new`) terminates active processes and monitors, cooperatively cancels any
in-flight warming session (preventing competing warmups during rapid mode switches), and
begins warming a replacement.

`ReplSession` retains definitions until reset, session change, or mode switch, and implements
`AutoCloseable`. Safe mode is imported after the trusted preamble (when enabled), and
`SandboxPlugin` is activated right after the preamble finishes so agent code is checked
while the preamble can wire `atc.lib.Runtime`. Preamble setup checks compiler reporter errors
and `driver.evaluationThrew` directly rather than scanning output substrings. Non-local
`return` warnings are escalated to errors in the REPL, and the sandbox plugin rejects
`@nowarn` so agent code cannot suppress them. Diagnostics and runtime output return as
`ExecutionResult`, with uncaught exceptions recorded by `CappedRendering` marking evaluation
failure.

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
echoes have a separate 2000-character cap. Agent `print`/`println` calls are recorded via
`ReplSession.recordAgentPrint` into the chronological model-visible capture (`ExecutionResult.output`)
while staying separate from compiler diagnostics, value echoes, and uncaught exception traces
(`ExecutionResult.replOutput`), so result panels in both clients render
`replOutput` directly without string subtraction, and the terminal's `ToolResult.firstProblem`
summarizes the first failure diagnostic. Host and runtime stack frames are stripped only from uncaught REPL
exception traces (`CappedRendering.renderError`); printed text (which may contain command stack
traces) reaches the model verbatim.

`/reset` and `/mode` reset the REPL and kill its spawned processes and monitors, with
`/mode` binding the newly selected capabilities. `/new` additionally clears conversation
history, queued notes, usage counters, task notes, TODOs, retained tool output, session
grants, and terminal scrollback. REPL restarts queue a notice for the next turn. `/run`
queues both user code and its output because definitions share state with the agent. Closed
sessions reject further evaluations. Input predictions are invalidated on state changes and
before shutdown.

## The permission model

`Policy` combines configured file and memory rules, command/environment/host rules, session
grants, and temporary permission scopes. File and memory hierarchies share the same rule-resolution
algebra: for a canonical target, matching granting rules supply access and every matching rule
imposes an access ceiling. The strictest ceiling wins; unmatched targets have no access.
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

The identical algebra governs memory keys (`project/...` and `global/...`) against `MemoryRule`
entries (`Policy.effectiveMemory`). A missing rule access field imposes no access ceiling;
it may independently set classification or locking. For example, a project-wide write rule
plus a read rule on `src` yields read access in `src`. An additional classification rule on
`src/private` changes how content may be observed without changing that read level. A
temporary write grant may raise the read level only when no matching rule locks it.

`matchingRules` caches immutable rule matches (including inherited ancestor matches) in a
bounded cache without holding a global lock across reads. It does not cache temporary grants
or mode-dependent decisions, so opening or closing a scope cannot leave stale effective
permissions. The scope must be resolved even for locked paths; otherwise a closed capability
could remain usable under a locked read rule.

### Scope lifecycle

A `request*` call opens a child scope, and its capability carries that scope's ID. Closing
the block closes the scope and kills processes owned by it. A nested scope is valid only
while all its ancestors remain open. If an outer block ends first, cleanup includes the
nested processes. `runningProcesses` filters by scope visibility.

At runtime, a request resolves its parent scope, checks mode and deny restrictions, and
asks only for permissions not already held. The child scope holds only what the prompt
asked for, and nothing when no prompt was needed, because what is held is not always covered
by a grant of the same text: a file grant would also raise every stricter unlocked rule below
its path, and `./run.sh` is held under `*.sh` but as a pattern would also allow arguments.
`AllowOnce` applies to the child scope; `AllowSession` also records the grant on
`ScopeId.Base`. `AllowAlways` does the same and persists the grant to the project config:
`SessionCore` / `ProjectRules.plan` finds a writable target, and `ProjectRules.save` writes
it after the user chooses it (downgrading to `AllowSession` if saving fails so the model is
never told a failed write persisted). Commands and hosts join the config's lists; a file grant
becomes a `./`-anchored rule, offered only inside the project root, outside `.atc`, for a
path without glob, control, or trailing-whitespace characters, and when no configured rule
caps the path below the request (`FileRequest.ceiling`), since the saved rule would grant
nothing. The config is created in the working directory when no enclosing project config
(distinct from `~/.atc`) exists; nothing is offered in the home directory or inside `~/.atc`,
and symlinked or foreign-owned `.atc` paths are refused. `ObjectText.withAppended` appends
entries while preserving hand-formatted list layout, and `ProjectRules.save` validates the
edited config in memory before writing and rolls back on failure. A trusted project stays
trusted with the exact validated addition; an untrusted project stays untrusted, so saved
commands and hosts take effect in later sessions only after the user trusts the project.
Denial throws before a child scope is opened. The callback runs through `Host.inScope`,
whose `finally` block terminates scoped processes and closes the scope. The compiler's
lifetime checks and the host's scope IDs therefore enforce complementary parts of the same
request contract.

Permission requests display numbered command or host rows, and a `note` row when a command
pattern holds `*`, which allows any arguments and so, for an interpreter, any code, and
another when one sets a variable (`NAME=value command`), which can change what the command
runs. The policy sorts and deduplicates requested patterns so the displayed order agrees
with decision notes. `Policy.sessionGrants` provides the current grant list (covering files,
memory namespaces, commands, and hosts); `/perms revoke` selects from it and `Policy.revoke`
removes the selected grant from future checks. Configuration rules and open-scope semantics
remain separate. Revoking a command grant does not terminate an existing process; `/kill`
does that. The agent receives a queued notice after a user revokes a grant.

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

Network patterns (`hosts` / `denyHosts`, parsed by `NetworkPattern`) support both bare host globs
and component-matched URL prefixes (`scheme`, normalized `host`, `port`, and segment-bounded
`path`). Hostnames are case-insensitive and normalize numeric IP literals (including octal and
hexadecimal IPv4 forms and IPv6 zone identifiers); DNS resolution is never performed, so a
`denyHosts` entry for an IP address does not cover hostnames resolving to that address. For
path-scoped allow rules, requests fail closed on unnormalized or ambiguous paths (`.` / `..`
segments including `%2e`, double slashes `//`, backslashes `\`, encoded slashes `%2f`, encoded
backslashes `%5c`, control characters, or malformed percent escapes), while `denyHosts`
aggressively resolves traversal and collapses slashes and case so deny rules cannot be evaded.
Deny rules are enforced at every use, even if a matching pattern was previously granted, and
`requestNetwork` rejects any requested pattern that overlaps a `denyHosts` entry before prompting.
In both the terminal and VS Code permission prompts, users can edit or narrow requested hosts to
URL prefixes before choosing **Allow once**, **Allow for this session**, or **Always allow**;
edited patterns are re-validated against `NetworkPattern` and `denyHosts` on the server before
persisting or opening the scope.
Each permission decision is included in tool output so the model knows whether access was
granted once, granted for the session, saved to the project config, or denied.

### Request blocks from the agent's side

`requestFiles` and `requestMemory` work in every mode: the capability lent to the block is
exactly as capable as the one the caller already holds, so read-only callbacks remain
read-only, and command execution, which needs `FileSystem^`, still compiles only in local
and full mode. `requestExec` widens only `Exec^`; a command that also needs a file permission
that is not configured needs a nested `requestFiles` block. The result of a request tells the
agent what the user decided, so "once" needs another request next time while "for the session"
and "always in this project" do not. In the popup, **Tell the agent what to change** sends
the typed text back instead of a grant: the original request receives nothing and the
remaining tool calls of that batch are skipped. Empty or cancelled feedback returns to the
menu. Without a menu-capable terminal the prompt accepts exact `y`/`yes`, `s`/`session`,
`a`/`always` (only when saving is offered), and `n`/`no` denials, and any other non-empty
answer is `Decision.Revise`, so "yes, except the deployment command" is feedback, not
approval; EOF and an empty answer deny. A `-p` run never prompts: a request fails unless
`--approve-all` approves it for the session.
