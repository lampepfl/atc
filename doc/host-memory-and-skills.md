# Host operations, memory and skills

Back to [Development guide](development.md).

## Host operations

`Host` implements `atc.lib.Interface` by composing `HostPaths`, `HostFiles`, `HostMemory`,
`HostProcesses`, `HostNetwork`, `HostInteraction`, `HostMonitors`, and `HostSkills`.

Text helpers use UTF-8 (`TextFiles.decodeStrictUtf8`). `TextFiles` accepts LF, CRLF and CR
and preserves the first newline style and final-newline convention during line edits.
Listings return paths relative to the working directory when possible; API paths use `/`
separators on every platform.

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

`search` uses lazy descendant traversal (`HostPaths.visibleEntries`) and
`FileEntryImpl.scanLines`, which closes its stream when the callback stops or a character
budget is reached without eagerly canonicalizing skipped subtrees. `SearchOptions` bounds
matched rows, scanned files, lines per file, line prefixes and characters read per file.
Regex matching examines retained prefixes only. `limited` says the search was not
exhaustive: a cap left a line, file or match unexamined or unreported. A budget that runs
out exactly at the end of the input leaves it `false`. Listings apply the gitignore
visibility rules and sort their entries; traversal does not follow directory symlinks or
enter classified trees outside a `classified` block.

Successful unclassified file operations report `FileChange` through `HostOutput`. Snapshots
cover files of at most 64000 bytes; binary and larger files get a summary without a text
preview. The preview uses common line prefixes and suffixes and one replacement block,
capped at 40 lines. Classified writes and deletions never enter this preview path, and
changes made by external commands are not captured. New classified files are owner-only
on POSIX filesystems. Rewriting an existing file retains its permissions.

`CommandLine` parses quoted arguments, pipelines, `<`, `>`, `>>` and `2>&1`. It rejects shell
control operators and does not expand variables or globs. Explicit argument sequences are
passed verbatim. Each pipeline stage and redirected file is checked separately; a redirection
must be written on the stage it applies to (`<` on the first command, `>`/`>>` on the last),
and other shell forms are rejected. A command needs read permission for its working directory
and any input file. Output redirection requires a writable, unclassified file. Only a
confined `execReadOnly` inside `classified` may use classified input. `WindowsExecutable`
resolves bare commands from absolute PATH entries and validates batch arguments before launch.

With [OS confinement](isolation.md#l2-command-confinement), each pipeline stage uses the
same permission snapshot. Offline read-only commands and commands in an isolated copy
can run without a command grant. Deny rules and environment override checks still apply.
In full mode, `withNetwork` supplies a network scope for the command proxy.

Agent commands and CLI-backed providers share the same child environment filtering.
`ProcessEnvironment.configureChild` removes configured `key` and `headers` variable references,
`keyEnv`, names bound in key files, known SDK and preset credentials, and the
`ATC_INTERNAL_*` variables used by the Windows launcher. Windows names match regardless of case.

`withEnv` hands its block an `ExecImpl` with the parent's scope and the merged variables, and
`requestExec` passes them on to its child capability. It opens no scope: every command is
authorized with its variables at use
([File rules and command patterns](configuration-and-providers.md#file-rules-and-command-patterns)),
so nothing depends on the capability staying in its block, and a process spawned inside keeps
running after it. The variables are put after the key and launcher variables are removed, and
on Windows replace any inherited spelling of the same name. Values are passed as given, and
no operation reads the environment back.

`Processes` drains stdout and stderr concurrently into `OutputBuffer` instances of at most
8 Mi characters each; `TextSink` decodes UTF-8 and BOM-marked UTF-16 output incrementally.
Foreground commands retain prefixes; spawned processes retain recent output. Results use the
rightmost non-zero pipeline exit code. `readUntil` consumes through a regex match; on timeout
it throws and keeps output unread. `waitFor` returns `None` on timeout. Process termination
(`ManagedProcess.killAll`) terminates pipeline stages and descendants in parallel with one
shared grace window. The host terminates a spawned process when any file, network or
command scope used at launch closes. Session shutdown also terminates registered processes.
An unconfined process that detaches after its parent exits can outlive the registry.

`parallel(tasks)` runs the tasks on a pool of at most eight daemon threads created for that
call. A nested call, made from one of those threads, runs its tasks one after another on
that thread, because a pool per level would multiply the threads of a recursion and a pool
shared by the levels could starve them. The results come back in task order once every task
has ended. A failed task does not cut the others short, since their effects must not outlive
the snippet; the first failure in task order is rethrown, and a fatal throwable wins over
ordinary exceptions so that the REPL's stop signal reaches the evaluation thread. Every
instrumented REPL class checks the stop flag on every thread, so an interrupt or timeout
stops busy tasks too, and interrupting the calling thread interrupts workers blocked in a
host call. An interrupted call returns once its workers have ended, or after one second
(`Host.ParallelStopGraceMs`), so the stop flag is still raised while they finish: until then
the evaluation holds the lock that a later evaluation, or a monitor's run, needs to lower it.
Shared host state is thread-safe: the TUI's output methods are synchronized, `Policy`, the
process registry and the TODO list lock their mutable state, and `Tui.popupBlock` shows
questions and permission prompts from several tasks one at a time.

The tasks are declared `Seq[() ->{C} A]` with a capture-set parameter `C^`. A function inside
a `Seq` is boxed, and the checker charges a boxed closure's captures only where it is
unboxed, which is inside the trusted host; with `Seq[() => A]`, a task could run `exec` on a
secret inside `Classified.map`. The parameter charges the caller with `C`, so
`Classified.map` keeps its rules and pure tasks still compile inside it. `CapabilitySuite`
covers both cases.

HTTP operations (`HostNetwork`, sharing one lazy `HttpClient` across hosts) validate the
scheme, host and headers, disable redirects and cap response bodies at 8 MiB.
`httpGet` and `httpPost` throw for status codes of 400 or higher. `httpRequest`
returns the status and body. The HTTP API accepts only unclassified inputs.

### Monitors

`addMonitor(name, schedule)(using user: UserIO^, io: IOCap)(create: () ->{io} Monitor^{fresh})`
invokes `create` synchronously inside the snippet and schedules the resulting `Monitor` in
the background, calling `run(send)` on each tick. With a separate evaluator JVM, the
host schedules each tick and the evaluator retains the callback and its state. The capture bound `{io}` admits `io` and
the preamble capabilities derived from it (`fs`, `mem`, `ex`, `net`), while excluding `user`
(so monitors cannot print, ask questions, or open `request*` scopes), temporary request
capabilities, and mutable state from outer scopes. The `fresh` cap admits mutable state
allocated inside `create` (such as a `var`, array, or spawned process) to survive across
ticks; a bare `^` would fail because the pinned compiler interprets it as the enclosing
call's `any`, which cannot observe state created inside the closure. Because `Monitor` is
a SAM trait, `create` can return a lambda `send => ...`.

The `send: String => Unit` callback is an impure function that cannot be captured by a
pure `Classified.map` or stored in monitor state, preventing secrets from leaking to the
agent; `addMonitor` itself requires a full `UserIO^` so it cannot be called inside `map`
either. Accepting `io` as a read-only view keeps one signature across all modes (in
read-only mode, `fs` has type `FileSystem^{io.rd}` and `mem` has type `Memory^{io.rd}` so
monitors can only read). This bound relies on preamble capabilities being strict `val`s
([The capability design](capabilities-and-sandbox.md#the-capability-design)). Monitor state
is constructed on the evaluation thread and accessed exclusively on the monitor's
single-thread executor, which establishes happens-before visibility.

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
noisy monitors and failing models are not retried automatically. Non-interactive `-p` runs
exit immediately after their single turn.

Because monitor ticks execute agent code outside an active REPL evaluation (when
`System.err` points directly to the terminal) and `Throwable.printStackTrace` writes to
`System.err` without a capability, each session wraps `System.err` once under the
evaluation lock in a filtering stream that discards output from monitor threads; active
evaluation capture filters it as well.

`SandboxRepl.replace` (`/reset`, `/mode`, `/new`) and shutdown stop all monitors, and the
restart notice informs the agent. `/monitors` lists active monitors and `/monitors stop`
terminates them and notifies the agent. At most eight monitors may run concurrently, with
a minimum interval of one second each.

## Persistent memory

`atc.memory.MemoryStore` provides user-private, owner-only persistent memory outside any
checked-out repository:

```text
~/.atc/memory/
  global/{plain,classified}/<sha256(key)>.json
  projects/<sha256(projectRoot)>/meta.json
  projects/<sha256(projectRoot)>/{plain,classified}/<sha256(key)>.json
```

Storing project memories under `~/.atc/memory/projects/<hash>/` prevents classified memories
from being committed into a repository and prevents cloned repositories from planting
poisoned memory files. Every file is written atomically through `OwnerOnlyFiles.replace`
with `0600` POSIX permissions, verified against symlinks via `NOFOLLOW_LINKS`, and checked
for JSON nesting depth before parsing.

- **Keys and rules:** Keys are normalized hierarchical paths under `project/...` or
  `global/...` (`MemoryKey`). `MemoryPattern` and `MemoryRule` integrate into `Policy`
  using the same grant/ceiling/classification/locked algebra as file rules; by default
  `project` is writable, `global` requires permission, and `secrets`/`credentials`/`private`/`classified`
  segments are classified.
- **Capabilities and host enforcement:** `MemoryApi` requires `Memory` (read-only view for
  `recall`, `listMemories`, `searchMemory`, `recallClassified`, `memoryEntry`) or `Memory^`
  (full view for `remember`, `rememberClassified`, `forget`, and `MemoryEntry` mutators).
  `requestMemory` opens a scoped `Memory` child capability preserving the caller's read-only
  or full view. `MemoryEntryImpl` checks both the handle's scope and the caller's scope.
- **Confidentiality:** `plain/` and `classified/` partitions are strictly separate.
  `MemoryStore.get` checks `classified/` first so a plain file can never shadow a classified
  key. When `MemoryStore.list(includeClassified = false)` builds the plain prompt index or
  answers `listMemories`/`searchMemory`, it checks only `.json` filenames in `classified/`
  for collision hiding without reading or JSON-decoding any secret file contents.
  `rememberClassified` validates permissions, metadata, and capacity and reserves the slot
  before inspecting `Classified[String]`, routing any failure solely to user-only output.
- **User inspection:** `/memory` (`MemoryCommands` in CLI and memory actions in IDE) lets
  the user list, inspect, forget, and clear project or global memories (requiring explicit
  confirmation before destructive deletes or clears).

## Skills

Skills live in two layers: user-global (`~/.atc/skills/`) and project-local (`.atc/skills/`).
Each skill can be either a directory `<name>/SKILL.md` (with optional UTF-8 companion files
such as `references/...`) or a flat `<name>.md` file.

- **Discovery and precedence (`Skills`):** `Skills.load` discovers both layers, enforces
  owner-only / non-foreign ownership checks, rejects symlinks escaping the skill root, skips
  entries colliding with reserved built-in slash commands (`SlashCommand.reservedNames`), and
  lets user-global skills take precedence over project skills of the same name. A compact
  catalog of enabled, model-invocable skills (`disable-model-invocation` not set) enters the
  system prompt. `Skills.search` loads companion files lazily only when needed.
- **User invocation:** Typing `/<skill> [args]` expands the Markdown template (substituting
  `$ARGUMENTS` or appending the arguments) into a regular user turn rather than executing
  code directly.
- **Agent API (`HostSkills`):** `readSkill` and `searchSkill` work in every mode without
  requiring filesystem permissions to `.atc/`. `createSkill` requires `FileSystem^` and
  `UserIO^` (so it is excluded from read-only mode, `Classified.map`, and monitors), writes
  exclusively to `<project>/.atc/skills/<name>/` (never `~/.atc`), refuses classified target
  paths, and always requires per-write user approval (`Decision.AllowOnce` only — `AllowSession`
  and `AllowAlways` are never persisted for skill writes).
- **Safe authoring and management (`SkillWriter`, `SkillManager`):** `SkillWriter.prepare`
  validates names, YAML frontmatter, and relative companion paths, then computes unified
  colored diffs (`SkillWritePreview`) for the approval dialog. `SkillWriter.applyWrite`
  verifies that previewed files have not changed on disk (TOCTOU guard), writes atomically,
  and rolls back all touched files on mid-write failure. `SkillManager` handles `/skills`
  listing, toggling `enabled: false` in frontmatter, and deleting skills safely using
  `PlatformPath.isLink` so neither POSIX symlinks nor Windows NTFS junctions are ever
  entered during deletion.
