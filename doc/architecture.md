# Architecture and agent loop

Back to [Development guide](development.md).

## Architecture

| Component | Responsibility |
|---|---|
| `lib` | Agent-facing capability types, data types and `Interface`; compiled with capture checking |
| `shared/` | Code shared by the server and its clients, compiled for both the JVM and Scala Native: the wire protocol (`protocol/`: `ServerEvent`, `ClientMessage`, `Wire`), the `SlashCommand` table, `CommandLine`, `Locks`, `StateRef`, `Ansi`, `Format`, and `Debug` |
| `tui/` | Terminal client, also compiled for both the JVM and Scala Native: `client/` (`TerminalClient`, `Launch`) and `ui/`; see [Server, terminal and IDE](terminal-and-ide.md) |
| `app` root package | `Main` and `Cli` parse the command line; `SessionCore` holds UI-free session wiring (`Runtime`, `Frontend`, permission gating, model reload, config/provider saves) shared by `ServerSession` and `HeadlessRun`; `HeadlessRun` and `JsonReporter` drive `--output json`; `InProcessServer` runs the server in-process beside the JVM terminal client; `Setup` and `FirstRun` handle startup and onboarding; `Models` holds the catalog and clients; `SandboxRepl` owns REPL warmup and lifecycle |
| `commands/` | UI-free slash-command logic: `Commands` provides Tab completion; `ConfigCommands`, `MemoryCommands`, `ModelCommands`, `SessionCommands`, `SkillCommands`, and `StatusCommands` implement the commands; `MenuUi` defines the callbacks their menus need from a client |
| `agent/` | Turn loop (`Agent`), completion decisions (`CompletionPolicy`), history (`Conversation`), context estimates (`ContextManager`), compaction (`ContextCompaction`), tool execution/rendering (`ToolRunner`, `ToolOutput`), prompts (`Prompts`), sessions (`SessionStore`), and `InputPredictor` |
| `concurrent/` | Immutable state updates (`StateRef`), background work that keeps the latest request (`LatestTask`), and inline lock helpers (`Locks.withLock`, `Locks.withInterruptibleLock`); `StateRef` and `Locks` live in `shared/` |
| `config/` | Configuration layers (`Layers`), atomic config edits (`ConfigEdits`), validation (`ConfigValidation`), `ProjectTrust`, `ProjectRules`, `ProjectConventions` (`AGENTS.md` / `CLAUDE.md`), `KeyBindings`, `ProviderEdits`, `ModelPresets`, `ModelCatalog`, and its on-disk cache (`ModelListStore`) |
| `host/` | File, memory, process, network, monitor, skill, and user operations implementing `Interface` |
| `server/` | Agent server (`--server`): single JSONL API shared by the terminal client and the VS Code extension (`AgentServer`, `ServerTransport`, `Onboarding`, `ProviderChanges`, `ServerSession`, `StatePublisher`, `ModelActions`, `ServerCommands`, `ServerMenus`, `ClientUi`, `ImageLoading`, `ServerAgentUi`, `ServerProtocol`, `StateEncoding`) |
| `llm/` | Provider-neutral messages, HTTP/SDK adapters, shared CLI session driver (`CliSessionModel`), image preparation (`Images`), and request cancellation (`ModelRequest`) |
| `memory/` | User-private, owner-only persistent memory store (`~/.atc/memory/`, partitioned into `plain/` and `classified/`) |
| `perms/` | Unified file/memory `Policy`, permission scopes, `PathPattern`, `MemoryPattern`, `EnvironmentRule`, `Mode`, and `GitIgnore` visibility |
| `platform/` | OS behavior, `PlatformPath`, `OwnerOnlyFiles`, `Clipboard`, `Interruptible`, `PathGlob`, and `WindowsExecutable` |
| `sandbox/` | Compiler setup, `SandboxPlugin`/`SandboxPolicy` (`SandboxPolicyTables`) AST checks, `ReplSession`, `Sandbox` class loading, and interruption |
| `skills/` | Discovery of `~/.atc/skills` and `.atc/skills` (`Skills`), enable/delete management (`SkillManager`), `/<skill>` expansion, and user-approved `createSkill` writes (`SkillWriter`, `SkillDiff`) |
| `vscode/` | TypeScript VS Code extension host (`src/`), modular webview (`webview/`), and `schemas/atc-config.schema.json` talking to `atc --ide` |

One turn follows this path:

```text
ServerSession → SessionCore.Runtime → Agent → ChatModel.complete → CompletionPolicy
                                       ↓ tool calls
                               ScalaToolRunner → ReplSession → Host
                                       ↑ execution result and permission decisions
```

`ServerSession` and `HeadlessRun` each open one `SessionCore.Runtime`. It selects the
initial models, loads skills, and owns the policy, memory store, host, sandbox, agent,
and input predictor. The runtime pauses the sandbox clock during blocking prompts and
checks edited network grants against the policy's deny list before saving them.
`SessionCore.Frontend` supplies the UI callbacks. Closing the runtime stops prediction,
the REPL, background processes and monitors, then closes the model clients.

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

`Host` implements `Interface` by composing file, memory, process, network, monitor, skill,
and interaction traits, with `HostPaths` centralizing path resolution and permission checks.
`SessionCore` or a test suite supplies the `HostOutput`, `HostLlm`, and `HostUi` ports.
Because the REPL shares library classes with the application, host calls require no
serialization layer.

## Conversation context and agent loop

The system prompt contains environment data, workflow instructions, capability rules, the
API reference (see [The capability design](capabilities-and-sandbox.md#the-capability-design)),
configured permissions, available skills, and the plain-memory index. `Agent` captures the
prompt and fixed token count once per round so disk-backed skill and memory snapshots are
never rescanned redundantly across compaction, fitting, and completion. Session grants are
reported in tool results so they do not change the prompt prefix. Repository-derived scalar
values are JSON-quoted; larger instruction and permission blocks are marked as data.

`CompletionPolicy` decides whether to execute tools, continue, or end the turn. It discards
tool calls from truncated or blocked responses, and requires every complete batch to carry
distinct, non-blank call IDs — an invalid batch fails the turn before any call runs or enters
the conversation. When a response can resume, its assistant message records any discarded
calls so the model knows they never ran; a blocked response keeps the provider's text and
shows its warning only to the user. Output limits append a `Msg.Continuation`, while
server-side pauses resume directly. If an output limit cuts a tool call short, the
continuation asks the model to split the work into smaller calls
(`AgentMessages.truncatedToolCall`), bounded by `Agent.MaxTruncatedCalls` retries alongside
resume and tool-budget rejection limits. The interactive tool budget may be extended by the
user, whereas non-interactive runs stop when it is reached.

`TurnOutcome` records why the loop ended. `Finished` means the model produced a final
response, not that the user's overall objective was independently verified or that every
tool succeeded. Interruption, provider refusal, exhausted limits and empty terminal
responses have distinct outcomes. `turn_end` carries them to the client's summary line, which also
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
sees the correction before choosing another operation. On interruption the server drains
`Agent.takeQueuedSteering` and sends an `input_returned` event. Clients prepend the
queued text to the draft and restore its optional images. When several queued messages
exceed the image limit for a single draft, the server returns the first ten images and
warns the user.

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
boundaries, estimating each message once per fit. It never cuts between a tool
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
the model to maintain these alongside TODOs. Live and saved TODO lists accept up to
500 items of 2000 characters each. `Conversation` separately retains the first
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
model. Tool results and continuations cannot create cut boundaries. Automatic compaction
keeps the latest exchange intact when a new request, monitor message, tool image or
permission correction still needs to reach the agent. Otherwise an oversized latest exchange
can also be summarized, and an unknown window or zero ratio retains no verbatim suffix.
When all history fits, no summary request is made. The replacement summary precedes
the untouched suffix and, together with any mid-turn continuation message, must be
smaller than the older prefix.

An automatic attempt that fails or produces no smaller summary warns once, leaves the
request to ordinary trimming, and is not repeated until calibrated usage has grown by a tenth
of the window past the failed attempt (`compactRetryAt`, reset by any successful
compaction, a model switch and `/new`). Ctrl-C during the summary request interrupts the
turn like any other request, with history unchanged; queued input skips the attempt so the
next round can accept it first.

### Sessions

`SessionStore` writes versioned JSON snapshots with neutral messages, an optional custom
title, pending notes, task notes and TODOs. It excludes SDK replay payloads, REPL definitions
and permission grants. Files are limited to 8 MiB, created exclusively and owner-only
on POSIX systems. For the resume picker, `listSaved` puts this directory's checkpoint
first and sorts other files by modification time. It stops parsing after 20 valid,
nonempty sessions. `/save [file]` always creates a new file. Without a name it writes
beside the automatic saves, outside the project,
where a transcript cannot be committed with the repository. `/resume [file]` validates the
file before clearing current state and checks tool-call/result pairing. Both frontends show
the saved conversation, title, task notes and TODOs. A missing title resets the display to
the directory name. Resume keeps the current model, mode and configured permissions, clears
temporary grants and starts a fresh REPL. It never executes saved tool calls.

Interactive terminal sessions save after every turn and again when the session ends, by
`/quit`, its aliases, Ctrl-D or an error, so a closed terminal or a signal loses at most the
turn in progress. `SessionStore.autoSavePath` hashes the canonical working directory with
SHA-256 to select a checkpoint under `~/.atc/sessions/`. This works with read-only project
directories and keeps different working directories separate. Both frontends use
`SessionCommands.startupSession` to decide whether to restore that checkpoint.
`startup` defaults to `ask`, which offers a choice only for a valid, non-empty save.
“Don't ask again” saves the choice in the project's `.atc/config.json`. If needed, ATC
creates a file containing only `startup`. Pending project grants remain unapproved,
and automatic resume still requires project trust.
`resume` restores it automatically and `fresh` skips reading it. A missing or invalid save
leaves the session empty. Bare `/resume` opens an interactive picker over saved sessions in
`~/.atc/sessions/` (with this directory's checkpoint first, or restores it directly when
menus are unavailable). Empty sessions leave it unchanged, so declining
the startup offer and immediately quitting does not erase previous work; `/new` deletes it,
so the next start does not offer the conversation the user discarded. Conversation
messages, a custom title, pending notes from `/run`, task notes or TODOs make a session
non-empty. Scripted runs and redirected input neither save nor offer to resume.

`SessionStore.checkpoint` writes an exclusive temporary file with the usual size limit and
permissions, then replaces the previous save with an atomic move, or a replacement move where
the file system has none. Failed writes leave the previous checkpoint intact; temporary
files are removed. Saving and resuming share the same checks for tool-call/result pairing
and limits on task notes, pending notes, recent requests and TODOs. A failed turn first
answers its open tool calls, even after a fatal error. Concurrent instances in one directory
share the checkpoint, so the last successful save becomes the resume point. A missing or
invalid checkpoint never prevents startup. No shutdown hook saves the session, so a forced
termination loses the turn in progress.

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
