# Agent server, terminal client and VS Code extension

Back to [Development guide](development.md).

ATC consists of an agent server and its clients. The server (`app/`, on the JVM) owns the model,
sandbox, permission policy, and session state, exposing a single JSONL protocol. Both the
terminal client (`tui/`) and the VS Code extension (`vscode/`) spawn their own server process
and render its events.

```text
atc (launcher) ─→ atc-tui (Scala Native) ─ spawns ─→ java -jar atc.jar --server --client menus
                                                       ↑ JSONL on stdin/stdout ↓
VS Code extension ─────────── spawns ──────────────→ java -jar atc.jar --ide
```

## The agent server

`atc --server` (alias `--ide`) runs `atc.server.AgentServer` over UTF-8
newline-delimited JSON on stdin/stdout. `Main` captures the original streams and redirects
`System.out` to `System.err` before starting the server, so REPL output-capture swaps or stray
library prints never corrupt JSONL framing.

The wire protocol lives in `shared/src/atc/protocol/`: `ServerEvent` and `ClientMessage` are
uPickle case classes tagged by `type`, `Model.scala` defines the nested records, and
`vscode/src/protocol.ts` mirrors them (`vscode/test/unit.test.mjs` verifies discriminator parity).
Clients ignore unknown event types and new fields remain optional so the VS Code extension stays
compatible across minor server version skew; the native terminal binary ships alongside the JARs
in each release.

`--client` tells the server what UI capabilities the connected client provides:

| `--client` | Client | Behavior |
|---|---|---|
| `panels` (default) | VS Code | Bare `/model`, `/config`, … emit `open_panel`; first-run setup uses `setup_required` and webview panels |
| `menus` | `atc-tui` on an interactive TTY | The server drives menus and first-run setup via `menu_request`, `confirm_request`, and `input_request` (`ServerMenus`) |
| `plain` | `atc-tui` with `-p`, piped stdio, or a dumb terminal | Commands print plain lists; `-p` runs one non-interactive turn without prompting and exits with the turn's outcome |

Tracked actions (`prompt`, `run_scala`, `command`, `get_state`) sent with a `requestId` receive
`request_done` once the action and any turns it triggered complete, telling the terminal client
when to open the next prompt. `complete` and `load_images` reply directly with `completions` and
`images_loaded`. Image files and clipboard contents are loaded on the server so classified-file
policy checks are enforced centrally; classified paths are returned by name without being read
until the user confirms.

In a `state` event, `projectConfigExists` controls whether to offer initialization in the
working directory. The optional `projectScopeAvailable` flag controls the Project save
option for settings, models, and effort. It includes an enclosing project's configuration
and excludes the global file. Older servers expose only `projectConfigExists` and
`parentProjectConfig`. An explicit Project choice without a project file applies only
to the current session and leaves the last selected model unchanged.

The modules under `app/src/atc/server/`:

- `AgentServer` — entry point orchestrating `ServerTransport`, `Onboarding`, and `ServerSession`.
- `ServerTransport` — buffered JSONL reader/writer (64 MiB maximum line cap, matching the
  extension client) and blocking prompt-response futures. Prompt responses
  (`permission_response`, `menu_response`, …), `cancel`, and mid-turn `steer` resolve
  immediately without waiting on the active turn; `kill_process` and image decoding are
  offloaded off the reader thread so `cancel` and prompt responses never stall behind
  child-process waits or large images.
- `Onboarding` — configuration loading, `trust_request` prompts (using the shared
  `ProjectTrust.promptSummary` model), first-run provider setup, provider model probing, and
  ChatGPT OAuth sign-in.
- `ProviderChanges` — origin checks shared by probing and saving, validation of provider
  changes, and translation of partial model settings into configuration edits.
- `ServerSession` — active session lifecycle, turn/REPL execution, and session persistence,
  delegating to `StatePublisher` (monotonic state revisions, static metadata cache, and
  coalescing background emission), `ModelActions` (mode/model/effort/provider updates),
  `ServerCommands` and `ServerMenus` (slash commands and grant/skill/memory/process/monitor
  control), and `ServerAgentUi` (`AgentUI` event bridge).
- `ServerProtocol` & `StateEncoding` — encode server domain types into protocol events: blocking
  prompts and structured session state (`policy`, `sessionGrants`, `skills`, `settingSpecs`,
  reasoning efforts, attachment limits).

Security boundaries live in the server so they hold identically across every client: untrusted
project configs emit `trust_request` before `ready` and fail closed unless explicitly trusted
(or `--approve-all`); permission prompts escape every model-supplied value through
`PermissionRequest.visible`, pause the REPL timeout clock, and serialize concurrent `parallel`
prompts; an unknown answer denies; skill creation never accepts session-wide grants;
destructive memory clears/deletes require confirmation; and `tool_print` tags `Classified`
output separately from model-visible `Classified(***)`.

## The terminal client

`tui/` compiles for both Scala Native and the JVM. Shared sources in `src/` stay within the
subset accepted by both compilers (a released Scala compiler, no JLine, no Ox or virtual threads,
and no `java.util.Locale`). Platform-specific code lives in `src-native/`, `src-jvm/`, and the
C terminal shim (`resources-native/scala-native/atc_terminal.c`).

- **Native binary (`atc-tui`, `NativeMain`):** invoked by the launcher as
  `atc-tui <server command> -- [atc options]`. `ClientOptions` extracts the client-relevant
  flags; invocations that need no terminal UI (`--help`, `--init`, `--server`, `--output json`, …)
  replace the process with the server command via `execvp`. Otherwise the server runs as a child
  process (`ChildServer`). In plain mode (or when stderr is redirected), server stderr is
  inherited; otherwise the client buffers the tail of stderr and displays it if the server exits
  unexpectedly.
- **JVM variant (`Main.runTui`):** runs the same client over JLine (`JvmTerminal`) with the
  server on a daemon thread in the same JVM (`InProcessServer`), connected by pipes carrying the
  same JSONL protocol. Used on Windows, when invoking `java -jar atc.jar` directly without
  `--server`, when a platform has no native binary, or when `ATC_TUI=jvm` is set.

`TerminalClient` coordinates three threads: the main thread reads prompts when idle and waits
while the server works, the event thread renders incoming server events, and the prompt thread
displays server-initiated dialogs sequentially so a dialog can wait or be withdrawn while events
keep streaming. Only one thread reads the terminal at a time: when a dialog or background turn
starts while the main thread is at the prompt, `takeTerminal` interrupts that prompt read and
carries any partial input forward as a steering draft. Because non-interactive (`plain`) reads
cannot be interrupted, the client sends `hold_monitors` before each read. Terminal-local commands
(`/help`, `/todos`, `/output`, `/image`, and `/quit`) are handled directly in the client.

`Tui` coordinates turn lifecycle, prose rendering, input, and popup framing across focused
components under `tui/src/atc/ui/`:

- `Terminal` — decoded key input and text/escape output. An interactive terminal stays in raw
  mode while open, enabling bracketed paste and (where supported) focus reporting so Ctrl-C and
  Ctrl-Z arrive as keys. `SIGINT`, `SIGTERM`, and `SIGHUP` restore the terminal and shut down
  cleanly.
- `Screen` — line-boundary tracking (`markNewline`), ANSI styles, terminal width caching,
  `LiveRegion`, and the spinner; its monitor is the TUI's lock.
- `Banner` — startup ATC tower emblem, title, aligned metadata rows, and key hints
  (stacking on narrow terminals).
- `StatusLine`, `Footer` & `TmuxWindow` — reserved footer row, window title (OSC 0), tmux window name,
  and Program Status Protocol (OSC 7501).
- `ToolBlock` & `ToolHistory` — compact/expanded tool call rendering, live output via
  `TailBuffer`, summaries via `ToolResult.firstProblem`, and `/output` history replay.
- `ThinkingView`, `TodoView`, `ProcessLog` — incremental reasoning, TODO progress diffs,
  and deferred process/monitor event formatting.
- `Dialogs` & `ListMenu` — interactive menus (`MenuState`, `MenuKey`) and unified approval
  flows (`Dialogs.runApproval`).
- `PromptReader`, `LineBuffer`, `PromptHistory`, `CommandPopup`, `KeyReader` — line editor, `/` slash-command popup
  state machine, and turn-time steering key reader.
- `PastedText`, `PastedImages` — numbered inline placeholders for long
  pastes and attached/pasted images.
- `MarkdownStream`, `Highlight`, `TextLayout`, `Format`, `Glyphs`, `Ansi`, `Alerts`, `Notifier`.

`Glyphs` chooses Unicode or ASCII markers, menu markers and control separators included:
ASCII with `ATC_ASCII` or in a locale without UTF-8. `Ansi` removes terminal
controls from external text before display (`Ansi.sanitize`, `Ansi.sanitizeInline`). Keep
model-visible capture text unchanged; sanitize only at display boundaries. A `-p` run uses
a dumb UTF-8 terminal on standard error and writes the model's own answer to standard output
(`Screen.writeAnswer`), without bullets or indentation, so a script can take the answer
alone. Notices, progress lines, tool blocks and statistics go to standard error. With
`--output json`, no client runs: `Main` isolates UTF-8 `stdout` as for `--server`, and `JsonReporter` writes newline-delimited JSON events (`start`, `status`,
`thinking`, `tool_start`, `file_changed`, `tool_end`, `delta`, `note`, `info`, `warn`,
`error`, and `result`) to standard output while suppressing terminal tool/print output.

`Continuation` handles open brackets, strings and comments for `/run`. Shift-Enter and
backslash followed by Enter insert a newline. An empty line submits a code block; Ctrl-C
cancels block input. During a turn, `KeyReader` collects corrections and unsent draft text
(supporting Backspace, Ctrl-W to delete the last word, and Ctrl-U or lone Esc to discard the
draft) and handles escape sequences, stopping on timeout or EOF. Menu reads pause `KeyReader`.

Slash-command menus follow a consistent navigation model defined by the server's `MenuUi`. Single-selection
pickers (`/model`, `/effort`, `/perms revoke`) apply the chosen option and close.
Repeating menus (`/providers`, `/config`, `/memory`, `/skills`) use `menuLoop`, rebuilding
rows after each edit to reflect updated state and ending with a `Done` entry. Nested submenus
use `chooseOrBack`, ending with a `Back` entry; destructive confirmations inside commands use
the same submenu pattern with one action entry. Completing an action returns to the enclosing
looping menu, while choosing `Back` or canceling a nested step navigates up one level. `Esc`
always navigates up one level with matching footer hints (`Esc back`, `Esc cancel` for agent
questions, and `Esc deny` for permission prompts).

All menus are rendered by `ListMenu` inside a `LiveRegion`; `MenuState`
encapsulates pure selection, filtering, and viewport state, while `MenuKey` shares
escape-sequence decoding with `KeyReader`. Dialog menus (permission requests, questions, and
confirmations) omit a title row because their prompt text stands directly above, indenting
rows and the final selection summary (`› Yes`) beneath the prompt. Slash-command menus
display a title and at most twelve visible rows (fewer on short terminals) so the menu never
overflows viewport height, scrolling around the cursor with off-screen counts. Longer lists
filter incrementally by whitespace-separated substrings. Checkmarks are indexed by item
identity so selections survive filter changes, and initially checked items appear first.
Menus open on the active value (or the last chosen item in `menuLoop`) and print a one-line
summary upon exit. Short non-filterable single-choice menus (2 to 9 options) number their
rows automatically and accept `1` through `N` as direct selection shortcuts. Menus handle
focus reports and redraw on terminal resize. Bracketed paste is always on, so pasted newlines or digits cannot act as confirmations, and both Enter and number shortcuts are
ignored for 300 ms after opening (`ListMenu.EnterDelayNanos`, injectable for tests and
restarted by premature confirmations or unsolicited typing in non-filterable menus) so stray
input typed as a permission dialog opens cannot accidentally approve an option. If the server
withdraws a pending prompt (`prompt_cancelled`), its menu closes automatically. Permission detail
rows dim field labels, keep `reason:` values unstyled, tint target paths or commands yellow,
and bold-highlight `note:` warnings. Project trust dialogs default to running without
untrusted grants and display each classified model's resolved `provider/alias` and model ID.
If a permission request has more detail rows than fit on screen, the dialog warns explicitly
and opens with `Deny` preselected. After any dialog closes, the turn key reader exits paste
mode in case the dialog consumed the closing paste sequence.

While the main prompt holds a single word starting with `/`, `CommandPopup` lists the
matching rows of the state's `commands` (built-in commands, their aliases when matched via an
alias as `usage (/alias)`, and discovered skills) under the line being edited,
with an exact name or alias preselected. Tab cycles through the list; Shift-Tab goes back.
The only match fills in a space when the command takes arguments, and Tab then completes
those. ↑/↓ move the selection; Enter runs the selection, so no alias may be a prefix of
another command's name. A line recalled from history is not listed until edited, so ↑/↓ keep
browsing history. Answers, block input and dumb terminals get no popup.

Ctrl-R previews a history match. Press Ctrl-R again for an older match or Ctrl-G to
restore the draft and history position. A failed search displays `no match` and ignores
Enter until the query matches or the user leaves search. Secret fields use a separate
edit buffer so Ctrl-Y and undo cannot carry deleted text into another prompt.

`PastedText` and `PastedImages` provide numbered inline placeholders for long pastes and
images. A bracketed paste exceeding
three lines or 800 characters (`PastedText.isLong`) displays a numbered placeholder such as
`[Pasted text #1: 120 lines]` in main prompts and answer fields and expands back on
submission; Backspace immediately after a placeholder removes it as a unit. `PastedImages`
uses the same inline chip model (`[Image #1: shot.png 1280x720]`) for terminal image input:
`Ctrl-V` (and `Alt-V`) has the server read clipboard images via `Clipboard` (`osascript` on macOS,
`wl-paste`/`xclip` on Linux, and `powershell.exe -STA` on Windows, avoiding AWT
initialization and macOS Dock icons, with bounded concurrent stdout draining so timeouts
never hang), and bracketed paste auto-detects dragged or pasted local image paths
(`Images.parsePastedPaths`, skipped inside slash commands). `/image` (alias `/attach`,
`StagedImages`) manages staged images sharing capacity with inline chips, and `-i`/`--image`
attaches images from the CLI; the server guards paths marked `classified` by
policy before it reads them.

During a turn, Enter submits a steering message while unsent text previews in the status
line. Bracketed pastes preserve newlines without submitting individual lines, and the footer
refreshes when the paste finishes or pauses rather than on every byte. `StatusLine` keeps
a terminal row, below a scroll region set by `Footer`, for the active operation, elapsed time, mode, model,
directory, live spawned process/monitor counts, expanded badge, streaming speed, and right-aligned
context usage. Counts and usage come with the server's `state` events. Each footer draw is one
synchronized update (`ESC[?2026h` … `ESC[?2026l`) that leaves the cursor where it was. Before
clearing the screen (`/new`, Ctrl-L), `Screen.beforeClear` resets the footer's scroll region
and clears its row so terminals move the entire viewport into scrollback.

`StreamRate` estimates output tokens per second from the character count of streamed reasoning
and reply text, using the same four characters per token as `ContextManager`. The first chunk
sets the baseline. Samples cover the last two seconds and update at most four times a second.
The server sends fresh samples in the optional `tokensPerSecond` field on `thinking` and `delta`
events. The footer and the sidebar clear the reading on a search, a stall or the end of a
response. Provider-reported usage and cost accounting are unchanged.

The terminal size is polled on each key read so resizes update the footer even while a menu has
paused the turn's key reader. `Screen` caches dimensions between polls. Streaming text flushes once per incoming update.
`LiveRegion.redraw` compares rows against the previous view, repaints from the first changed
row, fits every row to one terminal row (`Screen.fit` stops scanning once full), and erases
individual lines rather than to end-of-screen so the footer is never disturbed.

`Notifier` and `Alerts` send notifications (`auto`, `system`, `terminal`, `bell`, `off`) only
after `QuestionDelayMillis` (10 s) or `TurnDelayMillis` (30 s) without typing or terminal
focus. Focus reports (`ESC[?1004h`) are on while the terminal is open. `StatusLine.refreshTitle`
maintains OSC 0 tab titles (pushing/popping xterm's title stack), delegates tmux window
renaming to `TmuxWindow`, and emits Program Status Protocol sequences (OSC 7501).

`TextLayout` wraps complete lines by terminal cell width while preserving ANSI styles and
Unicode code points. `MarkdownStream` incrementally renders headings, lists, quotes, rules,
fenced code blocks (`Highlight` scans for comments, literals and keywords with bounded preceding context),
tables (switching wide multi-column tables to labeled records), and inline styles with
zero-per-char allocations in `flow()`.

In compact view (the terminal default), an active tool block renders in a single `LiveRegion`
with O(1) live-row windowing, bounded `TailBuffer.headLines` / `endsWithNewline`, and ~30 fps
compact redraw throttling so high-throughput command output stays responsive. On completion,
it collapses into a summary with inline file diffs and the first problem from
`ToolResult.firstProblem`. Ctrl-O toggles expanded view. `ToolHistory` retains up to 200
results within an 8-million-character memory budget for `/output <n|last> [line]` replay
(excluding classified user-only output). Prompt history is owner-only on POSIX systems
(`PromptHistory.secure`) and rejects final symlinks.

## VS Code extension

The TypeScript VS Code extension lives in `vscode/`:

- **Extension host (`vscode/src/`, compiled with `tsconfig.host.json`):** `extension.ts`,
  `atcClient.ts` (typed `AtcClientEvents`, 64 MiB JSONL buffer, POSIX process-group kill,
  protocol-version mismatch stop), `launcher.ts` (matching JVM flags/Java 23–24 options and
  strict Windows `.cmd`/`.bat` quoting), `chatViewProvider.ts` (strict nonce CSP, generated
  HTML shell via `webviewHtml.ts`, delegating pre-mount replay to `pendingEventQueue.ts` and workspace
  file/image operations to `workspaceContext.ts`), `commands.ts` (every editor-content
  command including `runSelectionInRepl` and `fixDiagnostics` guarded by
  `confirmEditorContentAccess` / `pathPolicyGuard.ts`), `hostSecurity.ts`, and `protocol.ts`.
- **Webview (`vscode/webview/`, compiled with `tsconfig.webview.json` and esbuild CSS
  bundling):** modular feature controllers and pure render helpers (`index.ts`, `dom.ts`,
  `composer.ts` + `composer/`, `timeline.ts` + `timeline/`, `prompts.ts` + `prompts/`,
  `events.ts`, `markdown.ts`, `highlight.ts`, `settingsUi.ts` + `settings/`, `sheets.ts` +
  `sheets/`, modular CSS partials under `styles/`), featuring incremental finalized-block
  Markdown rendering, `requestAnimationFrame`-batched streaming output, form-preserving
  settings updates, IME `isComposing` guards, and event handling checked for exhaustiveness.
- **Configuration schema (`vscode/schemas/atc-config.schema.json`):** JSON Schema for
  `.atc/config.json`, kept in verified parity with Scala's `Config`, `Access`, `Mode`,
  `ProviderConfig.Apis`, and `ModelConfig.ReasoningEfforts` by `ConfigSuite`.

```bash
npm --prefix vscode ci
npm --prefix vscode run typecheck
npm --prefix vscode run build
npm --prefix vscode test            # unit tests + live integration against out/dist.dest/atc.jar --ide
npm --prefix vscode run package     # builds a local .vsix package
```
