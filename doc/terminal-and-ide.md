# Terminal UI, IDE protocol and VS Code extension

Back to [Development guide](development.md).

## The terminal

`Tui` implements `AgentUI` and coordinates turn lifecycle, prose rendering, input, and
popup framing across focused components under `app/src/atc/ui/`:

- `Screen` — line-boundary tracking (`markNewline`), ANSI styles, terminal width caching,
  `LiveRegion`, and the spinner; its monitor is the TUI's lock.
- `Banner` — startup ATC tower emblem, title, aligned metadata rows, and key hints
  (stacking on narrow terminals).
- `StatusLine` & `TmuxWindow` — reserved footer row, window title (OSC 0), tmux window name,
  and Program Status Protocol (OSC 7501).
- `ToolBlock` & `ToolHistory` — compact/expanded tool call rendering, live output via
  `TailBuffer`, summaries via `ReplOutput.firstProblem`, and `/output` history replay.
- `ThinkingView`, `TodoView`, `ProcessLog` — incremental reasoning, TODO progress diffs,
  and deferred process/monitor event formatting.
- `Dialogs` & `ListMenu` — interactive menus (`MenuState`, `MenuKey`) and unified approval
  flows (`Dialogs.runApproval`).
- `PromptReader`, `CommandPopup`, `KeyReader` — JLine line reader, `/` slash-command popup
  state machine, and turn-time steering key reader.
- `PastedText`, `PastedImages` — numbered inline placeholders for long
  pastes and attached/pasted images.
- `MarkdownStream`, `Highlight`, `TextLayout`, `Format`, `Glyphs`, `Ansi`, `Alerts`, `Notifier`.

`Glyphs` chooses Unicode or ASCII markers, menu markers and control separators included:
ASCII with `ATC_ASCII` or on a terminal that reports no UTF encoding. `Ansi` removes terminal
controls from external text before display (`Ansi.sanitize`, `Ansi.sanitizeInline`). Keep
model-visible capture text unchanged; sanitize only at display boundaries. A `-p` run uses
a dumb UTF-8 terminal on standard error and writes the model's own answer to standard output
(`Screen.writeAnswer`), without bullets or indentation, so a script can take the answer
alone. Notices, progress lines, tool blocks and statistics go to standard error. With
`--output json`, `Main` isolates UTF-8 `stdout` (redirecting `System.out` to `System.err`,
matching `--ide`) and `JsonReporter` writes newline-delimited JSON events (`start`, `status`,
`thinking`, `tool_start`, `file_changed`, `tool_end`, `delta`, `note`, `info`, `warn`,
`error`, and `result`) to standard output while suppressing terminal tool/print output.

`Continuation` handles open brackets, strings and comments for `/run`. Shift-Enter and
backslash followed by Enter insert a newline. An empty line submits a code block; Ctrl-C
cancels block input. During a turn, `KeyReader` collects corrections and unsent draft text
(supporting Backspace, Ctrl-W to delete the last word, and Ctrl-U or lone Esc to discard the
draft) and handles escape sequences, stopping on timeout or EOF. Menu reads pause `KeyReader`.

Slash-command menus follow a consistent navigation model through `Tui`. Single-selection
pickers (`/model`, `/effort`, `/perms revoke`) apply the chosen option and close.
Repeating menus (`/providers`, `/config`, `/memory`, `/skills`) use `menuLoop`, rebuilding
rows after each edit to reflect updated state and ending with a `Done` entry. Nested submenus
use `chooseOrBack`, ending with a `Back` entry; destructive confirmations inside commands use
the same submenu pattern with one action entry. Completing an action returns to the enclosing
looping menu, while choosing `Back` or canceling a nested step navigates up one level. `Esc`
always navigates up one level with matching footer hints (`Esc back`, `Esc cancel` for agent
questions, and `Esc deny` for permission prompts).

All menus are rendered by `ListMenu` inside a `LiveRegion` with raw-mode input; `MenuState`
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
focus reports and redraw on terminal resize. Bracketed paste is enabled while reading so
pasted newlines or digits cannot act as confirmations, and both Enter and number shortcuts are
ignored for 300 ms after opening (`ListMenu.EnterDelayNanos`, injectable for tests and
restarted by premature confirmations or unsolicited typing in non-filterable menus) so stray
input typed as a permission dialog opens cannot accidentally approve an option. Cleanup steps
in `ListMenu.run` (`setAttributes`, `PasteOff`, `ShowCursor`) are isolated so a terminal
attribute failure cannot leave the cursor hidden or paste mode stuck on. Permission detail
rows dim field labels, keep `reason:` values unstyled, tint target paths or commands yellow,
and bold-highlight `note:` warnings. Project trust dialogs default to running without
untrusted grants and display each classified model's resolved `provider/alias` and model ID.
If a permission request has more detail rows than fit on screen, the dialog warns explicitly
and opens with `Deny` preselected. After any dialog closes, the turn key reader exits paste
mode in case the dialog consumed the closing paste sequence.

While the main prompt holds a single word starting with `/`, `CommandPopup` lists the
matching `Commands.commandTable` rows (built-in commands, their aliases when matched via an
alias as `usage (/alias)`, and discovered skills) in JLine's `post` area under the buffer,
with an exact name or alias preselected. Tab cycles through the list; Shift-Tab goes back.
The only match fills in a space when the command takes arguments, and Tab then completes
those. ↑/↓ move the selection; Enter runs the selection, so no alias may be a prefix of
another command's name. A line recalled from history is not listed until edited, so ↑/↓ keep
browsing history. Answers, block input and dumb terminals get no popup.

`PastedText` and `PastedImages` provide numbered inline placeholders for long pastes and
images. A bracketed paste exceeding
three lines or 800 characters (`PastedText.isLong`) displays a numbered placeholder such as
`[Pasted text #1: 120 lines]` in main prompts and answer fields and expands back on
submission; Backspace immediately after a placeholder removes it as a unit. `PastedImages`
uses the same inline chip model (`[Image #1: shot.png 1280x720]`) for terminal image input:
`Ctrl-V` (and `Alt-V`) reads clipboard images via `Clipboard` (`osascript` on macOS,
`wl-paste`/`xclip` on Linux, and `powershell.exe -STA` on Windows, avoiding AWT
initialization and macOS Dock icons, with bounded concurrent stdout draining so timeouts
never hang), and bracketed paste auto-detects dragged or pasted local image paths
(`Images.parsePastedPaths`, skipped inside slash commands). `/image` (alias `/attach`,
`ImageCommands`) manages staged images sharing capacity with inline chips, and `-i`/`--image`
attaches images from the CLI; all local file entry points guard paths marked `classified` by
policy before reading.

Replies can show images inline. At startup, an interactive `Tui` asks the terminal
(`KittyGraphics.detect`, in raw mode before any input is read) for a kitty graphics query
answer, its cell size (`CSI 16 t`), and primary device attributes, which every terminal
answers and which ends the wait (500 ms at most). Only a graphics `OK` enables images, so
terminals and multiplexers without the protocol (tmux, xterm.js) stay off whatever `TERM`
says; legacy Windows consoles (no `WT_SESSION`) are not probed. The agent registers prepared
images by key with `showImages` / `showClassifiedImages` (`HostOutput.imagesShared` →
`Tui.shareImages`), and `beginTurn` forgets them. `MarkdownStream` holds a line that may
become `![alt](key)` until it is complete. When the key is registered, the line is replaced
by the drawn image: rows are made first, then a PNG (`Images.pngBytes`; JPEG and GIF are
transcoded, WebP falls back to text) is placed with `a=T,C=1,q=2` in base64 chunks of 4096,
sized to its natural cell size within the prose width and 30 rows. Every other line,
including unregistered keys and images inside prose, renders as text, and a restored session
shows its replies as text.

During a turn, Enter submits a steering message while unsent text previews in the status
line. Bracketed pastes preserve newlines without submitting individual lines, and the footer
refreshes when the paste finishes or pauses rather than on every byte. `StatusLine` uses
JLine `Status` to reserve a terminal row for the active operation, elapsed time, mode, model,
directory, live spawned process/monitor counts, expanded badge, streaming speed, and right-aligned
context usage. The host pushes count updates through `HostOutput.backgroundChanged` after releasing
its locks to prevent lock-order deadlock; while the prompt reads, `Tui.backgroundChanged`
updates the footer inside `PromptReader.whileReading` (`callWidget`). Every footer update
flows through `StatusLine.draw`, which flushes the terminal writer after `Status.update` so
JLine's closing synchronized-output sequence (`ESC[?2026l`) is never left buffered. Before
clearing the screen (`/new`, Ctrl-L), `Screen.beforeClear` resets the footer's scroll region
and clears its row so terminals move the entire viewport into scrollback.

`StreamRate` estimates output tokens per second from the character count of streamed reasoning
and reply text, using the same four characters per token as `ContextManager`. The first chunk
sets the baseline. Samples cover the last two seconds and update at most four times a second.
The IDE sends fresh samples in the optional `tokensPerSecond` field on `thinking` and `delta`
events. The footer and the sidebar clear the reading on a search, a stall or the end of a
response. Provider-reported usage and cost accounting are unchanged.

Resize signals update the footer even while a menu has paused the turn's key reader. `Screen`
caches terminal dimensions per resize. Streaming text flushes once per incoming update.
`LiveRegion.redraw` compares rows against the previous view, repaints from the first changed
row, fits every row to one terminal row (`Screen.fit` stops scanning once full), and erases
individual lines rather than to end-of-screen so the footer is never disturbed.

`Notifier` and `Alerts` send notifications (`auto`, `system`, `terminal`, `bell`, `off`) only
after `QuestionDelayMillis` (10 s) or `TurnDelayMillis` (30 s) without typing or terminal
focus. Focus reports (`ESC[?1004h`) are active only during raw-mode reads. `StatusLine.refreshTitle`
maintains OSC 0 tab titles (pushing/popping xterm's title stack), delegates tmux window
renaming to `TmuxWindow`, and emits Program Status Protocol sequences (OSC 7501).

`TextLayout` wraps complete lines by terminal cell width while preserving ANSI styles and
Unicode code points. `MarkdownStream` incrementally renders headings, lists, quotes, rules,
fenced code blocks (`Highlight` uses the Scala 3 scanner with bounded preceding context),
tables (switching wide multi-column tables to labeled records), and inline styles with
zero-per-char allocations in `flow()`.

In compact view (the terminal default), an active tool block renders in a single `LiveRegion`
with O(1) live-row windowing, bounded `TailBuffer.headLines` / `endsWithNewline`, and ~30 fps
compact redraw throttling so high-throughput command output stays responsive. On completion,
it collapses into a summary with inline file diffs and the first problem from
`ReplOutput.firstProblem`. Ctrl-O toggles expanded view. `ToolHistory` retains up to 200
results within an 8-million-character memory budget for `/output <n|last> [line]` replay
(excluding classified user-only output). Prompt history is owner-only on POSIX systems
(`OwnerOnlyFiles.secureHistoryFile`) and rejects final symlinks.

## IDE protocol and VS Code extension

`atc --ide` runs `atc.ide.IdeServer` over UTF-8 newline-delimited JSON (`JSONL`) on
stdin/stdout so editor extensions can drive a persistent REPL session without scraping
terminal escape codes. `Main` captures the original `System.in` and UTF-8 `System.out`
streams and redirects `System.out` to `System.err` before starting the server, ensuring REPL
output-capture swaps or stray library prints never corrupt stdout JSONL framing.

The IDE backend under `app/src/atc/ide/` is split into focused modules sharing
`SessionCore` with the terminal frontend:

- `IdeServer` — entry point orchestrating `IdeTransport`, `IdeOnboarding`, and `IdeSession`.
- `IdeTransport` — buffered JSONL reader/writer (64 MiB maximum line cap, matching the
  extension client) and blocking prompt-response futures. Prompt responses
  (`permission_response`, `ask_response`, `skill_response`, `continue_response`,
  `trust_response`), `cancel`, and mid-turn `steer` resolve immediately without waiting on
  the active turn; `kill_process` and image decoding are offloaded off the reader thread so
  `cancel` and prompt responses never stall behind child-process waits or large images.
- `IdeOnboarding` — configuration loading, `trust_request` prompts (using the shared
  `ProjectTrust.promptSummary` model), first-run provider setup, provider model probing, and
  ChatGPT OAuth sign-in.
- `IdeProviderEdits` — origin checks shared by probing and saving, validation of provider
  changes, and translation of partial model settings into configuration edits.
- `IdeSession` — active session lifecycle, turn/REPL execution, and session persistence,
  delegating to `IdeStatePublisher` (monotonic state revisions, static metadata cache, and
  coalescing background emission), `IdeModelActions` (mode/model/effort/provider updates),
  `IdeCommands` (slash commands and grant/skill/memory/process/monitor control), and
  `IdeAgentUi` (`AgentUI` event bridge).
- `IdeProtocol` & `IdeStateJson` — JSONL codecs for client commands, server events,
  blocking prompts, and structured state fragments (`policy`, `sessionGrants`, `skills`,
  `settingSpecs`, reasoning efforts, attachment limits), verified against `vscode/src/protocol.ts`
  by `vscode/test/unit.test.mjs`.

All security boundaries match the terminal UI: untrusted project configs emit `trust_request`
before `ready` and fail closed unless explicitly trusted (or `--approve-all`); permission
prompts escape every model-supplied value through `PermissionRequest.visible`, pause the REPL
timeout clock, and serialize concurrent `parallel` prompts; skill creation never accepts
session-wide grants; destructive memory clears/deletes require confirmation; and `tool_print`
tags `Classified` output separately from model-visible `Classified(***)`.

The TypeScript VS Code extension lives in `vscode/`:

- **Extension host (`vscode/src/`, compiled with `tsconfig.host.json`):** `extension.ts`,
  `atcClient.ts` (typed `AtcClientEvents`, 64 MiB JSONL buffer, POSIX process-group kill,
  protocol-version mismatch stop), `launcher.ts` (matching JVM flags/Java 23–24 options and
  strict Windows `.cmd`/`.bat` quoting), `chatViewProvider.ts` (strict nonce CSP, external
  `webview/index.html`, delegating pre-mount replay to `pendingEventQueue.ts` and workspace
  file/image operations to `workspaceContext.ts`), `commands.ts` (every editor-content
  command including `runSelectionInRepl` and `fixDiagnostics` guarded by
  `confirmEditorContentAccess` / `pathPolicyGuard.ts`), `hostSecurity.ts`, and `protocol.ts`.
- **Webview (`vscode/webview/`, compiled with `tsconfig.webview.json` and esbuild CSS
  bundling):** modular feature controllers and pure render helpers (`index.ts`, `dom.ts`,
  `composer.ts` + `composer/`, `timeline.ts` + `timeline/`, `prompts.ts` + `prompts/`,
  `events.ts`, `markdown.ts`, `highlight.ts`, `settingsUi.ts` + `settings/`, `sheets.ts` +
  `sheets/`, modular CSS partials under `styles/`), featuring incremental finalized-block
  Markdown rendering, `requestAnimationFrame`-batched streaming output, form-preserving
  settings updates, IME `isComposing` guards, and exhaustive `assertNever` event handling.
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
