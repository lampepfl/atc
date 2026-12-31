# Configuration, rules and providers

Back to [Development guide](development.md).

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
| File rules, memory rules | Retain each rule and its layer base |
| Deny commands, deny hosts, deny env | Accumulate across layers |
| Mode and numeric limits | Granting layers set values; project layers may only tighten them |
| Safe mode, gitignore visibility | Project layers may enable, but cannot disable, an enabled restriction |

A project layer's `commands`, `hosts`, `env` and `classifiedModel`, automatic resumption
(`"startup": "resume"`), a `webSearch: true` at its top level or on a model entry, and its
`keys.properties` reach beyond its own files, and a cloned
repository can ship them. Provider web search is an outbound channel that `hosts` and
`denyHosts` do not govern. `ProjectTrust` records a SHA-256 fingerprint of exactly these per
project root in `~/.atc/trusted-projects.json` (owner-only, serialized with file/process locking),
along with a non-secret snapshot of the trusted grants (never key values) so later changes
can be shown as a compact colored diff; web search enters the fingerprint only when on, so
fingerprints recorded without it still match. Older hash-only entries remain readable and
fall back to showing all current grants on change. A `classifiedModel` enters with what the
project's providers say about it, the entries of its alias and the providers turned off, so
an edit that changes the provider, model id or settings it names is put to the user again.
`Config.load` leaves these grants out while the fingerprint is not recorded, judging that on
the same reading of the files that the layer and the keys come from, so every reload agrees
with the decision. `ProjectTrust.promptSummary` computes the exact trust-prompt rows and
notes shared by both `Setup` (CLI) and `Onboarding` (server/IDE), highlighting additions and
removals with their source file when a trusted config changed, escaped like permission
details, and offering Trust, Run without these grants, or Quit. Trust records the
fingerprint of what was shown, so a file that changed meanwhile stays untrusted. A `-p` run
warns and goes without them unless `--approve-all` is given, which takes them unrecorded.
Configs ATC writes itself (`--init`, the offered starter config) are trusted as they are
written, unless the directory already waited for trust, such as for a `keys.properties` the
repository shipped: the prompt then shows the starter config's grants with it. Neither
writes the home directory's `.atc/config.json`, which is the global config, nor through a
symbolic link at `.atc`, its `config.json` or its `.gitignore`. The commands that edit a
project config (`/model`, `/effort`, `/classifiedmodel`, `/config`, `/providers`) refuse a
linked `.atc` or `config.json` too: a repository can ship either to point the write at
another file. The global config is the user's own and is written through a link they made.
Other edits, such as a new `model`, do not change the fingerprint.

Only explicitly defined project settings narrow a value. `executionTimeoutMs` defaults to
300000; JSON `null` clears it to indicate no timeout. Layer parsing
(`ConfigValidation.requireExact`) rejects unrecognized keys (which uPickle would silently
skip, allowing a misspelled `denyCommands` to load without blocking anything), `null` for
non-optional fields (which would otherwise coerce to `null`, `0`, or `false`), fractional
or out-of-range numbers for integer settings (`1.5`, `1e10`), and cross-type coercions
(`"true"` as a boolean, `5` as a string, `"7"` as a number). Project trust inspects raw
JSON types as well, ensuring `"webSearch": "true"` cannot take effect untrusted. Only
`contextWindow` accepts either a number or a suffixed string such as `"256k"`.
`Configuration.rules` holds the full file-rule list (`Configuration.memoryRules` holds the
full memory-rule list); do not construct policy from `settings.files`, which contains only
granting-layer entries. Configuration validation verifies modes, limits, file and memory
rules, provider and model settings, and case-insensitive uniqueness of provider names and
model aliases before startup; `model` and `classifiedModel` are resolved at startup (see
[Models and providers](#models-and-providers)).

`/config startup <resume|fresh|ask> [global|project]` selects how the next interactive
terminal or IDE session handles the working directory's autosave. The default is `ask`.
The terminal offers a scope picker. Without a picker or an explicit scope the setting
is saved globally. The session scope expires before the next launch, so it is omitted.

The other settings that `/config` (`ConfigCommands`) changes are `predictInput`, `notifications`, `webSearch`,
`autoCompactThreshold`, `compactKeepRatio` and `apiReference`. They are outside `PolicyKeys`, so
none can loosen the sandbox, and a project config may set them; one that turns `webSearch` on needs
trust. A change goes into a `session` layer that `Models` keeps in memory and appends after
the files on each reload, so a `/providers` edit does not drop it. That layer merges as a
narrowing layer: a policy key in it could only tighten, and its other settings win in layer
order. Saving to the project config in force or to the global config also writes that file
with `Config.setTopLevel`, and the note on a saved value names a later file that sets the
same key and wins at the next start. `SessionCore` applies the combined settings to the
agent, the notifier and the predictor, and `Models.reload` switches web search on the cached
clients (`ChatModel.useWebSearch`); clients are not recreated, since Claude Code and
Antigravity clients hold a CLI session. The sandbox keeps the policy it started with.

Every multi-file config edit ATC makes (`/config`, `/providers`, and `/model`, `/effort`,
`/classifiedmodel` saves) goes through `ConfigEdits.editConfigs`: it snapshots existing
files, applies updates, re-trusts a project that was already trusted so the user's own edit
does not re-prompt, and reloads. If writing or reloading fails, files are restored to their
previous contents, newly created files are removed, and trust state is rolled back cleanly.

`Configuration.combine` first merges ordinary settings in layer order (deep-copying leaf
JSON objects so shared `ConfigLayer.json` trees are never mutated in place), then obtains
policy settings from granting layers and applies the narrowing layers' restrictions. Numeric
restrictions use minimum; enabled safety flags use logical OR. These operations are
order-independent for narrowing layers. A field omitted from a project JSON object is not an
explicit request for its case-class default, which is why `ConfigLayer.defines` participates
in tightening.

Key bindings are separate from settings. Lookup uses project files, global files, then the
live process environment; blank values are skipped. New key files use owner-only POSIX
permissions (`0600`). `KeyBindings.load` returns any permission warnings as structured
`warnings: List[String]` rather than printing directly to `System.err`, so CLI and IDE
frontends surface them cleanly. Windows uses the directory's inherited NTFS ACL, which ATC
does not rewrite or audit; keep the file under the private profile and check it with `icacls`
on a shared machine.

`Config.setTopLevel` preserves surrounding JSON formatting, BOMs and line endings, and
`Config.editFile` leaves a file alone when an edit changes nothing. The `ObjectText` scanner
operates only after JSON validation. Duplicate keys update the final occurrence, matching
ujson's lookup, and a removal drops every occurrence. Writes use a temporary file and atomic
replacement where supported, preserving POSIX permissions and resolving a configured symlink
target. `ConfigSuite` verifies field-for-field and enum parity between `Config` / `Access` /
`Mode` and `vscode/schemas/atc-config.schema.json`.

## Configuration reference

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
(DeepSeek's also the default effort), OpenRouter's, TrustedRouter's and vLLM's the context
window. A listed output limit is not taken, since it would be sent with every request and
reserved from the window. A model whose `architecture.output_modalities` has no `text`, such
as TrustedRouter's image and embedding models, is left out. Without `-m` or `model`, a
session starts with the model last chosen with `/model`.

### The preset model catalog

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

Presets are applied lazily and memoized as models leave `ModelCatalog` — by `models`,
`knownModels` and `find` (while `labels` skips preset evaluation for fast Tab completion) —
and never before a provider's list is stored. `~/.atc/model-lists.json` keeps only what the
provider itself said, so correcting the catalog takes effect at once instead of staying
frozen in the list a previous session cached.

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
*Configure providers myself* writes the starter config with every preset and exits;
*Not now* or Esc runs on the built-in starter config, whose providers that need no key (a
ChatGPT sign-in, a signed-in Claude Code or Antigravity CLI) are then the ones in use. `-p` runs never ask, and a
terminal without menus is asked only whether to write the starter config.

The first run and `/providers` → *Add a provider* also offer a custom OpenAI-compatible
(`api` `openai`, Chat Completions) or Anthropic-compatible server (`FirstRun.custom`): a name
that no configured provider or preset has (`ProviderEdits.validateProviderName` prevents
shadowing built-in preset names in both CLI and IDE), a base URL, and a key unless left
empty, then the model list as for a preset. The key goes into a variable of its own,
`NAME_API_KEY`, numbered while that one is bound already, so it replaces no other provider's
key and no key bound before is sent to the new address. A local server such as Ollama is set
up this way.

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

**Reconfiguring and removing providers.** For a provider reached with a key (`api`
`anthropic`, `openai` or `openai-responses`), its `/providers` menu sets or replaces the API
key and changes the base URL, through the same `ModelActions.saveProvider` as the VS Code
detail page. A key is bound in `~/.atc/keys.properties` under the variable the provider
already names; a literal key in the config is replaced by a reference to a new variable. When
a project's `keys.properties` binds that variable too, its value still wins and a warning
says so. A URL on another server asks for a new key, bound to a variable of its own, and a
provider with custom `headers` cannot move to another server (`ProviderChanges.providerUrl`).
The model list is then fetched to show whether the server accepts the change.

*Remove this provider*, or **Remove Provider** on the VS Code detail page, deletes its entry,
with its models and their settings, from every config file in force that names it
(`ModelActions.removeProvider`), after a question naming those files. The extension gets them
from the provider's `configFiles` and hides the button when an older server omits them. It is
refused while one of its models is in use, like turning it off. The key stays
bound, because another provider may share it. ATC cannot see the configs of other projects:
one that adds models to a removed provider is invalid until they are removed as well, so
turning the provider off is the safer choice there.

**Refreshing model information.** `/providers refresh` and the VS Code **Refresh All Models**
button fetch the model lists of enabled providers, including those with a shortlist. The echo
provider and providers with unresolved key references are skipped. `/providers refresh <name>`
and **Refresh Models** on a provider's detail page limit the request to that provider.
The catalog matches configured models by provider model ID and fills missing display names,
context windows, effort levels, and thinking support. Explicit settings take precedence.
Refresh leaves config files and the selected model unchanged.

Availability warnings are session-local. A missing key reference or failed listing marks the
provider and its models unavailable. A successful listing clears the provider warning and checks
configured models by their provider IDs, ignoring case. An absent ID marks just that model.
Disk cache entries alone never establish that a model is absent. An unavailable model remains
selectable because some providers accept requests for IDs that they omit from their lists.

**Efforts.** `reasoning` is the effort a session starts with; `efforts` lists the ones the
model accepts (by default every effort its api knows: `low` to `max` for Anthropic, `none`
to `persistent` for OpenAI; provider-advertised and custom unconventional effort names are
also accepted). `/effort [level]` switches the agent model's effort, and `default`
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
also the window, unless the user named it (see [The terminal](terminal-and-ide.md#the-terminal)).
`false` leaves both alone.

**Auto-reject.** `autoReject` (`null` by default, or an integer `0..86400` seconds) sets the
initial `/auto-reject` timeout for unattended runs: `0` rejects permission requests
immediately without prompting, a positive value rejects unanswered prompts after that many
seconds, and `null` waits indefinitely. A project config may enable or shorten it, never
lengthen or disable it.

## File rules and command patterns

Each file rule has a `path` pattern and may specify `access` (`none|read|write`, with `ro`/`rw`
aliases accepted), `classified`, and `locked`. Patterns follow gitignore-style conventions.
A pattern without `/` matches a path **component** anywhere (`.env`, `*.pem`, `node_modules`).
A relative pattern containing `/` is resolved against the working directory, or the project
directory in a project configuration, and may contain `*`, `**`, `?`, `[…]` or `{a,b}`.
Absolute paths and paths beginning with `~/` remain absolute; `.` denotes the working
directory itself. A rule applies to the matched path **and its entire subtree**. Every
matching rule with an `access` caps the access at that level, so the strictest one wins; no
match means no access, and a project rule grants only inside its project
([Policy algebra](capabilities-and-sandbox.md#policy-algebra)). A path is classified or
locked if any matching rule says so.

`memory` rules follow the same pattern grammar over hierarchical memory keys (`project/...`
and `global/...`; see [Persistent memory](host-memory-and-skills.md#persistent-memory)).

**Classified** content is only observable as `Classified[String]`, and so is a classified
directory's listing (`childrenClassified`/`walkClassified`; `walk`/`grepRecursive`/`find` do
not descend into it). A path named inside it can still be probed: `exists`, `isDirectory` and
`isClassified` answer for it. A plain `write` to a classified path is refused, and so is
`writeClassified` to a non-classified path. **Locked** means no prompt can widen the rule.
`"respectGitignore": true` (the default) additionally hides what git ignores from listings;
that is visibility, not permission, so an ignored file is still readable by name.

`commands` contains patterns matched against the complete command line. `*` is a wildcard,
and a pattern without `*` matches by word prefix (`"git status"` allows `git status --short`
but not `git statusx`). Its working directory and redirected files still need file access
([Host operations](host-memory-and-skills.md#host-operations)), but a pre-approved command
runs with the user's privileges and its own file access is *not* subject to the file rules.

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

`hosts` and `denyHosts` accept both bare hostname globs (`docs.scala-lang.org`, `*.example.com`)
and URL / URL-prefix patterns (`https://github.com/lampepfl/atc`,
`https://raw.githubusercontent.com/lampepfl/atc/*`, `http://localhost:8080/api`, or scheme-less
`github.com/lampepfl/atc`). Only `http`/`https` URLs without embedded credentials (`user@host`)
are accepted, and redirects are not followed. URL patterns match component-by-component (scheme,
normalized host, port, and path) so a host wildcard cannot cross into a path. A scheme-qualified
URL allow pattern pins its scheme and defaults to port `80` (`http`) or `443` (`https`) unless an
explicit `:port` or `:*` is written; an omitted port in `denyHosts` matches any port (so
`"denyHosts": ["http://*"]` blocks plaintext HTTP on every port). Literal URL paths match the
path and its segment-bounded descendants (`/lampepfl/atc` matches `/lampepfl/atc` and
`/lampepfl/atc/...`, never `/lampepfl/atc-evil`), and path globs (`*`, `**`, `?`, `[...]`,
`{a,b}`) use platform-independent case sensitivity (case-sensitive on allow, case-insensitive on
deny). Query strings and fragments are ignored when matching requests and are rejected in patterns.
`denyCommands`, `denyHosts`, and `denyEnv` override every allow rule,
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
`displayName` affects presentation only. Automatic discovery calls `ChatModel.listModels`
once per provider with no configured `models`. Manual refresh starts a new request after
a previous one finishes and shares any request already in progress. The session and
granting catalogs share fetched lists within a configuration snapshot and apply their
own web-search settings. Requests run concurrently on virtual threads because discovery
blocks on HTTP or the Claude Code or Antigravity CLI. HTTP discovery uses
`Providers.ListTimeout` (20 seconds); CLI discovery sends control/ACP requests, each with
a 60-second timeout. `ServerSession` triggers `refresh()` after startup, and `models`
(`/models`) waits up to 30 seconds (`ModelCatalog.ListWait`); providers whose fetch has not
finished continue using their cached list. Manual refresh reports failures by provider name
and preserves the cached list. Error details are logged only under `ATC_DEBUG`.
Lookups and Tab completion (`labels`) never block: they consult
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
name the same `provider/alias` and model id. `Models` exposes `@volatile` configuration and
catalog state updated atomically on reload. `ChatModel.effort` is mutable per client and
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
`maxTokens` and `temperature`.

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
`ChatGPTModel.ClientVersion` follows Codex releases. Like Codex, `ChatGPTModel` translates
Codex's UI effort aliases before sending to `/responses` (`persistent` → `disabled`; `ultra`
→ `max`, or the highest other supported effort), while passing native and custom efforts
verbatim. The preset sends `originator: atc` and `session-id: ${ATC_SESSION}`.

Both CLI-backed adapters (`ClaudeCodeModel` and `AntigravityModel`) extend the shared
`CliSessionModel` base class, which manages session reuse across incremental turns,
`NativeTurn` continuation matching, transcript fallback when history diverges (compaction,
context cut, interrupt, model switch, or resume), cancellation teardown, and MCP tool-call
handshakes. A model may cap each prompt's UTF-8 size (`promptLimit`): `AntigravityModel` does,
because `agy` silently drops the end of a prompt over about 150–190 KB, which in a transcript
is the recent history and the latest message. Over the cap, the transcript leaves out its oldest
entries (with a note of how many) and an over-long latest message is cut in the middle.
`NdjsonTransport` reads and writes the CLI message stream. `McpJson` builds
the shared MCP responses. The field accessors in `SdkJson` let the adapters handle
missing or mistyped JSON fields as `None`.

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
When the CLI exits, its pending and later control requests fail with the last line of its
standard error instead of waiting for the 60-second timeout. One-shot calls run in their own
process without tools. The model list comes from the `initialize` answer, and each model's
context window from `set_model` followed by `get_context_usage` (`rawMaxTokens`); none of
these makes a model request. On Windows, `WindowsExecutable` resolves `claude` from `PATH`
only, so a `claude.exe` in the project cannot run in its place.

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
for everything else. Newer CLIs (e.g. 1.5.29) route every MCP call through a generic
`call_mcp_tool` whose `args` and `rawInput` name the server and tool; it is allowed only when
each of them present names the `atc` server and the same offered tool.

When tools are offered, `AntigravityMcp` starts an in-process Streamable HTTP MCP
server on `127.0.0.1:0` protected by a random 256-bit Bearer token (verified in constant time)
and registers it in `session/new`'s `mcpServers`, which Antigravity exposes eagerly as
`mcp_atc_<tool>` (or behind `call_mcp_tool` in newer CLIs). Each incoming HTTP `tools/call` pauses its response on a
`CompletableFuture` and returns as a `Completion` with that `ToolCall`, and the next `complete`
answers it with the sandbox's `ToolResult`. Thinking (`agent_thought_chunk`), answer text
(`agent_message_chunk`), web search notes (`search_web` tool calls), and per-turn token usage
(normalizing `inputTokens + cachedReadTokens + cachedWriteTokens`) stream from ACP notifications
and `session/prompt` responses. One-shot calls run in their own process without MCP and choose
the model's lowest thinking level when `thinking` is false. `listModels` reads
`configOptions("model")` from `session/new` (falling back to `models.availableModels`) and
queries each model's supported `thought_level` values through `session/set_config_option`
without making a model request; unauthenticated `-32000` errors prompt the user to sign in
with `agy` or `agy acp --login`. On Windows, `WindowsExecutable` resolves `agy` from `PATH`
only.
