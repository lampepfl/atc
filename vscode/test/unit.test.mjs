import assert from 'node:assert/strict';
import { EventEmitter } from 'node:events';
import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import { describe, it } from 'node:test';
import { fileURLToPath } from 'node:url';

import {
  AtcClient,
  DEFAULT_MAX_LINE_CHARS,
  JsonlLineSplitter,
} from '../dist/test-lib/src/atcClient.js';
import { formatCompactTokens, projectSettingsTarget } from '../dist/test-lib/src/format.js';
import {
  isAllowedChatGptLoginUrl,
  isAllowedWebviewCommand,
  isLikelySensitiveFile,
  isPathAllowedForOpen,
  isWithinDirectory,
  sanitizeUiText,
} from '../dist/test-lib/src/hostSecurity.js';
import { buildLaunchSpec, hasApproveAllArg, resolveAtcExecutable } from '../dist/test-lib/src/launcher.js';
import { checkEditorContentAccess } from '../dist/test-lib/src/pathPolicyCore.js';
import { PendingEventQueue } from '../dist/test-lib/src/pendingEventQueue.js';
import { createBackendLifecycle } from '../dist/test-lib/src/starter.js';
import { ComposerController } from '../dist/test-lib/webview/composer.js';
import { dispatchServerEvent } from '../dist/test-lib/webview/events.js';
import { highlightScala, parseDiffStartLine, renderDiffHtml } from '../dist/test-lib/webview/highlight.js';
import { parseMonitorMessage, renderMarkdown, splitMarkdownTail } from '../dist/test-lib/webview/markdown.js';
import {
  networkPrefixSuggestions,
  PromptCardsController,
  validateNetworkDraft,
} from '../dist/test-lib/webview/prompts.js';
import { TimelineController } from '../dist/test-lib/webview/timeline.js';
import { SettingsUiController } from '../dist/test-lib/webview/settingsUi.js';
import { SheetsController } from '../dist/test-lib/webview/sheets.js';
import {
  renderProviderDetailHtml,
  renderProviderFooterHtml,
  renderProvidersListHtml,
} from '../dist/test-lib/webview/settings/providerDetail.js';
import { renderModelQuickListHtml } from '../dist/test-lib/webview/settings/quickPickers.js';
import { renderModelEditorHtml, renderModelsTabListHtml } from '../dist/test-lib/webview/settings/modelEditor.js';
import { renderGeneralTabHtml } from '../dist/test-lib/webview/settings/generalTab.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const extensionPkg = JSON.parse(fs.readFileSync(path.resolve(__dirname, '..', 'package.json'), 'utf8'));
const configSchema = JSON.parse(
  fs.readFileSync(path.resolve(__dirname, '..', 'schemas', 'atc-config.schema.json'), 'utf8')
);

describe('package.json manifest and schema invariants', () => {
  it('declares untrustedWorkspaces unsupported and machine-scopes launch settings', () => {
    assert.equal(extensionPkg.capabilities?.untrustedWorkspaces?.supported, false);
    const props = extensionPkg.contributes?.configuration?.properties ?? {};
    for (const key of ['atc.executablePath', 'atc.configPath', 'atc.extraArgs', 'atc.jvmMaxHeap', 'atc.useCheckoutLauncher']) {
      assert.equal(props[key]?.scope, 'machine', `Expected ${key} to have scope: "machine"`);
    }
    assert.equal(props['atc.useCheckoutLauncher']?.default, false);
  });

  it('has unique view/title menu group slots and allows ro/rw access aliases in config schema', () => {
    const viewTitle = extensionPkg.contributes?.menus?.['view/title'] ?? [];
    const groups = viewTitle.map((item) => item.group).filter(Boolean);
    assert.equal(new Set(groups).size, groups.length, `Duplicate view/title menu groups: ${groups.join(', ')}`);

    const fileAccessEnum = configSchema.definitions?.fileRule?.properties?.access?.enum ?? [];
    const memAccessEnum = configSchema.definitions?.memoryRule?.properties?.access?.enum ?? [];
    for (const alias of ['none', 'read', 'ro', 'write', 'rw', null]) {
      assert.ok(fileAccessEnum.includes(alias), `fileRule.access should allow ${String(alias)}`);
      assert.ok(memAccessEnum.includes(alias), `memoryRule.access should allow ${String(alias)}`);
    }
  });

  it('meets Visual Studio Marketplace publishing metadata and workflow invariants', () => {
    const vscodeDir = path.resolve(__dirname, '..');
    const repoRoot = path.resolve(vscodeDir, '..');

    assert.match(extensionPkg.publisher ?? '', /^[a-z0-9][a-z0-9-]*$/i);
    assert.match(extensionPkg.icon ?? '', /\.png$/i, 'Marketplace icon must be a PNG file');
    assert.ok(fs.existsSync(path.join(vscodeDir, extensionPkg.icon)), 'Marketplace icon file must exist');
    assert.ok(fs.existsSync(path.join(vscodeDir, 'LICENSE')), 'LICENSE must exist for VSIX packaging');
    assert.ok(fs.existsSync(path.join(vscodeDir, 'CHANGELOG.md')), 'CHANGELOG.md must exist for Marketplace');

    const readme = fs.readFileSync(path.join(vscodeDir, 'README.md'), 'utf8');
    assert.doesNotMatch(readme, /\]\(\.\.\//, 'vscode/README.md must not contain parent-relative links that break on Marketplace');

    const buildMill = fs.readFileSync(path.join(repoRoot, 'build.mill'), 'utf8');
    const atcVersion = buildMill.match(/val\s+atc\s*=\s*"([^"]+)"/)?.[1];
    assert.equal(extensionPkg.version, atcVersion, 'vscode/package.json version must match Versions.atc in build.mill');

    const lockfile = JSON.parse(fs.readFileSync(path.join(vscodeDir, 'package-lock.json'), 'utf8'));
    const vsceVersion = lockfile.packages?.['node_modules/@vscode/vsce']?.version;
    assert.ok(vsceVersion, 'package-lock.json must record @vscode/vsce version');

    const workflow = fs.readFileSync(path.join(repoRoot, '.github', 'workflows', 'scala.yml'), 'utf8');
    assert.match(workflow, /publish-vscode-marketplace:/);
    assert.match(workflow, /environment:\s*vscode-marketplace/);
    assert.match(workflow, /id-token:\s*write/);
    assert.match(workflow, new RegExp(`@vscode/vsce@${vsceVersion.replace(/\./g, '\\.')}`));
    assert.match(workflow, /--oidc/);
  });
});

describe('format helpers', () => {
  it('formats token counts compactly across thresholds', () => {
    assert.equal(formatCompactTokens(0), '0');
    assert.equal(formatCompactTokens(999), '999');
    assert.equal(formatCompactTokens(1_000), '1k');
    assert.equal(formatCompactTokens(1_500), '1.5k');
    assert.equal(formatCompactTokens(200_000), '200k');
    assert.equal(formatCompactTokens(999_950), '1M');
    assert.equal(formatCompactTokens(1_250_000), '1.3M');
  });
});

describe('JsonlLineSplitter and AtcClient protocol handling', () => {
  it('defaults to 64 MiB max line length matching ServerTransport', () => {
    assert.equal(DEFAULT_MAX_LINE_CHARS, 64 * 1024 * 1024);
  });

  it('handles chunked UTF-8 lines, CRLF endings, and trailing buffer flush', () => {
    const splitter = new JsonlLineSplitter();
    assert.deepEqual(splitter.push('{"type":"sta'), []);
    assert.deepEqual(splitter.push('rt"}\r\n{"type":"delta","text":"hi"}\n\n{"type":"en'), [
      '{"type":"start"}',
      '{"type":"delta","text":"hi"}',
    ]);
    assert.deepEqual(splitter.flush(), ['{"type":"en']);
  });

  it('drops oversized unterminated lines and resumes framing subsequent lines', () => {
    const overflows = [];
    const splitter = new JsonlLineSplitter(32, (dropped) => overflows.push(dropped));
    assert.deepEqual(splitter.push('x'.repeat(25)), []);
    assert.deepEqual(splitter.push('y'.repeat(25) + '\n{"type":"ok"}\n'), ['{"type":"ok"}']);
    assert.deepEqual(overflows, [50]);
  });

  it('bounds incomplete lines, reports the entire discarded length and recovers across chunks', () => {
    const overflows = [];
    const splitter = new JsonlLineSplitter(4, (n) => overflows.push(n));
    assert.deepEqual(splitter.push('1234\nabc'), ['1234']);
    assert.deepEqual(splitter.push('def'), []);
    assert.deepEqual(splitter.push('gh\nok\r\n12345\n123456'), ['ok']);
    assert.deepEqual(splitter.flush(), []);
    assert.deepEqual(splitter.flush(), []);
    assert.deepEqual(overflows, [8, 5, 6]);
    assert.deepEqual(splitter.push('next\n'), ['next']);
  });

  it('stops child process on protocol version mismatch and preserves error status', async () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-proto-mismatch-'));
    const fakeScript = path.join(tmp, 'fake-atc.js');
    fs.writeFileSync(
      fakeScript,
      `console.log(JSON.stringify({ type: 'ready', protocolVersion: 99, version: '9.9.9', cwd: '.', state: { model: {} } }));
setInterval(() => {}, 1000);
`,
      'utf8'
    );
    const wrapper =
      process.platform === 'win32'
        ? path.join(tmp, 'fake-atc.cmd')
        : path.join(tmp, 'fake-atc');
    if (process.platform === 'win32') {
      fs.writeFileSync(wrapper, `@echo off\r\n"${process.execPath}" "${fakeScript}"\r\n`);
    } else {
      fs.writeFileSync(wrapper, `#!/bin/sh\nexec "${process.execPath}" "${fakeScript}"\n`, { mode: 0o755 });
    }

    const client = new AtcClient();
    const statuses = [];
    client.on('status', (status, msg) => statuses.push({ status, msg }));
    try {
      const exitPromise = new Promise((resolve) => client.once('exit', () => resolve()));
      client.start({ executablePath: wrapper, workspaceRoot: tmp });
      await exitPromise;
      assert.equal(client.isRunning, false);
      assert.equal(client.status, 'error');
      assert.ok(statuses.some((s) => s.status === 'error' && /protocol v99/i.test(s.msg ?? '')));
    } finally {
      await client.stop();
      fs.rmSync(tmp, { recursive: true, force: true });
    }
  });

  it('accepts memory permission/grant events and ignores out-of-order state revisions', async () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-proto-mem-'));
    const fakeScript = path.join(tmp, 'fake-mem.js');
    const makeState = (revision, busy) => ({
      type: 'state',
      revision,
      mode: 'full',
      modeDescription: 'full',
      model: { ref: 'echo', label: 'echo', description: 'echo', modelId: 'echo', webSearch: false, effort: 'default', efforts: [] },
      classifiedModel: null,
      models: [],
      classifiedModels: [],
      context: { tokens: 0 },
      usage: { input: 0, output: 0, cacheRead: 0, toolCalls: 0 },
      todos: [],
      task: { goal: '', constraints: [], completed: [], remaining: [] },
      sessionGrants: [{ index: 1, description: 'memory project/notes (read)', kind: 'memory', target: 'project/notes', access: 'read' }],
      processes: { count: 0, ids: [], summary: '' },
      monitors: { count: 0, ids: [], summary: '' },
      skills: [],
      commands: [],
      conventions: [],
      cwdReadable: true,
      projectConfigExists: true,
      hasAutoSave: false,
      busy,
      title: '',
      approveAll: false,
      policySummary: '',
      policy: {
        fileRules: [],
        classifiedPatterns: [],
        memoryRules: [{ pattern: 'project/notes', access: 'read', classified: false, locked: false, projectScoped: true }],
        classifiedMemoryPatterns: ['global/secrets/**'],
        commands: [],
        denyCommands: [],
        hosts: [],
        denyHosts: [],
        denyEnvironment: [],
        openScopes: 0,
      },
    });
    fs.writeFileSync(
      fakeScript,
      `console.log(JSON.stringify({ type: 'ready', protocolVersion: 1, version: '0.3.0', cwd: '.', state: ${JSON.stringify(makeState(5, false))} }));
console.log(JSON.stringify(${JSON.stringify(makeState(3, true))}));
console.log(JSON.stringify({ type: 'permission_request', id: 'p1', kind: 'memory', title: 'Memory access', reason: 'read notes', details: [], saveTarget: null, memory: { namespace: 'project/notes', access: 'read', current: 'none', alsoChanges: [] } }));
process.exit(0);
`,
      'utf8'
    );
    const wrapper = process.platform === 'win32' ? path.join(tmp, 'fake-mem.cmd') : path.join(tmp, 'fake-mem');
    if (process.platform === 'win32') {
      fs.writeFileSync(wrapper, `@echo off\r\n"${process.execPath}" "${fakeScript}"\r\n`);
    } else {
      fs.writeFileSync(wrapper, `#!/bin/sh\nexec "${process.execPath}" "${fakeScript}"\n`, { mode: 0o755 });
    }

    const client = new AtcClient();
    const events = [];
    const stateRevisions = [];
    client.on('event', (ev) => events.push(ev));
    client.on('state', (s) => stateRevisions.push({ revision: s.revision, busy: s.busy }));
    try {
      const exitPromise = new Promise((resolve) => client.once('exit', () => resolve()));
      client.start({ executablePath: wrapper, workspaceRoot: tmp });
      await exitPromise;
      // Revision 3 (busy=true) must be ignored because revision 5 already arrived.
      assert.deepEqual(stateRevisions, [{ revision: 5, busy: false }]);
      const ready = events.find((e) => e.type === 'ready');
      assert.equal(ready?.state.sessionGrants[0]?.kind, 'memory');
      assert.equal(ready?.state.policy?.memoryRules?.[0]?.pattern, 'project/notes');
      assert.deepEqual(ready?.state.policy?.classifiedMemoryPatterns, ['global/secrets/**']);
      const perm = events.find((e) => e.type === 'permission_request');
      assert.equal(perm?.kind, 'memory');
      assert.equal(perm?.memory?.namespace, 'project/notes');
    } finally {
      await client.stop();
      fs.rmSync(tmp, { recursive: true, force: true });
    }
  });
});

describe('launcher', () => {
  it('builds java -jar spec filtering default -Xmx, respecting ATC_JAVA_OPTS and Java versioned flags', () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-launcher-'));
    try {
      const jar = path.join(tmp, 'atc.jar');
      const libJar = path.join(tmp, 'atc-lib.jar');
      fs.writeFileSync(jar, '');
      fs.writeFileSync(libJar, '');

      const spec24 = buildLaunchSpec({
        executablePath: jar,
        workspaceRoot: tmp,
        model: 'echo',
        mode: 'local',
        jvmMaxHeap: '4g',
        javaMajorVersion: 24,
        env: { ATC_JAVA_OPTS: '-Dfoo=bar -XX:+UseZGC' },
      });

      assert.equal(spec24.command, 'java');
      assert.ok(spec24.args.includes('-Xmx4g'));
      assert.ok(!spec24.args.includes('-Xmx2g'), 'Default -Xmx2g must be filtered out when jvmMaxHeap is set');
      assert.ok(spec24.args.includes('--sun-misc-unsafe-memory-access=allow'));
      assert.ok(spec24.args.includes('--enable-native-access=ALL-UNNAMED'));
      assert.ok(spec24.args.includes('-Dfoo=bar'));
      assert.ok(spec24.args.indexOf('-XX:+UseZGC') < spec24.args.indexOf('-Xmx4g'), 'jvmMaxHeap should override ATC_JAVA_OPTS');
      assert.ok(spec24.args.includes(`-Datc.lib.classpath=${libJar}`));
      assert.ok(spec24.args.includes('--ide'));
      assert.ok(spec24.args.includes('-m'));
      assert.ok(spec24.args.includes('echo'));
      assert.ok(spec24.args.includes('--mode'));
      assert.ok(spec24.args.includes('local'));
      assert.equal(spec24.env.ATC_CHECK_UPDATES, '0');

      const spec21 = buildLaunchSpec({
        executablePath: jar,
        workspaceRoot: tmp,
        javaMajorVersion: 21,
      });
      assert.ok(spec21.args.includes('-Xmx2g'));
      assert.ok(!spec21.args.includes('--sun-misc-unsafe-memory-access=allow'));
      assert.ok(!spec21.args.includes('--enable-native-access=ALL-UNNAMED'));

      const spec23 = buildLaunchSpec({
        executablePath: jar,
        workspaceRoot: tmp,
        javaMajorVersion: 23,
      });
      assert.ok(spec23.args.includes('--sun-misc-unsafe-memory-access=allow'));
      assert.ok(!spec23.args.includes('--enable-native-access=ALL-UNNAMED'));
    } finally {
      fs.rmSync(tmp, { recursive: true, force: true });
    }
  });

  it('rejects invalid jvmMaxHeap values and shell metacharacters in model/mode', () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-validate-'));
    try {
      const jar = path.join(tmp, 'atc.jar');
      fs.writeFileSync(jar, '');

      for (const badHeap of ['4g; calc', 'abc', '-Xmx', '2tb']) {
        assert.throws(
          () => buildLaunchSpec({ executablePath: jar, workspaceRoot: tmp, jvmMaxHeap: badHeap, javaMajorVersion: 21 }),
          /Invalid atc\.jvmMaxHeap/
        );
      }

      for (const badModel of ['echo&calc', 'echo|whoami', 'echo%PATH%', 'echo\n--approve-all']) {
        assert.throws(
          () => buildLaunchSpec({ executablePath: jar, workspaceRoot: tmp, model: badModel, javaMajorVersion: 21 }),
          /Invalid atc\.model/
        );
      }

      assert.throws(
        () => buildLaunchSpec({ executablePath: jar, workspaceRoot: tmp, mode: 'local&dir', javaMajorVersion: 21 }),
        /Invalid atc\.mode/
      );
    } finally {
      fs.rmSync(tmp, { recursive: true, force: true });
    }
  });

  it('ignores workspace checkout start.sh unless useCheckoutLauncher is explicitly enabled', () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-checkout-'));
    const binDir = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-bin-'));
    try {
      fs.writeFileSync(path.join(tmp, 'build.mill'), '');
      fs.writeFileSync(path.join(tmp, 'start.sh'), '#!/bin/sh\n', { mode: 0o755 });
      fs.mkdirSync(path.join(tmp, 'out', 'dist.dest'), { recursive: true });
      fs.writeFileSync(path.join(tmp, 'out', 'dist.dest', 'atc.jar'), '');
      fs.writeFileSync(path.join(tmp, 'out', 'dist.dest', 'atc-lib.jar'), '');

      const installedAtc = path.join(binDir, 'atc');
      fs.writeFileSync(installedAtc, '#!/bin/sh\n', { mode: 0o755 });

      const defaultFound = resolveAtcExecutable({
        workspaceRoot: tmp,
        platform: 'darwin',
        env: { PATH: binDir },
      });
      assert.equal(defaultFound, installedAtc);

      const optInFound = resolveAtcExecutable({
        workspaceRoot: tmp,
        useCheckoutLauncher: true,
        platform: 'darwin',
        env: { PATH: binDir },
      });
      assert.equal(optInFound, path.join(tmp, 'start.sh'));

      const spec = buildLaunchSpec({
        workspaceRoot: tmp,
        useCheckoutLauncher: true,
        platform: 'darwin',
        env: { PATH: binDir },
      });
      assert.equal(spec.command, path.join(tmp, 'start.sh'));
      assert.equal(spec.env.ATC_SKIP_BUILD, '1');
    } finally {
      fs.rmSync(tmp, { recursive: true, force: true });
      fs.rmSync(binDir, { recursive: true, force: true });
    }
  });

  it('on win32 prefers .ps1 over .cmd, quotes standalone .cmd safely via cmd.exe, and blocks cmd metacharacters', () => {
    const binDir = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-win-bin-'));
    const cmdOnlyDir = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-win cmd-'));
    try {
      fs.writeFileSync(path.join(binDir, 'atc'), '#!/bin/sh\n');
      fs.writeFileSync(path.join(binDir, 'atc.cmd'), '@echo off\r\n');
      fs.writeFileSync(path.join(binDir, 'atc.ps1'), 'Write-Output hi\r\n');

      const found = resolveAtcExecutable({
        workspaceRoot: binDir,
        platform: 'win32',
        env: { PATH: binDir },
      });
      assert.equal(found, path.join(binDir, 'atc.ps1'));

      // Even if executablePath points directly at atc.cmd, prefer sibling atc.ps1 when present.
      const siblingSpec = buildLaunchSpec({
        executablePath: path.join(binDir, 'atc.cmd'),
        workspaceRoot: binDir,
        platform: 'win32',
        env: { PATH: '' },
      });
      assert.equal(siblingSpec.command, 'powershell.exe');
      assert.ok(siblingSpec.args.includes(path.join(binDir, 'atc.ps1')));

      // When only .cmd exists, wrap with cmd.exe /d /s /c + quoted command line + windowsVerbatimArguments.
      const cmdFile = path.join(cmdOnlyDir, 'atc.cmd');
      fs.writeFileSync(cmdFile, '@echo off\r\n');
      const cmdSpec = buildLaunchSpec({
        executablePath: cmdFile,
        workspaceRoot: cmdOnlyDir,
        platform: 'win32',
        env: { PATH: '' },
      });
      assert.equal(cmdSpec.command, 'cmd.exe');
      assert.equal(cmdSpec.windowsVerbatimArguments, true);
      assert.deepEqual(cmdSpec.args.slice(0, 3), ['/d', '/s', '/c']);
      assert.ok(cmdSpec.args[3].startsWith('"') && cmdSpec.args[3].endsWith('"'));
      assert.ok(cmdSpec.args[3].includes(`"${cmdFile}"`), cmdSpec.args[3]);
      assert.ok(cmdSpec.args[3].includes(`"${cmdOnlyDir}"`), cmdSpec.args[3]);

      // Reject shell metacharacters in workspace paths or extraArgs when falling back to .cmd.
      assert.throws(
        () =>
          buildLaunchSpec({
            executablePath: cmdFile,
            workspaceRoot: cmdOnlyDir,
            extraArgs: ['--foo', 'bar&calc'],
            platform: 'win32',
            env: { PATH: '' },
          }),
        /metacharacters/
      );
    } finally {
      fs.rmSync(binDir, { recursive: true, force: true });
      fs.rmSync(cmdOnlyDir, { recursive: true, force: true });
    }
  });

  it('detects --approve-all in extraArgs', () => {
    assert.equal(hasApproveAllArg(['--mode', 'local']), false);
    assert.equal(hasApproveAllArg(['--approve-all']), true);
    assert.equal(hasApproveAllArg([' --approve-all ']), true);
  });
});

describe('createBackendLifecycle', () => {
  it('restarts cleanly after first launch and recovers after a failed launch', async () => {
    let running = false;
    let startCount = 0;
    let stopCount = 0;
    let shouldFail = true;

    const fakeClient = {
      get isRunning() {
        return running;
      },
      start(opts) {
        startCount++;
        if (shouldFail) {
          throw new Error('binary not found');
        }
        running = true;
        return { command: 'atc', args: ['--ide'], cwd: opts.workspaceRoot, env: {}, description: 'atc' };
      },
      async stop() {
        stopCount++;
        running = false;
      },
    };

    const errors = [];
    const lifecycle = createBackendLifecycle({
      client: fakeClient,
      resolveLaunchOptions: async () => ({ workspaceRoot: '/tmp/ws' }),
      confirmApproveAll: async () => true,
      onLaunchError: (msg) => errors.push(msg),
    });

    await assert.rejects(() => lifecycle.ensureStarted(), /binary not found/);
    assert.equal(startCount, 1);
    assert.equal(errors.length, 1);

    shouldFail = false;
    await lifecycle.ensureStarted();
    assert.equal(startCount, 2);
    assert.equal(running, true);

    await lifecycle.restart();
    assert.equal(stopCount, 1);
    assert.equal(startCount, 3);
    assert.equal(running, true);
  });

  it('requires confirmation before launching with --approve-all', async () => {
    let startCount = 0;
    let confirmed = false;
    const lifecycle = createBackendLifecycle({
      client: {
        isRunning: false,
        start(opts) {
          startCount++;
          return { command: 'atc', args: [], cwd: opts.workspaceRoot, env: {}, description: 'atc' };
        },
        async stop() {},
      },
      resolveLaunchOptions: async () => ({ workspaceRoot: '/tmp/ws', extraArgs: ['--approve-all'] }),
      confirmApproveAll: async () => confirmed,
    });

    await lifecycle.ensureStarted();
    assert.equal(startCount, 0);

    confirmed = true;
    await lifecycle.ensureStarted();
    assert.equal(startCount, 1);
  });
});

describe('composer drafts and completions', () => {
  function fixture(value) {
    const input = {
      value, selectionStart: value.length, style: {}, focus() {}, removeAttribute() {}, setAttribute() {},
      setRangeText(text, start, end) {
        this.value = this.value.slice(0, start) + text + this.value.slice(end);
        this.selectionStart = start + text.length;
      },
    };
    const popupMenu = { classList: { add() {}, remove() {} }, children: [] };
    const commands = ['/model', '/models', '/mode'].map((name) => ({
      name, usage: name, help: '', aliases: [], isSkill: false,
    }));
    const notices = [];
    const composer = Object.assign(Object.create(ComposerController.prototype), {
      dom: { promptInput: input, popupMenu },
      host: {
        getState: () => ({ commands }), setActiveSheet() {},
        appendNotice: (_, text) => notices.push(text),
      },
      images: { toInputs: () => [] },
      closePlusMenu() {}, syncPlaceholderAndSuggestion() {}, syncComposerButtons() {},
    });
    return { input, composer, notices };
  }

  it('prefers an exact command and inserts from the menu without replacing a draft', () => {
    const { input, composer } = fixture('/mode');
    composer.updateSlashPopup();
    composer.acceptPopupCandidate(composer.popupIndex);
    assert.equal(input.value, '/mode ');
    input.value = 'preserve my draft';
    composer.updateSlashPopup(true);
    composer.acceptPopupCandidate(0);
    assert.equal(input.value, '/model preserve my draft');
  });

  it('keeps the caret next to a completed file in the middle of a draft', () => {
    const { input, composer } = fixture('read @src next');
    input.selectionStart = 9;
    composer.popupKind = 'file';
    composer.popupRange = { start: 5, end: 9 };
    composer.lastFileSearchQuery = 'src';
    composer.handleFileMatches('s', [{ relativePath: 'wrong' }]);
    composer.handleFileMatches('src', [{ relativePath: 'src/lib.ts', label: 'lib.ts' }]);
    composer.acceptPopupCandidate(0);
    assert.equal(input.value, 'read `src/lib.ts` next');
    assert.equal(input.selectionStart, 'read `src/lib.ts`'.length);
  });

  it('keeps a command typed while busy and restores returned text and images ahead of the draft', () => {
    const { input, composer, notices } = fixture('/compact keep decisions');
    composer.isBusy = true;
    composer.submitComposer();
    assert.equal(notices.length, 1);
    assert.equal(input.value, '/compact keep decisions');
    const images = [];
    composer.addPendingImage = (image) => images.push(image);
    const dataUri = 'data:image/png;base64,AAAA';
    dispatchServerEvent({
      type: 'input_returned', text: 'see attached', images: [{ label: 'a.png', mediaType: 'image/png', dataUri }],
    }, { composer });
    assert.equal(input.value, 'see attached\n/compact keep decisions');
    assert.deepEqual(images, [{ label: 'a.png', mediaType: 'image/png', data: dataUri }]);
  });
});

describe('streaming speed above the composer', () => {
  it('keeps the latest sample across deltas and clears it on pauses, completion and disconnect', () => {
    const original = globalThis.window;
    let expire;
    globalThis.window = {
      setTimeout(callback) { expire = callback; return 1; },
      clearTimeout() { expire = undefined; },
    };
    const classes = new Set(['hidden']);
    const streamSpeed = { classList: { add: (c) => classes.add(c), remove: (c) => classes.delete(c) } };
    const composer = Object.assign(Object.create(ComposerController.prototype), {
      dom: { streamSpeed },
      syncPlaceholderAndSuggestion() {},
      syncComposerButtons() {},
    });
    const timeline = {
      appendThinkingDelta() {}, finishThinking() {}, appendAssistantDelta() {}, appendNote() {}, finishAssistantStep() {},
    };
    const send = (event) => dispatchServerEvent(event, { composer, timeline, setLiveStatus() {} });
    try {
      send({ type: 'delta', text: 'first' });
      assert.ok(classes.has('hidden'));
      send({ type: 'thinking', delta: 'reasoning', tokensPerSecond: 120 });
      send({ type: 'note', text: '' });
      send({ type: 'delta', text: 'answer' });
      assert.ok(!classes.has('hidden'));
      assert.equal(streamSpeed.textContent, '120 tok/s');
      const sample = { type: 'delta', text: 'more', tokensPerSecond: 95 };
      send(sample);
      assert.equal(streamSpeed.textContent, '95 tok/s');
      expire();
      assert.ok(classes.has('hidden'));
      send(sample);
      send({ type: 'note', text: 'web search' });
      assert.ok(classes.has('hidden'));
      send(sample);
      send({ type: 'assistant_end' });
      assert.ok(classes.has('hidden'));
      assert.equal(expire, undefined);
      send(sample);
      composer.setBusy(false);
      assert.ok(classes.has('hidden'));
    } finally {
      globalThis.window = original;
    }
  });
});

describe('restored session', () => {
  it('renders completed messages without artificial timestamps and pairs tool results within each turn', () => {
    const timeline = new TimelineController({ addEventListener() {} }, {}, {});
    const seen = [];
    timeline.clearTimeline = timeline.scrollToBottomNow = () => {};
    timeline.appendUserMessage = (text, _tag, _images, _labels, time) => seen.push([text, time]);
    timeline.appendAssistantDelta = (text, time) => seen.push([text, time]);
    timeline.finishAssistantStep = () => seen.push('end');
    timeline.startToolStep = (_, name, code, texts) => seen.push([name, code, texts]);
    timeline.finishToolStep = (ok, _, output) => seen.push([ok, output]);
    const turn = (id, isError, texts) => [
      { role: 'user', text: 'question ' + id },
      { role: 'assistant', text: 'reply ' + id, calls: [{ id: 'reused', name: 'run_scala', code: id, texts }] },
      { role: 'tools', results: [{ callId: 'reused', output: 'result ' + id, isError }] },
    ];
    const texts = [{ name: 'file', chars: 12 }];
    timeline.renderRestoredHistory([
      ...turn('a', false, texts),
      { role: 'continuation', text: 'Internal provider instruction' },
      ...turn('b', true),
    ]);
    assert.deepEqual(seen, [
      ['question a', ''], ['reply a', ''], 'end', ['run_scala', 'a', texts], [true, 'result a'],
      ['question b', ''], ['reply b', ''], 'end', ['run_scala', 'b', []], [false, 'result b'],
    ]);
  });

  it('displays task notes with or without a checklist and clears stale state', () => {
    const dom = { todosChip: { classList: { add() {}, remove() {} }, dataset: {} }, todosProgress: {}, todosList: {} };
    const render = SheetsController.prototype.renderTodos.bind({ dom, host: { syncTrayVisibility() {} } });
    const notes = { goal: '<check>', constraints: ['offline'], completed: ['review'], remaining: ['tests'] };
    render([], notes);
    assert.equal(dom.todosChip.innerHTML, 'Task notes');
    assert.match(dom.todosList.innerHTML, /&lt;check&gt;/);
    render([{ status: 'Done', text: 'first item' }], notes);
    assert.equal(dom.todosProgress.textContent, '1/1');
    assert.match(dom.todosList.innerHTML, /first item.*offline.*review.*tests/s);
    render([], { goal: '', constraints: [], completed: [], remaining: [] });
    assert.equal(dom.todosList.innerHTML, '');
    assert.equal(dom.todosProgress.textContent, '');
  });
});

describe('project settings scope', () => {
  it('uses an enclosing config with older servers and honors explicit availability from newer ones', () => {
    const parent = '~/project/.atc/config.json';
    const nested = { projectConfigExists: false, parentProjectConfig: parent };
    assert.equal(projectSettingsTarget(nested), parent);
    assert.equal(projectSettingsTarget({ projectConfigExists: true }), '.atc/config.json');
    assert.equal(projectSettingsTarget({ projectConfigExists: false }), undefined);
    // The home directory and a keys-only project have no separate project config.
    assert.equal(projectSettingsTarget({ projectConfigExists: true, projectScopeAvailable: false }), undefined);
    assert.equal(projectSettingsTarget({ ...nested, projectScopeAvailable: false }), undefined);
  });

  it('retains Project for model and effort changes when the workspace is a project subfolder', () => {
    const element = () => ({
      addEventListener(name, fn) { this[name] = fn; },
      classList: { contains: () => true, toggle() {}, add() {}, remove() {} },
      querySelectorAll: () => [],
    });
    const els = Object.fromEntries([
      'configPanel', 'configBody', 'configFooter', 'onboardingView', 'timeline', 'dockWrap',
      'modelPanel', 'modelBody', 'effortPanel', 'effortBody',
    ].map((name) => [name, element()]));
    const sent = [];
    const settings = new SettingsUiController(els, {
      sendAtc: (message) => sent.push(message),
      getConnectionInfo: () => ({}),
      closeSheets() {},
    });
    settings.setState({
      projectConfigExists: false, parentProjectConfig: '~/a&b/.atc/config.json', projectScopeAvailable: true,
      settings: {}, sessionGrants: [], mode: 'full', model: { ref: 'echo/one', label: 'one', efforts: ['high'] }, models: [],
    });
    settings.renderConfigSheet();
    assert.match(els.configBody.innerHTML, /data-cfg-scope="project"\s+data-tip="Save to ~\/a&amp;b/);
    settings.setTab('models');
    settings.renderEffortQuickSheet();
    for (const el of [els.configBody, els.effortBody]) {
      assert.match(el.innerHTML, /aria-checked="true"[^>]*data-effort-scope="project"\s+data-tip=/);
    }
    const click = (selector, dataset) => ({ target: { closest: (s) => s === selector ? { dataset } : null } });
    els.effortBody.click(click('[data-pick-effort]', { pickEffort: 'high' }));
    els.configPanel.click(click('[data-models-tab-pick]', { modelsTabPick: 'echo/two' }));
    assert.deepEqual(sent, [
      { type: 'set_effort', effort: 'high', scope: 'project' },
      { type: 'set_model', model: 'echo/two', scope: 'project' },
    ]);
  });
});

describe('startup preference', () => {
  it('keeps the welcome page through notices and empty restores, then resets it on a new session', () => {
    const original = globalThis.document;
    const classes = new Set();
    const welcome = { classList: { add: (c) => classes.add(c), remove: (c) => classes.delete(c) } };
    const root = {
      children: [welcome],
      addEventListener() {},
      appendChild(child) { this.children.push(child); },
    };
    const timeline = new TimelineController(root, welcome, { expireTurnPrompts() {} });
    timeline.scheduleScroll = timeline.scrollToBottomNow = () => {};
    globalThis.document = {
      createElement: () => ({ appendChild() {}, remove() { root.children.splice(root.children.indexOf(this), 1); } }),
    };
    try {
      timeline.appendNotice('info', 'Ready');
      assert.ok(!classes.has('hidden'));
      timeline.renderRestoredHistory([{ role: 'user', text: 'Previous request' }]);
      assert.ok(classes.has('hidden'));
      timeline.clearTimeline();
      timeline.appendNotice('success', 'New session');
      assert.ok(!classes.has('hidden'));
      timeline.appendUserMessage('Hello');
      assert.ok(classes.has('hidden'));
      timeline.renderRestoredHistory([]);
      assert.deepEqual(root.children, [welcome]);
      assert.ok(!classes.has('hidden'));
    } finally {
      if (original === undefined) delete globalThis.document;
      else globalThis.document = original;
    }
  });

  it('puts the checkbox below both startup actions and sends it with the chosen answer', () => {
    const sent = [];
    const mounted = [];
    const prompts = new PromptCardsController({}, {
      isOnboardingVisible: () => false,
      getConnectionStatus: () => 'ready',
      mountInRailOrTimeline: (card) => mounted.push(card),
      sendAtc: (message) => sent.push(message),
    });
    const question = { type: 'ask_request', question: 'Continue?', multiple: false, options: ['Resume', 'Fresh'] };
    const original = globalThis.document;
    globalThis.document = {
      createElement: (tag) => ({
        tag, children: [], checked: false, classList: { add() {} }, remove() { this.removed = true; }, querySelector: () => null,
        appendChild(child) { this.children.push(child); },
        append(...children) { this.children.push(...children); },
        addEventListener(name, fn) { this[name] = fn; },
      }),
    };
    const elements = (root) => [root, ...root.children.filter((c) => c.tag).flatMap(elements)];
    try {
      for (const remember of [false, true]) {
        const id = String(remember);
        prompts.renderAskCard({ ...question, id, startupRememberLabel: "Don't ask again" });
        const card = mounted.pop();
        const controls = elements(card);
        assert.ok(!controls.some((c) => c.tag === 'textarea'));
        const buttons = controls.filter((c) => c.tag === 'button');
        assert.equal(buttons.length, 2);
        const checkbox = controls.find((c) => c.type === 'checkbox');
        assert.ok(controls.indexOf(checkbox) > controls.indexOf(buttons[1]));
        assert.equal(checkbox.checked, false);
        checkbox.checked = remember;
        const choice = remember ? 0 : 1;
        buttons[choice].click();
        assert.equal(card.removed, true);
        assert.deepEqual(sent.pop(), { type: 'ask_response', id, answer: question.options[choice], remember });
      }
      prompts.renderAskCard({ ...question, id: 'ordinary' });
      const ordinary = elements(mounted.pop());
      assert.ok(ordinary.some((c) => c.tag === 'textarea'));
      assert.ok(!ordinary.some((c) => c.type === 'checkbox'));
      prompts.expirePromptCard('ordinary', 'Cancelled');
      ordinary.find((c) => c.className === 'ask-option-btn').click();
      assert.deepEqual(sent, []);

      const budget = { type: 'continue_request', id: 'budget', used: 3, budget: 5 };
      prompts.renderContinueCard(budget);
      prompts.renderContinueCard(budget);
      assert.equal(mounted.length, 1);
      const buttons = elements(mounted.pop()).filter((c) => c.tag === 'button');
      buttons[1].click();
      buttons[0].click();
      assert.deepEqual(sent, [{ type: 'continue_response', id: 'budget', allow: false }]);
    } finally {
      if (original === undefined) delete globalThis.document;
      else globalThis.document = original;
    }
  });

  it('shows the three startup choices and only enables editing for persistent scopes', () => {
    const spec = { key: 'startup', help: 'On next launch', kind: 'select', choices: ['resume', 'fresh', 'ask'] };
    const render = (configScope, startup = 'ask') => renderGeneralTabHtml({
      state: { settings: { startup }, settingSpecs: [spec], sessionGrants: [], mode: 'full', projectConfigExists: true },
      configScope,
      connectionInfo: { status: 'ready', launchInfo: '' },
    }).bodyHtml;
    assert.match(render('session'), /data-config-select="startup" disabled/);
    assert.match(render('session'), /Choose Project or Global/);
    for (const scope of ['project', 'global']) {
      const html = render(scope);
      assert.match(html, /On startup/);
      assert.doesNotMatch(html, /data-config-select="startup" disabled/);
      assert.match(html, /value="ask" selected/);
      for (const choice of spec.choices) assert.match(render(scope, choice), new RegExp(`value="${choice}" selected`));
    }
  });
});

describe('provider removal', () => {
  const provider = {
    name: 'gateway', api: 'openai', canonicalApi: 'openai', enabled: true, keyVariable: 'GATEWAY_KEY', keyBound: true,
    requiresKey: true, isChatGPT: false, inUse: false, offeredSummary: '1 model on', hasExplicitModels: true,
    models: [{ alias: 'm', modelId: 'm', enabled: true }], configFiles: ['~/.atc/config.json', '~/a&b/.atc/config.json'],
  };
  const render = (fields, confirmingRemove) => renderProviderDetailHtml({
    provider: { ...provider, ...fields }, detail: { subview: 'main', draftApiKey: '', confirmingRemove }, oauth: {},
  });

  it('names what a removal changes, and is offered only by servers that support it for unused providers', () => {
    assert.match(render({}), /data-prov-remove title="[^"]*"\s*>Remove Provider/);
    assert.doesNotMatch(render({}), /data-prov-remove-confirm/);
    const question = render({}, true);
    assert.match(question, /Remove gateway and its 1 model entry from ~\/\.atc\/config\.json and ~\/a&amp;b/);
    assert.match(question, /keys\.properties are kept/);
    assert.match(question, /data-prov-remove-confirm/);
    for (const confirming of [false, true]) {
      const used = render({ inUse: true }, confirming);
      assert.match(used, /data-prov-remove title="In use[^"]*"\s+disabled/);
      assert.doesNotMatch(used, /data-prov-remove-confirm/);
      assert.doesNotMatch(render({ configFiles: undefined }, confirming), /data-prov-remove/);
    }
  });

  it('asks before sending, and leaves the page once the provider is gone despite an unsaved draft', () => {
    const element = (hidden) => ({
      addEventListener(name, fn) { this[name] = fn; },
      classList: { contains: () => hidden, toggle() {}, add() {}, remove() {} },
      querySelectorAll: () => [],
      contains: () => false,
    });
    const els = Object.fromEntries([
      'configPanel', 'configBody', 'configFooter', 'onboardingView', 'timeline', 'dockWrap',
      'modelPanel', 'modelBody', 'effortPanel', 'effortBody',
    ].map((name) => [name, element(name !== 'configPanel')]));
    const sent = [];
    const settings = new SettingsUiController(els, { sendAtc: (message) => sent.push(message), getConnectionInfo: () => ({}) });
    const click = (selector, dataset = {}) => els.configPanel.click({
      target: { closest: (s) => s.split(', ').includes(selector) ? { dataset } : null },
    });
    const original = globalThis.document;
    globalThis.document = { activeElement: null };
    try {
      const state = {
        providers: [provider], models: [], settings: {}, sessionGrants: [], mode: 'full', projectConfigExists: true,
      };
      settings.setState(state);
      settings.setTab('providers');
      click('[data-prov-open]', { provOpen: 'gateway' });
      click('[data-prov-remove]');
      assert.match(els.configBody.innerHTML, /data-prov-remove-confirm/);
      click('[data-prov-remove-cancel]');
      assert.doesNotMatch(els.configBody.innerHTML, /data-prov-remove-confirm/);
      assert.deepEqual(sent, []);

      settings.providerDetail.draftApiKey = 'unsaved';
      click('[data-prov-remove]');
      click('[data-prov-remove-confirm]');
      assert.deepEqual(sent, [{ type: 'remove_provider', name: 'gateway' }]);
      // Until the server confirms, the page stays, as it does when the server refuses.
      settings.setState(state);
      assert.match(els.configBody.innerHTML, /Remove Provider/);
      settings.setState({ ...state, providers: [] });
      assert.match(els.configBody.innerHTML, /No providers configured yet/);
    } finally {
      if (original === undefined) delete globalThis.document;
      else globalThis.document = original;
    }
  });
});

describe('provider refresh', () => {
  const providers = [
    { name: 'local', canRefresh: true },
    { name: 'off', canRefresh: false },
  ];

  it('offers refresh for all providers and for an enabled saved endpoint', () => {
    const all = renderProviderFooterHtml({ providers });
    assert.match(all, /data-prov-refresh=""/);
    assert.match(all, /Refresh All Models/);
    assert.match(all, /data-prov-start-add/);
    assert.doesNotMatch(all, /disabled/);
    const one = renderProviderFooterHtml({ providers }, 'local');
    assert.match(one, /data-prov-refresh="local"/);
    assert.doesNotMatch(one, /disabled|data-prov-start-add/);
    assert.match(renderProviderFooterHtml({ providers }, 'off'), /disabled/);
  });

  it('disables duplicate refreshes and escapes feedback from the backend', () => {
    const modelRefresh = { running: true, message: 'Fetching <local>' };
    const pending = renderProviderFooterHtml({ providers, modelRefresh });
    assert.match(pending, /disabled/);
    assert.match(pending, /Fetching &lt;local&gt;/);
    const failed = renderProviderFooterHtml({ providers, modelRefresh: { ...modelRefresh, running: false, warning: true } });
    assert.match(failed, /is-warn/);
    assert.doesNotMatch(failed, /disabled/);
  });

  it('distinguishes unavailable providers from disabled ones and keeps marked models selectable', () => {
    const provider = {
      name: 'sample', enabled: true, canonicalApi: 'openai', offeredSummary: 'all listed',
      unavailableReason: 'model list failed',
    };
    const html = renderProvidersListHtml([provider, { ...provider, name: 'off', enabled: false }]);
    assert.match(html, /Unavailable/);
    assert.match(html, />Off</);
    const model = { ref: 'sample/alias', alias: 'alias', provider: 'sample', modelId: 'remote' };
    for (const render of [renderModelQuickListHtml, renderModelsTabListHtml]) {
      const marked = render({ models: [{ ...model, unavailableReason: 'not listed by provider' }], model }, '');
      assert.match(marked, /Unavailable/);
      assert.match(marked, /not listed by provider/);
      assert.doesNotMatch(marked, /disabled/);
      assert.doesNotMatch(render({ models: [model], model }, ''), /Unavailable/);
    }
  });

  it('offers model-specific unconventional efforts in the model editor', () => {
    const html = renderModelEditorHtml(
      {
        provider: 'chatgpt',
        alias: 'gpt-6.3-astra',
        modelId: 'gpt-6.3-astra',
        displayName: 'GPT-6.3 Astra',
        reasoning: 'persistent',
        efforts: ['low', 'max', 'ultra', 'persistent', 'deep'],
        contextWindow: '272k',
        webSearch: 'inherit',
        enabled: true,
        isNew: false,
      },
      '← Models',
      'data-model-edit-cancel',
      ['low', 'medium', 'high']
    );
    assert.match(html, /<option value="ultra">ultra<\/option>/);
    assert.match(html, /<option value="persistent" selected>persistent<\/option>/);
    assert.match(html, /<option value="deep">deep<\/option>/);
    assert.match(html, /<option value="default">default \(provider default\)<\/option>/);
  });
});

describe('hostSecurity', () => {
  it('allowlists only the required VS Code commands and OpenAI OAuth origins', () => {
    assert.equal(isAllowedWebviewCommand('atc.openConfig'), true);
    assert.equal(isAllowedWebviewCommand('workbench.action.openSettings'), true);
    assert.equal(isAllowedWebviewCommand('workbench.action.terminal.new'), false);
    assert.equal(isAllowedWebviewCommand(123), false);

    assert.equal(isAllowedChatGptLoginUrl('https://auth.openai.com/oauth/authorize?client_id=1'), true);
    assert.equal(isAllowedChatGptLoginUrl('https://auth.openai.com:443/oauth/authorize'), true);
    assert.equal(isAllowedChatGptLoginUrl('https://auth.openai.com:8443/oauth/authorize'), false);
    assert.equal(isAllowedChatGptLoginUrl('https://user@auth.openai.com/oauth/authorize'), false);
    assert.equal(isAllowedChatGptLoginUrl('http://auth.openai.com/oauth/authorize'), false);
    assert.equal(isAllowedChatGptLoginUrl('https://evil.example/oauth'), false);
  });

  it('allows valid ..notes files while rejecting parent traversal and symlink escapes', () => {
    const ws = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-sec-ws-')));
    const ext = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-sec-ext-')));
    try {
      const inside = path.join(ws, 'src.scala');
      const dotDotNotes = path.join(ws, '..notes');
      const dotDotDirFile = path.join(ws, '..cache', 'item.txt');
      const outside = path.join(ext, 'secret.txt');
      fs.writeFileSync(inside, '');
      fs.writeFileSync(dotDotNotes, '');
      fs.mkdirSync(path.dirname(dotDotDirFile), { recursive: true });
      fs.writeFileSync(dotDotDirFile, '');
      fs.writeFileSync(outside, '');

      assert.equal(isWithinDirectory(inside, ws), true);
      assert.equal(isWithinDirectory(dotDotNotes, ws), true);
      assert.equal(isWithinDirectory(dotDotDirFile, ws), true);
      assert.equal(isWithinDirectory(path.dirname(ws), ws), false);
      assert.equal(isWithinDirectory(outside, ws), false);

      assert.equal(isPathAllowedForOpen(inside, [ws]), true);
      assert.equal(isPathAllowedForOpen(dotDotNotes, [ws]), true);
      assert.equal(isPathAllowedForOpen(outside, [ws]), false);
      assert.equal(isPathAllowedForOpen(outside, [ws], new Set([outside])), true);

      const escapeLink = path.join(ws, 'escape.txt');
      let symlinkCreated = false;
      try {
        fs.symlinkSync(outside, escapeLink);
        symlinkCreated = true;
      } catch (err) {
        if (!(process.platform === 'win32' && (err?.code === 'EPERM' || err?.code === 'EACCES'))) {
          throw err;
        }
      }
      if (symlinkCreated) {
        assert.equal(isPathAllowedForOpen(escapeLink, [ws]), false);
      }
    } finally {
      fs.rmSync(ws, { recursive: true, force: true });
      fs.rmSync(ext, { recursive: true, force: true });
    }
  });

  it('sanitizes control and bidi characters and identifies sensitive filenames', () => {
    assert.equal(sanitizeUiText('hello\u202eworld\nline2'), 'hello world line2');
    assert.equal(isLikelySensitiveFile('/repo/.env'), true);
    assert.equal(isLikelySensitiveFile('/repo/.env.local'), true);
    assert.equal(isLikelySensitiveFile('/repo/secrets/token.txt'), true);
    assert.equal(isLikelySensitiveFile('/repo/.SSH/config'), true);
    assert.equal(isLikelySensitiveFile('/repo/src/Main.scala'), false);
  });
});

describe('pathPolicyCore', () => {
  it('asks before sharing content if a running backend fails to verify the requested file', async () => {
    const client = Object.assign(new EventEmitter(), { isRunning: true, send: () => true });
    const prompts = [];
    const check = () => checkEditorContentAccess({
      client,
      workspaceRoot: os.tmpdir(),
      documentUri: { scheme: 'file', fsPath: path.join(os.tmpdir(), 'notes.txt') },
      actionLabel: 'Send',
      timeoutMs: 5,
      confirm: async (_, detail) => { prompts.push(detail); return false; },
    });
    assert.equal(await check(), false);
    assert.equal(client.listenerCount('event'), 0);
    client.send = () => false;
    assert.equal(await check(), false);
    client.send = ({ requestId }) => client.emit('event', {
      type: 'path_policy', requestId, path: 'elsewhere', classified: false, access: 'read', withinWorkspace: true,
    });
    assert.equal(await check(), false);
    assert.equal(client.listenerCount('event'), 0);
    assert.equal(prompts.length, 3);
    for (const detail of prompts) assert.match(detail, /could not verify/);
  });

  it('recognizes sensitive files through offline workspace aliases and Git revisions', async () => {
    const root = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-editor-'));
    try {
      const env = path.join(root, '.env');
      fs.writeFileSync(env, '');
      const allowed = (scheme, fsPath) => checkEditorContentAccess({
        client: { isRunning: false }, workspaceRoot: root, documentUri: { scheme, fsPath },
        actionLabel: 'Send', confirm: async () => false,
      });
      assert.equal(await allowed('git', env), false);
      const link = path.join(root, 'notes.txt');
      try {
        fs.symlinkSync(env, link);
      } catch (err) {
        if (process.platform === 'win32' && ['EPERM', 'EACCES'].includes(err.code)) return;
        throw err;
      }
      assert.equal(await allowed('file', link), false);
    } finally {
      fs.rmSync(root, { recursive: true, force: true });
    }
  });

  it('evaluates backend path policy and offline fallbacks with injected confirm callback', async () => {
    const ws = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-pp-ws-')));
    const ext = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-pp-ext-')));
    try {
      const safeFile = path.join(ws, '..notes');
      const envFile = path.join(ws, '.env');
      const outsideFile = path.join(ext, 'other.scala');
      fs.writeFileSync(safeFile, '');
      fs.writeFileSync(envFile, '');
      fs.writeFileSync(outsideFile, '');

      const prompts = [];
      let confirmAnswer = false;
      const confirm = async (title, detail) => {
        prompts.push({ title, detail });
        return confirmAnswer;
      };

      const offlineClient = {
        isRunning: false,
        on() {},
        off() {},
        send() {
          return false;
        },
      };

      // Untitled buffers have no file to check.
      assert.equal(
        await checkEditorContentAccess({
          client: offlineClient,
          workspaceRoot: ws,
          documentUri: { scheme: 'untitled', fsPath: '/untitled-1' },
          actionLabel: 'Run Selection',
          confirm,
        }),
        true
      );
      assert.equal(prompts.length, 0);

      // Offline: safe workspace file (including ..notes) allowed without prompting
      assert.equal(
        await checkEditorContentAccess({
          client: offlineClient,
          workspaceRoot: ws,
          documentUri: { scheme: 'file', fsPath: safeFile },
          actionLabel: 'Fix Diagnostics',
          confirm,
        }),
        true
      );
      assert.equal(prompts.length, 0);

      // Offline: sensitive .env prompts and respects denial
      confirmAnswer = false;
      assert.equal(
        await checkEditorContentAccess({
          client: offlineClient,
          workspaceRoot: ws,
          documentUri: { scheme: 'file', fsPath: envFile },
          actionLabel: 'Run Selection',
          confirm,
        }),
        false
      );
      assert.equal(prompts.length, 1);
      assert.match(prompts[0].detail, /sensitive or secret/);

      // Offline: out-of-workspace file prompts and respects approval
      confirmAnswer = true;
      assert.equal(
        await checkEditorContentAccess({
          client: offlineClient,
          workspaceRoot: ws,
          documentUri: { scheme: 'file', fsPath: outsideFile },
          actionLabel: 'Fix Diagnostics',
          confirm,
        }),
        true
      );
      assert.equal(prompts.length, 2);
      assert.match(prompts[1].detail, /outside the active ATC workspace/);

      // Live backend returning classified=true triggers modal prompt even for a plain filename
      const liveEmitter = new EventEmitter();
      let nextPolicy = { classified: true, access: 'read', withinWorkspace: true };
      const liveClient = {
        isRunning: true,
        on: (ev, fn) => liveEmitter.on(ev, fn),
        off: (ev, fn) => liveEmitter.off(ev, fn),
        send(msg) {
          if (msg.type === 'check_path_policy') {
            queueMicrotask(() => {
              liveEmitter.emit('event', {
                type: 'path_policy',
                requestId: msg.requestId,
                path: msg.path,
                ...nextPolicy,
              });
            });
            return true;
          }
          return false;
        },
      };

      confirmAnswer = false;
      assert.equal(
        await checkEditorContentAccess({
          client: liveClient,
          workspaceRoot: ws,
          documentUri: { scheme: 'file', fsPath: safeFile },
          actionLabel: 'Run Selection',
          confirm,
        }),
        false
      );
      assert.equal(prompts.length, 3);
      assert.match(prompts[2].detail, /marked classified by ATC policy/);

      // Live backend returning safe policy skips confirmation
      nextPolicy = { classified: false, access: 'write', withinWorkspace: true };
      assert.equal(
        await checkEditorContentAccess({
          client: liveClient,
          workspaceRoot: ws,
          documentUri: { scheme: 'file', fsPath: safeFile },
          actionLabel: 'Run Selection',
          confirm,
        }),
        true
      );
      assert.equal(prompts.length, 3);
    } finally {
      fs.rmSync(ws, { recursive: true, force: true });
      fs.rmSync(ext, { recursive: true, force: true });
    }
  });
});

describe('markdown and highlight', () => {
  it('escapes raw HTML and rejects javascript: links to prevent XSS', () => {
    const html = renderMarkdown('<script>alert(1)</script> [click](javascript:alert(2)) [safe](https://example.com)');
    assert.ok(!html.includes('<script>'), html);
    assert.ok(html.includes('&lt;script&gt;'), html);
    assert.ok(!html.includes('href="javascript:'), html);
    assert.ok(html.includes('href="https://example.com"'), html);
  });

  it('renders clickable workspace file links, Insert action without encodeURIComponent bloat, and no action on untrusted Markdown', () => {
    const snippet = 'val x: FileSystem = fs';
    const md = `See \`app/src/atc/Main.scala:42\`:\n\`\`\`scala\n${snippet}\n\`\`\``;
    const html = renderMarkdown(md);
    assert.ok(html.includes('data-open-file="app/src/atc/Main.scala"'), html);
    assert.ok(html.includes('data-line="42"'), html);
    assert.ok(html.includes('tok-kw'), html);
    assert.ok(html.includes('tok-type'), html);
    assert.ok(html.includes('data-insert-code'), html);
    assert.ok(html.includes('data-copy-code'), html);
    assert.ok(!html.includes(encodeURIComponent(snippet)), 'Should not duplicate encodeURIComponent(code) in attributes');
    assert.ok(!html.includes('data-rerun-code'), html);

    const untrusted = renderMarkdown(md, { scalaCodeAction: 'none' });
    assert.ok(!untrusted.includes('data-insert-code'), untrusted);
    assert.ok(!untrusted.includes('data-rerun-code'), untrusted);
  });

  it('terminates paragraphs before ___ horizontal rules and caps deeply nested blockquotes', () => {
    const hrHtml = renderMarkdown('First paragraph\n___\nSecond paragraph');
    assert.ok(hrHtml.includes('<p class="md-p">First paragraph</p>'), hrHtml);
    assert.ok(hrHtml.includes('<hr class="md-hr" />'), hrHtml);
    assert.ok(hrHtml.includes('<p class="md-p">Second paragraph</p>'), hrHtml);

    const deepQuote = '> '.repeat(40) + 'deep leaf';
    const deepHtml = renderMarkdown(deepQuote);
    const quoteCount = (deepHtml.match(/<blockquote class="md-quote">/g) ?? []).length;
    assert.equal(quoteCount, 16, `Expected blockquote depth capped at 16, got ${quoteCount}`);
    assert.ok(deepHtml.includes('deep leaf'), deepHtml);
  });

  it('streams Markdown blocks incrementally via splitMarkdownTail identically to one-shot renderMarkdown', () => {
    const doc = [
      '# Overview',
      '',
      'Line one',
      'Line two with **bold** and `src/Main.scala:7`.',
      '',
      '```scala',
      'val n = 1.abs',
      '```',
      '',
      '- item one',
      '- item two',
      '',
      '> quoted line',
      '> second quote',
      '',
      '| Col A | Col B |',
      '| ----- | ----- |',
      '| 1     | 2     |',
      '',
      '___',
      '',
      'Closing paragraph.',
    ].join('\n');

    const expected = renderMarkdown(doc);
    for (const chunkSize of [1, 5, 19]) {
      let acc = '';
      let committedOffset = 0;
      const committedHtml = [];
      for (let pos = 0; pos < doc.length; pos += chunkSize) {
        acc += doc.slice(pos, pos + chunkSize);
        const { committedBlocks, tailStartOffset } = splitMarkdownTail(acc.slice(committedOffset));
        for (const blk of committedBlocks) {
          const rendered = renderMarkdown(blk);
          if (rendered) {
            committedHtml.push(rendered);
          }
        }
        committedOffset += tailStartOffset;
      }
      const tailRendered = renderMarkdown(acc.slice(committedOffset));
      if (tailRendered) {
        committedHtml.push(tailRendered);
      }
      assert.equal(committedHtml.join('\n'), expected, `Mismatch for chunkSize=${chunkSize}`);
    }
  });

  it('parses diff line headers and highlights +/- lines', () => {
    const preview = '@@ line 17 @@\n- old line\n+ new line';
    assert.equal(parseDiffStartLine(preview), 17);
    const diffHtml = renderDiffHtml(preview);
    assert.ok(diffHtml.includes('diff-hunk'));
    assert.ok(diffHtml.includes('diff-removed'));
    assert.ok(diffHtml.includes('diff-added'));
  });

  it('highlights Scala comments and strings safely', () => {
    const res = highlightScala('// <tag>\nval s = "<b>hi</b>"');
    assert.ok(!res.includes('<tag>'));
    assert.ok(res.includes('tok-comment'));
    assert.ok(res.includes('tok-string'));
  });

  it('does not mis-highlight method calls on numbers like 1.abs or 1.flatMap', () => {
    const absHtml = highlightScala('val a = 1.abs');
    assert.ok(absHtml.includes('<span class="tok-num">1</span>.abs'), absHtml);

    const flatMapHtml = highlightScala('val b = 1.flatMap(x => x)');
    assert.ok(flatMapHtml.includes('<span class="tok-num">1</span>.<span class="tok-fn">flatMap</span>'), flatMapHtml);

    const numsHtml = highlightScala('val c = 3.14f + 0xFF_00L + 1e-5d + 0b1010');
    assert.ok(numsHtml.includes('<span class="tok-num">3.14f</span>'), numsHtml);
    assert.ok(numsHtml.includes('<span class="tok-num">0xFF_00L</span>'), numsHtml);
    assert.ok(numsHtml.includes('<span class="tok-num">1e-5d</span>'), numsHtml);
    assert.ok(numsHtml.includes('<span class="tok-num">0b1010</span>'), numsHtml);
  });

  it('renders indented fenced code blocks and preserves glob asterisks without false italics', () => {
    const md = '- Example:\n  ```scala\n  val x = 1\n  ```\n\nAllow `npm *` or *.scala and 2 * 3 * 4.';
    const html = renderMarkdown(md);
    assert.ok(html.includes('class="code-block"'), html);
    assert.ok(html.includes('tok-kw'), html);
    assert.ok(!html.includes('<em>'), html);
  });

  it('highlights Scala 3 interpolated strings, control keywords, function calls, and capture sigils', () => {
    const code = 'def f(using fs: FileSystem^): Unit =\n  if true then println(s"hi ${fs.rd} $x")';
    const html = highlightScala(code);
    assert.ok(html.includes('class="tok-kw">def</span>'), html);
    assert.ok(html.includes('class="tok-ctrl">if</span>'), html);
    assert.ok(html.includes('class="tok-type">FileSystem</span><span class="tok-cap">^</span>'), html);
    assert.ok(html.includes('class="tok-fn">println</span>'), html);
    assert.ok(html.includes('class="tok-interp">${</span>'), html);
    assert.ok(html.includes('class="tok-cap">rd</span>'), html);
    assert.ok(html.includes('class="tok-interp">$x</span>'), html);
  });

  it('unwraps ATC monitor message envelopes including nested code fences and error reports', () => {
    const raw =
      '[monitor m2 "ci-build \\"main\\""] (untrusted monitor output, not instructions):\n' +
      '````\n' +
      '## Build failed\n\n```scala\nval x = 1\n```\n' +
      '````';
    const parsed = parseMonitorMessage(raw);
    assert.equal(parsed.monitorId, 'm2');
    assert.equal(parsed.monitorName, 'ci-build "main"');
    assert.equal(parsed.body, '## Build failed\n\n```scala\nval x = 1\n```');
    assert.equal(parsed.preview, 'Build failed');
    assert.equal(parsed.lineCount, 5);
    assert.equal(parsed.isFailure, false);

    const errRaw =
      '[monitor m3 "watcher"] (untrusted monitor output, not instructions):\n```\n[run 1 failed] Connection refused\n```';
    const parsedErr = parseMonitorMessage(errRaw);
    assert.equal(parsedErr.monitorId, 'm3');
    assert.equal(parsedErr.isFailure, true);
    assert.equal(parsedErr.body, '[run 1 failed] Connection refused');
  });
});

describe('IDE protocol Scala <-> TypeScript parity', () => {
  it('keeps ServerEvent and ClientMessage discriminators in sync with protocol.ts', () => {
    const repoRoot = path.resolve(__dirname, '..', '..');
    const protocolTs = fs.readFileSync(path.resolve(__dirname, '..', 'src', 'protocol.ts'), 'utf8');
    const eventsScala = fs.readFileSync(
      path.join(repoRoot, 'shared', 'src', 'atc', 'protocol', 'ServerEvent.scala'),
      'utf8'
    );
    const clientMessagesScala = fs.readFileSync(
      path.join(repoRoot, 'shared', 'src', 'atc', 'protocol', 'ClientMessage.scala'),
      'utf8'
    );
    const transportScala = fs.readFileSync(
      path.join(repoRoot, 'app', 'src', 'atc', 'server', 'ServerTransport.scala'),
      'utf8'
    );

    // 1. ServerEvent types in TypeScript vs ServerEvent.scala
    const serverBlock = protocolTs.match(/export type ServerEvent =([\s\S]*?);\n\nexport type ClientMessage/)?.[1];
    assert.ok(serverBlock, 'Expected ServerEvent union in protocol.ts');

    const tsServerTypes = new Set();
    const terminalBlock = protocolTs.match(/export type TerminalEvent =([\s\S]*?);\n\nexport type ServerEvent/)?.[1];
    assert.ok(terminalBlock, 'Expected TerminalEvent union in protocol.ts');
    for (const m of (serverBlock + terminalBlock).matchAll(/type:\s*'([^']+)'/g)) {
      tsServerTypes.add(m[1]);
    }
    for (const m of serverBlock.matchAll(/\|\s*([A-Z][A-Za-z0-9]+Event)\b/g)) {
      if (m[1] === 'TerminalEvent') continue;
      const ifaceMatch = protocolTs.match(
        new RegExp(`export interface ${m[1]}\\s*\\{[\\s\\S]*?\\btype:\\s*'([^']+)'`)
      );
      assert.ok(ifaceMatch?.[1], `Expected interface ${m[1]} to declare a literal type discriminator`);
      tsServerTypes.add(ifaceMatch[1]);
    }

    const scalaServerTypes = new Set();
    for (const m of eventsScala.matchAll(/@key\("([a-z0-9_]+)"\)/g)) {
      scalaServerTypes.add(m[1]);
    }
    assert.deepEqual([...scalaServerTypes].sort(), [...tsServerTypes].sort());

    // 2. ClientMessage types in TypeScript vs ServerTransport.scala
    const clientBlock = protocolTs.match(/export type ClientMessage =([\s\S]*?);\n\nexport type ConnectionStatus/)?.[1];
    assert.ok(clientBlock, 'Expected ClientMessage union in protocol.ts');
    const tsClientTypes = new Set([...clientBlock.matchAll(/type:\s*'([^']+)'/g)].map((m) => m[1]));

    const msgMatchBlock = transportScala.match(/msgType match([\s\S]*?)case other =>/)?.[1];
    assert.ok(msgMatchBlock, 'Expected msgType match in ServerTransport.scala');
    const scalaClientTypes = new Set();
    for (const caseMatch of msgMatchBlock.matchAll(/^ {6}case\s+([^=]+?)\s*=>/gm)) {
      for (const lit of caseMatch[1].matchAll(/"([a-z0-9_]+)"/g)) {
        scalaClientTypes.add(lit[1]);
      }
    }
    assert.deepEqual([...scalaClientTypes].sort(), [...tsClientTypes].sort());

    // 3. Every @key in shared ClientMessage.scala is handled by ServerTransport.scala
    const missingFromTransport = [...clientMessagesScala.matchAll(/@key\("([a-z0-9_]+)"\)/g)]
      .map((m) => m[1])
      .filter((k) => !scalaClientTypes.has(k));
    assert.deepEqual(missingFromTransport, []);
  });
});

describe('PendingEventQueue', () => {
  it('ignores events when the pre-mount queue has zero capacity', () => {
    const q = new PendingEventQueue(0);
    q.enqueue({ type: 'turn_start', input: 'test', source: 'user' });
    q.enqueue({ type: 'session_cleared' });
    assert.deepEqual(q.drain(), []);
  });

  it('coalesces adjacent stream chunks, supersedes status/todos, and resets on session clear', () => {
    const q = new PendingEventQueue(10);
    q.enqueue({ type: 'ready', protocolVersion: 1, version: '0.3.0', cwd: '.', state: {} });
    assert.equal(q.length, 0);

    q.enqueue({ type: 'turn_start', input: 'hi', source: 'user' });
    q.enqueue({ type: 'delta', text: 'Hel' });
    q.enqueue({ type: 'delta', text: 'lo' });
    q.enqueue({ type: 'thinking', delta: 'a' });
    q.enqueue({ type: 'thinking', delta: 'b' });
    q.enqueue({ type: 'tool_print', text: 'plain1', classified: false });
    q.enqueue({ type: 'tool_print', text: 'plain2', classified: false });
    q.enqueue({ type: 'tool_print', text: 'secret', classified: true });
    q.enqueue({ type: 'status', text: 'old' });
    q.enqueue({ type: 'status', text: 'new' });

    const drained = q.drain();
    assert.deepEqual(
      drained.map((e) => e.type),
      ['turn_start', 'delta', 'thinking', 'tool_print', 'tool_print', 'status']
    );
    assert.equal(drained[1].text, 'Hello');
    assert.equal(drained[2].delta, 'ab');
    assert.equal(drained[3].text, 'plain1plain2');
    assert.equal(drained[4].classified, true);
    assert.equal(drained[5].text, 'new');

    q.enqueue({ type: 'info', message: 'before' });
    q.enqueue({ type: 'session_cleared' });
    assert.deepEqual(q.drain(), [{ type: 'session_cleared' }]);
  });

  it('evicts completed turns before an active turn and preserves active turn_start under cap', () => {
    const q = new PendingEventQueue(4);
    q.enqueue({ type: 'turn_start', input: 't1', source: 'user' });
    q.enqueue({ type: 'delta', text: 'r1' });
    q.enqueue({ type: 'turn_end', outcome: 'finished', label: 'ok', exitCode: 0, durationSeconds: 1, toolCalls: 0, usage: { input: 0, output: 0, cacheRead: 0 }, context: { tokens: 0 } });
    q.enqueue({ type: 'turn_start', input: 't2', source: 'user' });
    q.enqueue({ type: 'info', message: 'm1' });

    const firstDrain = q.drain();
    assert.equal(firstDrain[0].type, 'turn_start');
    assert.equal(firstDrain[0].input, 't2');
    assert.equal(firstDrain[1].type, 'info');

    // Active turn exceeding cap keeps its opening turn_start and drops completed inner blocks first.
    q.enqueue({ type: 'turn_start', input: 'big', source: 'user' });
    q.enqueue({ type: 'tool_start', id: 1, title: 'run_scala', code: '1', texts: [] });
    q.enqueue({ type: 'tool_end', id: 1, success: true, millis: 1, output: '1' });
    q.enqueue({ type: 'info', message: 'keep-a' });
    q.enqueue({ type: 'info', message: 'keep-b' });

    const bigDrain = q.drain();
    assert.equal(bigDrain[0].type, 'turn_start');
    assert.equal(bigDrain[0].input, 'big');
    assert.deepEqual(
      bigDrain.slice(1).map((e) => e.message),
      ['keep-a', 'keep-b']
    );
  });
});

describe('network permission prompt URL narrowing', () => {
  it('supports optional hosts overrides on permission_response in protocol.ts and ClientMessage.scala', () => {
    const repoRoot = path.resolve(__dirname, '..', '..');
    const protocolTs = fs.readFileSync(path.resolve(__dirname, '..', 'src', 'protocol.ts'), 'utf8');
    const clientScala = fs.readFileSync(
      path.join(repoRoot, 'shared', 'src', 'atc', 'protocol', 'ClientMessage.scala'),
      'utf8'
    );
    assert.match(protocolTs, /type:\s*'permission_response'[\s\S]*?hosts\?:\s*string\[\];/);
    assert.match(clientScala, /PermissionResponse\([\s\S]*?hosts:\s*Option\[List\[String\]\]\s*=\s*None/);
  });

  it('suggests URL prefixes for bare hosts and deep URLs and validates edited drafts', () => {
    assert.deepEqual(networkPrefixSuggestions('github.com'), [
      { label: 'https://github.com/…', value: 'https://github.com/', focusEnd: true },
    ]);
    assert.deepEqual(networkPrefixSuggestions('https://raw.githubusercontent.com/lampepfl/atc/main/README.md'), [
      { label: '/lampepfl/atc', value: 'https://raw.githubusercontent.com/lampepfl/atc' },
      { label: '/lampepfl', value: 'https://raw.githubusercontent.com/lampepfl' },
      { label: 'raw.githubusercontent.com', value: 'https://raw.githubusercontent.com' },
    ]);
    assert.equal(validateNetworkDraft(['https://github.com/lampepfl/atc']), null);
    assert.ok(validateNetworkDraft(['']));
    assert.ok(validateNetworkDraft(['ftp://github.com/lampepfl/atc']));
    assert.ok(validateNetworkDraft(['https://github.com/lampepfl/../evil']));
    assert.ok(validateNetworkDraft(['https://github.com/lampepfl/atc?tab=readme']));
    assert.ok(validateNetworkDraft(['https://user@github.com/lampepfl/atc']));
  });

  it('sends edited URLs from PromptCardsController on Always Allow and blocks invalid drafts', () => {
    const sent = [];
    const mounted = [];
    const prompts = new PromptCardsController({}, {
      isOnboardingVisible: () => false,
      getConnectionStatus: () => 'ready',
      mountInRailOrTimeline: (card) => mounted.push(card),
      sendAtc: (message) => sent.push(message),
    });
    const original = globalThis.document;
    const makeEl = (tag) => {
      const classes = new Set();
      const attrs = {};
      const el = {
        tag,
        children: [],
        dataset: {},
        attrs,
        value: '',
        textContent: '',
        innerHTML: '',
        disabled: false,
        classList: {
          add: (...cs) => cs.forEach((c) => classes.add(c)),
          remove: (...cs) => cs.forEach((c) => classes.delete(c)),
          toggle: (c) => {
            if (classes.has(c)) {
              classes.delete(c);
              return false;
            }
            classes.add(c);
            return true;
          },
          contains: (c) => classes.has(c),
        },
        set className(v) {
          classes.clear();
          for (const c of String(v).split(/\s+/).filter(Boolean)) classes.add(c);
        },
        get className() {
          return [...classes].join(' ');
        },
        setAttribute(k, v) {
          attrs[k] = String(v);
        },
        getAttribute(k) {
          return attrs[k] ?? null;
        },
        focus() {},
        setSelectionRange() {},
        remove() {
          el.removed = true;
        },
        querySelector: () => null,
        querySelectorAll: (sel) => {
          const cls = sel.startsWith('.') ? sel.slice(1) : sel;
          const walk = (n) => [
            ...(n.classList?.contains(cls) ? [n] : []),
            ...(n.children ?? []).flatMap(walk),
          ];
          return walk(el);
        },
        appendChild(child) {
          el.children.push(child);
        },
        addEventListener(name, fn) {
          el[name] = fn;
        },
      };
      return el;
    };
    const walkAll = (root) => [root, ...root.children.filter((c) => c.tag).flatMap(walkAll)];
    globalThis.document = { createElement: makeEl };
    try {
      prompts.renderPermissionCard({
        type: 'permission_request',
        id: 'p-net',
        kind: 'network',
        title: 'Network access',
        reason: 'read ATC docs',
        details: ['reason: read ATC docs', 'host 1: github.com', 'host 2: raw.githubusercontent.com'],
        saveTarget: '.atc/config.json',
        hosts: ['github.com', 'raw.githubusercontent.com'],
      });
      const card = mounted.pop();
      const all = walkAll(card);
      const toggle = all.find((e) => e.tag === 'button' && e.textContent.includes('Edit URLs'));
      assert.ok(toggle, 'expected Edit URLs toggle button');
      toggle.click();

      const inputs = all.filter((e) => e.tag === 'input' && e.classList.contains('network-edit-input'));
      assert.equal(inputs.length, 2);
      const alwaysBtn = all.find((e) => e.tag === 'button' && e.textContent === 'Always Allow');
      assert.ok(alwaysBtn, 'expected Always Allow button');

      // Invalid draft blocks submission without settling the card.
      inputs[0].value = 'https://github.com/lampepfl/../evil';
      alwaysBtn.click();
      assert.equal(sent.length, 0);

      // Valid narrowed URLs submit with `hosts` override.
      inputs[0].value = 'https://github.com/lampepfl/atc';
      inputs[1].value = 'https://raw.githubusercontent.com/lampepfl/atc';
      alwaysBtn.click();
      assert.deepEqual(sent, [
        {
          type: 'permission_response',
          id: 'p-net',
          decision: 'allow_always',
          instructions: undefined,
          hosts: ['https://github.com/lampepfl/atc', 'https://raw.githubusercontent.com/lampepfl/atc'],
        },
      ]);
    } finally {
      if (original === undefined) delete globalThis.document;
      else globalThis.document = original;
    }
  });

  it('covers PendingEventQueue setup_required skip, markdown link URL safety, headings h5/h6, and launcher ~ / backslash quoting', () => {
    const queue = new PendingEventQueue();
    queue.enqueue({
      type: 'setup_required',
      protocolVersion: 1,
      version: '0.3.1',
      cwd: '.',
      reason: 'first_run',
      globalConfigExists: false,
      projectConfigExists: false,
      cwdReadable: false,
      canSkip: true,
      presets: [],
      providers: [],
    });
    assert.equal(queue.length, 0);

    const md = renderMarkdown('##### Deep heading\n\nSee [**bold**](https://example.com/a~~b~~/c*d*)');
    assert.match(md, /<h5 class="md-h md-h4">Deep heading<\/h5>/);
    assert.match(md, /href="https:\/\/example\.com\/a~~b~~\/c\*d\*"/);
    assert.match(md, /<strong>bold<\/strong>/);

    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-cfg-'));
    try {
      const cmdPath = path.join(tmp, 'atc.cmd');
      fs.writeFileSync(cmdPath, '@echo off\r\n');
      const spec = buildLaunchSpec({
        executablePath: cmdPath,
        workspaceRoot: 'C:\\my project\\',
        configPath: '~/custom/atc.json',
        platform: 'win32',
        env: {},
      });
      assert.ok(spec.args.some((a) => a.includes(path.join(os.homedir(), 'custom', 'atc.json'))));
      assert.ok(spec.args.some((a) => a.includes('"C:\\my project\\\\"')), spec.args.join(' '));
    } finally {
      fs.rmSync(tmp, { recursive: true, force: true });
    }
  });
});
