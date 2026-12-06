import assert from 'node:assert/strict';
import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import { after, before, describe, it } from 'node:test';
import { fileURLToPath } from 'node:url';

import { AtcClient } from '../dist/test-lib/src/atcClient.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(__dirname, '..', '..');
const distJar = path.join(repoRoot, 'out', 'dist.dest', 'atc.jar');

function waitForEvent(client, predicate, timeoutMs = 30000) {
  return new Promise((resolve, reject) => {
    const collected = [];
    const timer = setTimeout(() => {
      client.off('event', onEvent);
      reject(
        new Error(
          `Timed out waiting for event. Collected types: ${collected.map((e) => e.type).join(', ')}`
        )
      );
    }, timeoutMs);

    const onEvent = (ev) => {
      collected.push(ev);
      if (predicate(ev)) {
        clearTimeout(timer);
        client.off('event', onEvent);
        resolve({ matched: ev, collected });
      }
    };

    client.on('event', onEvent);
  });
}

const skipReason =
  !fs.existsSync(distJar) && !process.env.CI
    ? `Skipping live integration tests: ${distJar} not built yet`
    : false;

describe('AtcClient live integration with atc.jar --ide', { skip: skipReason }, () => {
  let isolatedHome;
  let workDir;
  let outsideDir;
  let outsideFile;
  let client;
  let readyEvent;
  const stderrLines = [];

  before(async () => {
    if (!fs.existsSync(distJar)) {
      assert.fail(`Expected built ATC jar in CI at ${distJar}`);
    }

    isolatedHome = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-home-')));
    workDir = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-live-')));
    outsideDir = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-outside-')));
    outsideFile = path.join(outsideDir, 'ext.txt');
    fs.writeFileSync(outsideFile, 'external-hello');

    // Isolate the child JVM from the developer's real ~/.atc and API key environment variables.
    const isolatedEnv = { ...process.env };
    for (const key of Object.keys(isolatedEnv)) {
      if (/(?:API_KEY|AUTH_TOKEN|OPENAI|ANTHROPIC|GEMINI|OPENROUTER|GROQ|MISTRAL|DEEPSEEK|XAI|CEREBRAS)/i.test(key)) {
        delete isolatedEnv[key];
      }
    }
    isolatedEnv.HOME = isolatedHome;
    isolatedEnv.USERPROFILE = isolatedHome;
    const prevJavaOpts = isolatedEnv.JAVA_TOOL_OPTIONS ? `${isolatedEnv.JAVA_TOOL_OPTIONS} ` : '';
    isolatedEnv.JAVA_TOOL_OPTIONS = `${prevJavaOpts}"-Duser.home=${isolatedHome}"`;

    const cfgPath = path.join(workDir, 'test-config.json');
    fs.writeFileSync(
      cfgPath,
      JSON.stringify(
        {
          providers: {
            echo: { api: 'echo', models: { echo: {} } },
          },
          model: 'echo',
          predictInput: false,
          files: [{ path: '.', access: 'write' }],
        },
        null,
        2
      )
    );

    client = new AtcClient();
    client.on('stderr', (chunk) => stderrLines.push(chunk));

    const readyPromise = waitForEvent(client, (e) => e.type === 'ready', 60000);
    client.start({
      executablePath: distJar,
      workspaceRoot: workDir,
      configPath: cfgPath,
      model: 'echo',
      env: isolatedEnv,
    });
    const { matched } = await readyPromise;
    readyEvent = matched;
  });

  after(async () => {
    if (client) {
      await client.stop();
      assert.equal(client.status, 'stopped');
    }
    for (const dir of [workDir, outsideDir, isolatedHome]) {
      if (dir) {
        fs.rmSync(dir, { recursive: true, force: true, maxRetries: 5, retryDelay: 100 });
      }
    }
  });

  it('completes ready handshake and supports live /config mutations', async () => {
    assert.equal(readyEvent.protocolVersion, 1);
    assert.equal(readyEvent.state.mode, 'full');
    assert.equal(readyEvent.state.cwdReadable, true);
    assert.equal(readyEvent.state.settings.predictInput, 'false');
    assert.equal(readyEvent.state.sandboxConfig.safeMode, true);
    assert.ok(Array.isArray(readyEvent.state.configLayers) && readyEvent.state.configLayers.length >= 1);

    const cfgStatePromise = waitForEvent(
      client,
      (e) => e.type === 'state' && e.settings?.predictInput === 'true',
      10000
    );
    client.send({ type: 'command', line: '/config predictInput true session' });
    const { matched: updatedState } = await cfgStatePromise;
    assert.equal(updatedState.settings.predictInput, 'true');

    // Restore predictInput=false so echo turns stay deterministic
    const cfgRestorePromise = waitForEvent(
      client,
      (e) => e.type === 'state' && e.settings?.predictInput === 'false',
      10000
    );
    client.send({ type: 'command', line: '/config predictInput false session' });
    await cfgRestorePromise;
  });

  it('persists Scala REPL vals across turns and emits file_changed diffs', async () => {
    const turn1Promise = waitForEvent(client, (e) => e.type === 'turn_end', 60000);
    client.send({
      type: 'prompt',
      text: 'run: val greeting = "hello-vscode"; write("note.txt", greeting + "\\n"); greeting',
    });
    const turn1 = await turn1Promise;
    const diffEvent = turn1.collected.find((e) => e.type === 'file_changed');
    assert.ok(diffEvent, `Expected file_changed event; stderr=${stderrLines.join('')}`);
    assert.equal(diffEvent.path, 'note.txt');
    assert.ok(diffEvent.preview.includes('+ hello-vscode'));
    assert.equal(fs.readFileSync(path.join(workDir, 'note.txt'), 'utf8'), 'hello-vscode\n');

    const runPromise = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
    client.send({ type: 'run_scala', code: 'greeting.toUpperCase' });
    const runRes = await runPromise;
    const runToolEnd = runRes.collected.find((e) => e.type === 'tool_end');
    assert.ok(runToolEnd?.success);
    assert.ok(runToolEnd.output.includes('HELLO-VSCODE'));
  });

  it('handles interactive file permission and askUser blocking prompts', async () => {
    const outsideLiteral = JSON.stringify(outsideFile);
    const permReqPromise = waitForEvent(client, (e) => e.type === 'permission_request', 30000);
    client.send({
      type: 'run_scala',
      code: `requestFiles(${outsideLiteral}, Access.Read, "read external test") { read(${outsideLiteral}) }`,
    });
    const { matched: permReq } = await permReqPromise;
    assert.equal(permReq.kind, 'file');
    assert.equal(permReq.reason, 'read external test');

    const permTurnEnd = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
    client.send({ type: 'permission_response', id: permReq.id, decision: 'allow_once' });
    const permDone = await permTurnEnd;
    const permToolEnd = permDone.collected.find((e) => e.type === 'tool_end');
    assert.ok(permToolEnd?.success);
    assert.ok(permToolEnd.output.includes('external-hello'));

    const askReqPromise = waitForEvent(client, (e) => e.type === 'ask_request', 30000);
    client.send({ type: 'run_scala', code: 'ask("Pick one?", List("alpha", "beta"))' });
    const { matched: askReq } = await askReqPromise;
    assert.equal(askReq.question, 'Pick one?');
    assert.deepEqual(askReq.options, ['alpha', 'beta']);

    const askTurnEnd = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
    client.send({ type: 'ask_response', id: askReq.id, answer: 'beta' });
    const askDone = await askTurnEnd;
    const askToolEnd = askDone.collected.find((e) => e.type === 'tool_end');
    assert.ok(askToolEnd?.success);
    assert.ok(askToolEnd.output.includes('Some("beta")'));
  });

  it('serves /interface docs and /skills toggle and delete lifecycle', async () => {
    const ifacePromise = waitForEvent(client, (e) => e.type === 'output_block', 10000);
    client.send({ type: 'command', line: '/interface read' });
    const { matched: iface } = await ifacePromise;
    assert.equal(iface.language, 'scala');
    assert.ok(iface.content.includes('def read'));

    const skillDir = path.join(workDir, '.atc', 'skills', 'smoke');
    fs.mkdirSync(skillDir, { recursive: true });
    fs.writeFileSync(
      path.join(skillDir, 'SKILL.md'),
      '---\nname: smoke\ndescription: Smoke test skill\n---\n\nRun smoke.\n',
      'utf8'
    );
    const openSkillsPromise = waitForEvent(client, (e) => e.type === 'open_panel' && e.panel === 'skills', 10000);
    client.send({ type: 'command', line: '/skills' });
    await openSkillsPromise;
    assert.ok(client.state?.skills.some((s) => s.name === 'smoke' && s.enabled === true));

    const disableSkillPromise = waitForEvent(
      client,
      (e) => e.type === 'state' && e.skills.some((s) => s.name === 'smoke' && s.enabled === false),
      10000
    );
    client.send({ type: 'toggle_skill', name: 'smoke', source: 'project', enabled: false });
    await disableSkillPromise;
    assert.ok(!client.state?.commands.some((c) => c.name === '/smoke'));

    const deleteSkillPromise = waitForEvent(
      client,
      (e) => e.type === 'state' && !e.skills.some((s) => s.name === 'smoke'),
      10000
    );
    client.send({ type: 'delete_skill', name: 'smoke', source: 'project' });
    await deleteSkillPromise;
    assert.equal(fs.existsSync(skillDir), false);
  });

  it('switches to read-only mode, blocks writes statically, and supports image attachments and viewImage', async () => {
    const modePromise = waitForEvent(client, (e) => e.type === 'state' && e.mode === 'read-only', 20000);
    client.send({ type: 'set_mode', mode: 'readonly' });
    await modePromise;

    const roTurn = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
    client.send({ type: 'run_scala', code: 'write("denied.txt", "nope")' });
    const roDone = await roTurn;
    const roToolEnd = roDone.collected.find((e) => e.type === 'tool_end');
    assert.equal(roToolEnd?.success, false);
    assert.equal(fs.existsSync(path.join(workDir, 'denied.txt')), false);

    // 1x1 red PNG
    const tinyPngB64 =
      'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==';
    fs.writeFileSync(path.join(workDir, 'pixel.png'), Buffer.from(tinyPngB64, 'base64'));

    const imgPromptTurn = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
    client.send({
      type: 'prompt',
      text: 'look at this',
      images: [{ mediaType: 'image/png', data: tinyPngB64, label: 'pixel.png' }],
    });
    const imgPromptDone = await imgPromptTurn;
    const imgStart = imgPromptDone.collected.find((e) => e.type === 'turn_start');
    assert.equal(imgStart?.images?.length, 1);
    assert.equal(imgStart?.images?.[0]?.label, 'pixel.png');
    assert.equal(imgStart?.images?.[0]?.width, 1);
    const imgDelta = imgPromptDone.collected
      .filter((e) => e.type === 'delta')
      .map((e) => e.text)
      .join('');
    assert.ok(imgDelta.includes('[image: pixel.png, image/png, 1x1]'), imgDelta);

    const viewTurn = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
    client.send({ type: 'prompt', text: 'run: viewImage("pixel.png")' });
    const viewDone = await viewTurn;
    const viewToolEnd = viewDone.collected.find((e) => e.type === 'tool_end');
    assert.equal(viewToolEnd?.success, true);
    assert.equal(viewToolEnd?.images?.length, 1);
    assert.equal(viewToolEnd?.images?.[0]?.label, 'pixel.png');
  });
});
