import assert from 'node:assert/strict';
import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import { describe, it } from 'node:test';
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

describe('AtcClient live integration with atc.jar --ide', () => {
  it('runs persistent Scala REPL turns, file diffs, interactive permissions, askUser, and mode switching', async (t) => {
    if (!fs.existsSync(distJar)) {
      if (process.env.CI) {
        assert.fail(`Expected built ATC jar in CI at ${distJar}`);
      }
      t.skip(`Skipping live integration test: ${distJar} not built yet`);
      return;
    }

    const isolatedHome = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-home-')));
    const workDir = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-live-')));
    const outsideDir = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-outside-')));
    const outsideFile = path.join(outsideDir, 'ext.txt');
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

    const client = new AtcClient();
    const stderrLines = [];
    client.on('stderr', (chunk) => stderrLines.push(chunk));

    try {
      const readyPromise = waitForEvent(client, (e) => e.type === 'ready', 60000);
      client.start({
        executablePath: distJar,
        workspaceRoot: workDir,
        configPath: cfgPath,
        model: 'echo',
        env: isolatedEnv,
      });

      const { matched: ready } = await readyPromise;
      assert.equal(ready.protocolVersion, 1);
      assert.equal(ready.state.mode, 'full');
      assert.equal(ready.state.cwdReadable, true);
      assert.equal(ready.state.settings.predictInput, 'false');
      assert.equal(ready.state.sandboxConfig.safeMode, true);
      assert.ok(Array.isArray(ready.state.configLayers) && ready.state.configLayers.length >= 1);

      // 0. Live /config mutation updates state.settings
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

      // 1. Prompt running Scala that writes a file and defines a REPL val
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

      // 2. Direct /run reuses REPL val `greeting`
      const runPromise = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
      client.send({ type: 'run_scala', code: 'greeting.toUpperCase' });
      const runRes = await runPromise;
      const runToolEnd = runRes.collected.find((e) => e.type === 'tool_end');
      assert.ok(runToolEnd?.success);
      assert.ok(runToolEnd.output.includes('HELLO-VSCODE'));

      // 3. Interactive permission request for file outside workspace
      const escapedOutside = outsideFile.replace(/\\/g, '\\\\');
      const permReqPromise = waitForEvent(client, (e) => e.type === 'permission_request', 30000);
      client.send({
        type: 'run_scala',
        code: `requestFiles("${escapedOutside}", Access.Read, "read external test") { read("${escapedOutside}") }`,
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

      // 3b. Interactive askUser prompt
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

      // 3c. Slash command /interface returns Scala documentation block
      const ifacePromise = waitForEvent(client, (e) => e.type === 'output_block', 10000);
      client.send({ type: 'command', line: '/interface read' });
      const { matched: iface } = await ifacePromise;
      assert.equal(iface.language, 'scala');
      assert.ok(iface.content.includes('def read'));

      // 3d. /skills panel open, toggle_skill, and delete_skill against live backend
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

      // 4. Mode switch to read-only rejects file writes statically
      const modePromise = waitForEvent(client, (e) => e.type === 'state' && e.mode === 'read-only', 20000);
      client.send({ type: 'set_mode', mode: 'readonly' });
      await modePromise;

      const roTurn = waitForEvent(client, (e) => e.type === 'turn_end', 30000);
      client.send({ type: 'run_scala', code: 'write("denied.txt", "nope")' });
      const roDone = await roTurn;
      const roToolEnd = roDone.collected.find((e) => e.type === 'tool_end');
      assert.equal(roToolEnd?.success, false);
      assert.equal(fs.existsSync(path.join(workDir, 'denied.txt')), false);

      // 5. Image prompt attachment and viewImage in read-only mode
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

      await client.stop();
      assert.equal(client.status, 'stopped');
    } finally {
      await client.stop();
      fs.rmSync(workDir, { recursive: true, force: true, maxRetries: 5, retryDelay: 100 });
      fs.rmSync(outsideDir, { recursive: true, force: true, maxRetries: 5, retryDelay: 100 });
      fs.rmSync(isolatedHome, { recursive: true, force: true, maxRetries: 5, retryDelay: 100 });
    }
  });
});
