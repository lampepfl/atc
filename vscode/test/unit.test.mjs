import assert from 'node:assert/strict';
import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import { describe, it } from 'node:test';

import { JsonlLineSplitter } from '../dist/test-lib/src/atcClient.js';
import { buildLaunchSpec, resolveAtcExecutable } from '../dist/test-lib/src/launcher.js';
import { highlightScala, parseDiffStartLine, renderDiffHtml } from '../dist/test-lib/webview/highlight.js';
import { parseMonitorMessage, renderMarkdown } from '../dist/test-lib/webview/markdown.js';

describe('JsonlLineSplitter', () => {
  it('handles chunked UTF-8 lines, CRLF endings, and trailing buffer flush', () => {
    const splitter = new JsonlLineSplitter();
    assert.deepEqual(splitter.push('{"type":"sta'), []);
    assert.deepEqual(splitter.push('rt"}\r\n{"type":"delta","text":"hi"}\n\n{"type":"en'), [
      '{"type":"start"}',
      '{"type":"delta","text":"hi"}',
    ]);
    assert.deepEqual(splitter.flush(), ['{"type":"en']);
  });
});

describe('launcher', () => {
  it('builds java -jar spec when executablePath points to atc.jar', () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-launcher-'));
    try {
      const jar = path.join(tmp, 'atc.jar');
      const libJar = path.join(tmp, 'atc-lib.jar');
      fs.writeFileSync(jar, '');
      fs.writeFileSync(libJar, '');

      const spec = buildLaunchSpec({
        executablePath: jar,
        workspaceRoot: tmp,
        model: 'echo',
        mode: 'local',
        jvmMaxHeap: '4g',
      });

      assert.equal(spec.command, 'java');
      assert.ok(spec.args.includes('-Xmx4g'));
      assert.ok(spec.args.includes(`-Datc.lib.classpath=${libJar}`));
      assert.ok(spec.args.includes('--ide'));
      assert.ok(spec.args.includes('-m'));
      assert.ok(spec.args.includes('echo'));
      assert.ok(spec.args.includes('--mode'));
      assert.ok(spec.args.includes('local'));
      assert.equal(spec.env.ATC_CHECK_UPDATES, '0');
    } finally {
      fs.rmSync(tmp, { recursive: true, force: true });
    }
  });

  it('auto-detects ATC checkout start.sh when dist jar exists', () => {
    const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'atc-vscode-checkout-'));
    try {
      fs.writeFileSync(path.join(tmp, 'build.mill'), '');
      fs.writeFileSync(path.join(tmp, 'start.sh'), '#!/bin/sh\n', { mode: 0o755 });
      fs.mkdirSync(path.join(tmp, 'out', 'dist.dest'), { recursive: true });
      fs.writeFileSync(path.join(tmp, 'out', 'dist.dest', 'atc.jar'), '');
      fs.writeFileSync(path.join(tmp, 'out', 'dist.dest', 'atc-lib.jar'), '');

      const found = resolveAtcExecutable({ workspaceRoot: tmp, platform: 'darwin', env: { PATH: '' } });
      assert.equal(found, path.join(tmp, 'start.sh'));

      const spec = buildLaunchSpec({ workspaceRoot: tmp, platform: 'darwin', env: { PATH: '' } });
      assert.equal(spec.command, path.join(tmp, 'start.sh'));
      assert.equal(spec.env.ATC_SKIP_BUILD, '1');
    } finally {
      fs.rmSync(tmp, { recursive: true, force: true });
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

  it('renders clickable workspace file links and Scala syntax-highlighted fences', () => {
    const md = 'See `app/src/atc/Main.scala:42`:\n```scala\nval x: FileSystem = fs\n```';
    const html = renderMarkdown(md);
    assert.ok(html.includes('data-open-file="app/src/atc/Main.scala"'), html);
    assert.ok(html.includes('data-line="42"'), html);
    assert.ok(html.includes('tok-kw'), html);
    assert.ok(html.includes('tok-type'), html);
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
