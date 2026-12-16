import * as esbuild from 'esbuild';
import { mkdirSync, writeFileSync } from 'node:fs';

const watch = process.argv.includes('--watch');
const production = !watch;

mkdirSync('dist/webview', { recursive: true });
mkdirSync('dist/test-lib', { recursive: true });
writeFileSync('dist/test-lib/package.json', '{"type":"module"}\n');

/** @type {esbuild.BuildOptions} */
const extensionConfig = {
  entryPoints: ['src/extension.ts'],
  bundle: true,
  platform: 'node',
  format: 'cjs',
  target: 'node18',
  outfile: 'dist/extension.js',
  external: ['vscode'],
  minify: production,
  sourcemap: true,
  logLevel: 'info',
};

/** @type {esbuild.BuildOptions} */
const webviewConfig = {
  entryPoints: ['webview/index.ts'],
  bundle: true,
  platform: 'browser',
  format: 'iife',
  target: 'es2022',
  outfile: 'dist/webview/main.js',
  minify: production,
  sourcemap: true,
  logLevel: 'info',
};

/** @type {esbuild.BuildOptions} */
const stylesConfig = {
  entryPoints: ['webview/styles.css'],
  bundle: true,
  outfile: 'dist/webview/styles.css',
  minify: production,
  sourcemap: !production,
  logLevel: 'info',
};

/** @type {esbuild.BuildOptions} */
const testHelpersConfig = {
  entryPoints: [
    'src/format.ts',
    'src/launcher.ts',
    'src/atcClient.ts',
    'src/starter.ts',
    'src/hostSecurity.ts',
    'src/pathPolicyCore.ts',
    'src/pendingEventQueue.ts',
    'webview/composer.ts',
    'webview/events.ts',
    'webview/markdown.ts',
    'webview/prompts.ts',
    'webview/timeline.ts',
    'webview/sheets.ts',
    'webview/highlight.ts',
    'webview/settings/providerDetail.ts',
    'webview/settings/quickPickers.ts',
    'webview/settings/modelEditor.ts',
    'webview/settings/generalTab.ts',
  ],
  bundle: true,
  platform: 'node',
  format: 'esm',
  target: 'node18',
  outdir: 'dist/test-lib',
  external: ['vscode'],
  sourcemap: true,
  logLevel: 'warning',
};

if (watch) {
  const contexts = await Promise.all([
    esbuild.context(extensionConfig),
    esbuild.context(webviewConfig),
    esbuild.context(stylesConfig),
    esbuild.context(testHelpersConfig),
  ]);
  await Promise.all(contexts.map((ctx) => ctx.watch()));
  console.log('[esbuild] watching extension, webview, styles, and test helpers...');
} else {
  await Promise.all([
    esbuild.build(extensionConfig),
    esbuild.build(webviewConfig),
    esbuild.build(stylesConfig),
    esbuild.build(testHelpersConfig),
  ]);
}
