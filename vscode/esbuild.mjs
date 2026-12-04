import * as esbuild from 'esbuild';
import { copyFileSync, mkdirSync, writeFileSync } from 'node:fs';

const watch = process.argv.includes('--watch');

mkdirSync('dist/webview', { recursive: true });
mkdirSync('dist/test-lib', { recursive: true });
copyFileSync('webview/styles.css', 'dist/webview/styles.css');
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
  sourcemap: true,
  logLevel: 'info',
};

/** @type {esbuild.BuildOptions} */
const testHelpersConfig = {
  entryPoints: [
    'src/launcher.ts',
    'src/atcClient.ts',
    'src/starter.ts',
    'src/hostSecurity.ts',
    'webview/markdown.ts',
    'webview/highlight.ts',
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
  const [extCtx, webCtx] = await Promise.all([
    esbuild.context(extensionConfig),
    esbuild.context(webviewConfig),
  ]);
  await Promise.all([extCtx.watch(), webCtx.watch()]);
  console.log('[esbuild] watching extension and webview...');
} else {
  await Promise.all([
    esbuild.build(extensionConfig),
    esbuild.build(webviewConfig),
    esbuild.build(testHelpersConfig),
  ]);
}
