import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';

export interface LaunchOptions {
  executablePath?: string;
  useCheckoutLauncher?: boolean;
  workspaceRoot: string;
  model?: string;
  mode?: string;
  configPath?: string;
  jvmMaxHeap?: string;
  extraArgs?: string[];
  platform?: NodeJS.Platform;
  env?: NodeJS.ProcessEnv;
}

/** True when `extraArgs` passes `--approve-all`, which bypasses ATC's trust and permission prompts. */
export function hasApproveAllArg(extraArgs?: string[]): boolean {
  return (extraArgs ?? []).some((arg) => {
    const trimmed = arg.trim();
    return trimmed === '--approve-all' || trimmed.startsWith('--approve-all=');
  });
}

export interface LaunchSpec {
  command: string;
  args: string[];
  cwd: string;
  env: NodeJS.ProcessEnv;
  description: string;
}

const DEFAULT_JVM_OPTS = ['-Xms256m', '-Xmx2g', '-Xss4m', '-XX:-UsePerfData'];

function isExecutableFile(filePath: string, platform: NodeJS.Platform): boolean {
  try {
    const stat = fs.statSync(filePath);
    if (!stat.isFile()) {
      return false;
    }
    if (platform === 'win32') {
      return true;
    }
    fs.accessSync(filePath, fs.constants.X_OK);
    return true;
  } catch {
    return false;
  }
}

function findOnPath(binaryName: string, env: NodeJS.ProcessEnv, platform: NodeJS.Platform): string | undefined {
  const pathValue = env.PATH ?? env.Path ?? '';
  const dirs = pathValue.split(path.delimiter).filter(Boolean);
  // On Windows, ignore extensionless scripts (e.g. Unix shell wrappers) and prefer native/PowerShell
  // launchers ahead of `.cmd` wrappers, which Node's shell-free `spawn` cannot run directly.
  const candidates =
    platform === 'win32'
      ? [`${binaryName}.exe`, `${binaryName}.ps1`, `${binaryName}.cmd`, `${binaryName}.bat`]
      : [binaryName];
  for (const dir of dirs) {
    for (const candidate of candidates) {
      const full = path.join(dir, candidate);
      if (isExecutableFile(full, platform)) {
        return full;
      }
    }
  }
  return undefined;
}

function expandHome(value: string, homeDir: string): string {
  if (value === '~') {
    return homeDir;
  }
  if (value.startsWith('~/') || value.startsWith('~\\')) {
    return path.join(homeDir, value.slice(2));
  }
  return value;
}

/** Resolve how to invoke ATC (`atc`, `start.sh`, `atc.jar`, etc.) for the current workspace. */
export function resolveAtcExecutable(options: LaunchOptions): string | undefined {
  const platform = options.platform ?? process.platform;
  const env = options.env ?? process.env;
  const home = os.homedir();

  const configured = options.executablePath?.trim();
  if (configured) {
    const expanded = expandHome(configured, home);
    const resolved = path.isAbsolute(expanded)
      ? expanded
      : path.resolve(options.workspaceRoot, expanded);
    if (fs.existsSync(resolved)) {
      return resolved;
    }
    // Allow a bare command name on PATH (e.g. "atc")
    const onPath = findOnPath(configured, env, platform);
    if (onPath) {
      return onPath;
    }
    return undefined;
  }

  // 1. Optional ATC source checkout in the workspace (opt-in only so workspace files cannot
  //    shadow an installed ATC binary unexpectedly).
  const checkoutDistJar = path.join(options.workspaceRoot, 'out', 'dist.dest', 'atc.jar');
  const checkoutStart =
    platform === 'win32'
      ? path.join(options.workspaceRoot, 'start.ps1')
      : path.join(options.workspaceRoot, 'start.sh');
  const checkoutWrapper =
    platform === 'win32'
      ? path.join(options.workspaceRoot, 'atc.ps1')
      : path.join(options.workspaceRoot, 'atc');
  const hasBuildMill =
    options.useCheckoutLauncher === true && fs.existsSync(path.join(options.workspaceRoot, 'build.mill'));
  if (hasBuildMill && fs.existsSync(checkoutDistJar) && fs.existsSync(checkoutStart)) {
    return checkoutStart;
  }

  // 2. Installed `atc` on PATH.
  const onPath = findOnPath('atc', env, platform);
  if (onPath) {
    return onPath;
  }

  // 3. Default `atc setup` install location (~/.local/bin/atc or %USERPROFILE%\.atc\bin\atc.ps1).
  const defaultInstalled =
    platform === 'win32'
      ? [
          path.join(home, '.atc', 'bin', 'atc.ps1'),
          path.join(home, '.atc', 'bin', 'atc.cmd'),
        ]
      : [path.join(home, '.local', 'bin', 'atc')];
  for (const candidate of defaultInstalled) {
    if (isExecutableFile(candidate, platform)) {
      return candidate;
    }
  }

  // 4. Optional checkout wrapper (only when opt-in) or cached release JARs directly.
  if (hasBuildMill && isExecutableFile(checkoutWrapper, platform)) {
    return checkoutWrapper;
  }
  const cachedJar = path.join(home, '.atc', 'jars', 'atc.jar');
  if (fs.existsSync(cachedJar)) {
    return cachedJar;
  }

  return undefined;
}

/** Build the concrete process command, arguments, and environment for launching `atc --ide`. */
export function buildLaunchSpec(options: LaunchOptions, ideMode = true): LaunchSpec {
  const platform = options.platform ?? process.platform;
  const env: NodeJS.ProcessEnv = {
    ...(options.env ?? process.env),
    ATC_CHECK_UPDATES: '0',
  };

  const executable = resolveAtcExecutable(options);
  if (!executable) {
    throw new Error(
      'Could not find ATC executable. Install ATC (`./atc setup`), add `atc` to PATH, or set `atc.executablePath` in VS Code settings.'
    );
  }

  const atcArgs: string[] = [];
  if (ideMode) {
    atcArgs.push('--ide');
  }
  atcArgs.push('-C', options.workspaceRoot);

  const model = options.model?.trim();
  if (model) {
    atcArgs.push('-m', model);
  }
  const mode = options.mode?.trim();
  if (mode) {
    atcArgs.push('--mode', mode);
  }
  const configPath = options.configPath?.trim();
  if (configPath) {
    const resolvedConfig = path.isAbsolute(configPath)
      ? configPath
      : path.resolve(options.workspaceRoot, configPath);
    atcArgs.push('-c', resolvedConfig);
  }
  if (options.extraArgs && options.extraArgs.length > 0) {
    atcArgs.push(...options.extraArgs);
  }

  const maxHeap = options.jvmMaxHeap?.trim();
  const heapFlag = maxHeap ? (maxHeap.startsWith('-Xmx') ? maxHeap : `-Xmx${maxHeap}`) : undefined;

  const lower = executable.toLowerCase();
  if (lower.endsWith('.jar')) {
    const libJar = path.join(path.dirname(executable), 'atc-lib.jar');
    const jvmArgs = [
      ...DEFAULT_JVM_OPTS,
      ...(heapFlag ? [heapFlag] : []),
      '-Dfile.encoding=UTF-8',
      ...(fs.existsSync(libJar) ? [`-Datc.lib.classpath=${libJar}`] : []),
      '-jar',
      executable,
      ...atcArgs,
    ];
    return {
      command: 'java',
      args: jvmArgs,
      cwd: options.workspaceRoot,
      env,
      description: `java -jar ${path.basename(executable)}`,
    };
  }

  // For `start.sh` / `start.ps1` inside a repo checkout, skip rebuilding during IDE startup if JARs
  // already exist unless the user explicitly overrides ATC_SKIP_BUILD.
  const baseName = path.basename(executable).toLowerCase();
  if ((baseName === 'start.sh' || baseName === 'start.ps1') && env.ATC_SKIP_BUILD === undefined) {
    const distDir = path.join(path.dirname(executable), 'out', 'dist.dest');
    if (fs.existsSync(path.join(distDir, 'atc.jar')) && fs.existsSync(path.join(distDir, 'atc-lib.jar'))) {
      env.ATC_SKIP_BUILD = '1';
    }
  }

  if (lower.endsWith('.ps1')) {
    const psArgs = [
      '-NoProfile',
      '-ExecutionPolicy',
      'Bypass',
      '-File',
      executable,
      ...(heapFlag ? [heapFlag] : []),
      ...atcArgs,
    ];
    return {
      command: platform === 'win32' ? 'powershell.exe' : 'pwsh',
      args: psArgs,
      cwd: options.workspaceRoot,
      env,
      description: executable,
    };
  }

  if (platform === 'win32' && (lower.endsWith('.cmd') || lower.endsWith('.bat'))) {
    // Node's shell-free `spawn` rejects `.cmd`/`.bat` directly (CVE-2024-27980); invoke via cmd.exe.
    return {
      command: env.ComSpec || 'cmd.exe',
      args: ['/d', '/s', '/c', executable, ...(heapFlag ? [heapFlag] : []), ...atcArgs],
      cwd: options.workspaceRoot,
      env,
      description: executable,
    };
  }

  if (lower.endsWith('.sh') && !isExecutableFile(executable, platform)) {
    return {
      command: 'sh',
      args: [executable, ...(heapFlag ? [heapFlag] : []), ...atcArgs],
      cwd: options.workspaceRoot,
      env,
      description: executable,
    };
  }

  return {
    command: executable,
    args: [...(heapFlag ? [heapFlag] : []), ...atcArgs],
    cwd: options.workspaceRoot,
    env,
    description: executable,
  };
}
