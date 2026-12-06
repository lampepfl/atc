import { ChildProcess, spawn } from 'node:child_process';
import { EventEmitter } from 'node:events';
import { buildLaunchSpec, LaunchOptions, LaunchSpec } from './launcher';
import {
  ClientMessage,
  ConnectionStatus,
  ImageLimitsInfo,
  ReadyEvent,
  ServerEvent,
  SettingSpecInfo,
  SetupRequiredEvent,
  StateEvent,
} from './protocol';

export const EXPECTED_PROTOCOL_VERSION = 1;
export const DEFAULT_MAX_LINE_CHARS = 64 * 1024 * 1024;

export interface AtcClientEvents {
  status: [ConnectionStatus, string | undefined];
  event: [ServerEvent];
  ready: [ReadyEvent];
  state: [StateEvent];
  stderr: [string];
  exit: [number | null, NodeJS.Signals | null];
}

export interface ReadyCapabilities {
  settingSpecs?: SettingSpecInfo[];
  reasoningEfforts?: string[];
  imageLimits?: ImageLimitsInfo;
}

/**
 * Pure-Node JSONL line framer handling arbitrary chunk splits, CRLF endings,
 * O(n) incremental scanning, and bounded line length to prevent unbounded buffering.
 */
export class JsonlLineSplitter {
  private buffer = '';
  private discarding = false;
  private discardedChars = 0;

  constructor(
    private readonly maxLineChars = DEFAULT_MAX_LINE_CHARS,
    private readonly onOverflow?: (droppedChars: number) => void
  ) {}

  push(chunk: string): string[] {
    if (!chunk) {
      return [];
    }
    const lines: string[] = [];
    let pos = 0;

    while (pos < chunk.length) {
      if (this.discarding) {
        const nl = chunk.indexOf('\n', pos);
        if (nl === -1) {
          this.discardedChars += chunk.length - pos;
          return lines;
        }
        this.discardedChars += nl - pos;
        const dropped = this.discardedChars;
        this.discarding = false;
        this.discardedChars = 0;
        this.onOverflow?.(dropped);
        pos = nl + 1;
        continue;
      }

      const nl = chunk.indexOf('\n', pos);
      if (nl === -1) {
        const remaining = chunk.slice(pos);
        if (this.buffer.length + remaining.length > this.maxLineChars) {
          this.discarding = true;
          this.discardedChars = this.buffer.length + remaining.length;
          this.buffer = '';
        } else {
          this.buffer += remaining;
        }
        return lines;
      }

      const segment = chunk.slice(pos, nl);
      if (this.buffer.length + segment.length > this.maxLineChars) {
        const dropped = this.buffer.length + segment.length;
        this.buffer = '';
        this.onOverflow?.(dropped);
      } else {
        const raw = this.buffer.length > 0 ? this.buffer + segment : segment;
        this.buffer = '';
        const line = raw.endsWith('\r') ? raw.slice(0, -1) : raw;
        if (line.trim().length > 0) {
          lines.push(line);
        }
      }
      pos = nl + 1;
    }

    return lines;
  }

  flush(): string[] {
    if (this.discarding) {
      const dropped = this.discardedChars;
      this.discarding = false;
      this.discardedChars = 0;
      this.onOverflow?.(dropped);
      return [];
    }
    const rest = this.buffer.replace(/\r$/, '').trim();
    this.buffer = '';
    return rest.length > 0 ? [rest] : [];
  }
}

function isObjectRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function killProcessTree(child: ChildProcess, signal: NodeJS.Signals): void {
  if (process.platform === 'win32' && child.pid) {
    try {
      const killer = spawn('taskkill', ['/PID', String(child.pid), '/T', '/F'], {
        stdio: 'ignore',
        windowsHide: true,
      });
      killer.on('error', () => {
        try {
          child.kill(signal);
        } catch {
          // ignore
        }
      });
      return;
    } catch {
      // fall through to direct kill
    }
  } else if (process.platform !== 'win32' && child.pid) {
    try {
      process.kill(-child.pid, signal);
      return;
    } catch {
      // fall through to direct child.kill if process group already exited
    }
  }
  try {
    child.kill(signal);
  } catch {
    // ignore
  }
}

/** Manages a persistent `atc --ide` child process over UTF-8 JSONL stdin/stdout. */
export class AtcClient extends EventEmitter<AtcClientEvents> {
  private child: ChildProcess | undefined;
  private stopPromise: Promise<void> | undefined;
  private _status: ConnectionStatus = 'stopped';
  private _state: StateEvent | undefined;
  private _setupState: SetupRequiredEvent | undefined;
  private _readyCaps: ReadyCapabilities | undefined;
  private _launchSpec: LaunchSpec | undefined;
  private _version: string | undefined;
  private lastStateRevision = -1;
  private stopping = false;
  private preserveErrorOnStop = false;

  get status(): ConnectionStatus {
    return this._status;
  }

  get state(): StateEvent | undefined {
    return this._state;
  }

  get setupState(): SetupRequiredEvent | undefined {
    return this._setupState;
  }

  get readyCapabilities(): ReadyCapabilities | undefined {
    return this._readyCaps;
  }

  get version(): string | undefined {
    return this._version;
  }

  get launchDescription(): string | undefined {
    return this._launchSpec?.description;
  }

  get isRunning(): boolean {
    return this.child !== undefined && this.child.exitCode === null && !this.child.killed;
  }

  start(options: LaunchOptions): LaunchSpec {
    if (this.isRunning) {
      return this._launchSpec!;
    }
    this.stopping = false;
    this.preserveErrorOnStop = false;
    this.lastStateRevision = -1;

    let spec: LaunchSpec;
    try {
      spec = buildLaunchSpec(options, true);
    } catch (err) {
      const message = err instanceof Error ? err.message : String(err);
      this.setStatus('error', message);
      throw err;
    }

    this._launchSpec = spec;
    this.setStatus('starting', `Starting ATC (${spec.description})...`);

    const child = spawn(spec.command, spec.args, {
      cwd: spec.cwd,
      env: spec.env,
      stdio: ['pipe', 'pipe', 'pipe'],
      windowsHide: true,
      detached: process.platform !== 'win32',
      windowsVerbatimArguments: spec.windowsVerbatimArguments,
    });
    this.child = child;

    const splitter = new JsonlLineSplitter(DEFAULT_MAX_LINE_CHARS, (dropped) => {
      if (this.child === child) {
        this.emit('stderr', `[atcClient] dropped oversized stdout line (${dropped} chars)\n`);
      }
    });

    // Guard against asynchronous EPIPE / broken-pipe errors when writing to a dying backend.
    child.stdin?.on('error', (err: NodeJS.ErrnoException) => {
      if (this.child === child && !this.stopping) {
        this.emit('stderr', `[atcClient] stdin error: ${err.message}\n`);
      }
    });

    child.stdout?.setEncoding('utf8');
    child.stdout?.on('data', (chunk: string) => {
      if (this.child !== child) {
        return;
      }
      for (const line of splitter.push(chunk)) {
        this.handleLine(line);
      }
    });

    child.stderr?.setEncoding('utf8');
    child.stderr?.on('data', (chunk: string) => {
      if (this.child !== child) {
        return;
      }
      this.emit('stderr', chunk);
    });

    child.on('error', (err) => {
      if (this.child === child) {
        this.child = undefined;
        this._state = undefined;
        this._setupState = undefined;
        this._readyCaps = undefined;
        this.lastStateRevision = -1;
        this.setStatus('error', `Failed to launch ATC: ${err.message}`);
      }
    });

    child.on('close', (code, signal) => {
      if (this.child === child) {
        for (const line of splitter.flush()) {
          this.handleLine(line);
        }
        this.child = undefined;
        this._state = undefined;
        this._setupState = undefined;
        this._readyCaps = undefined;
        this.lastStateRevision = -1;
        if (this.stopping) {
          if (!this.preserveErrorOnStop) {
            this.setStatus('stopped');
          }
        } else if (code !== 0) {
          this.setStatus('error', `ATC exited unexpectedly (code=${code ?? 'null'}, signal=${signal ?? 'none'})`);
        } else {
          this.setStatus('stopped', 'ATC session ended');
        }
      }
      this.emit('exit', code, signal);
    });

    return spec;
  }

  send(message: ClientMessage): boolean {
    const child = this.child;
    if (!child || !child.stdin || child.stdin.destroyed || !child.stdin.writable || child.exitCode !== null) {
      return false;
    }
    try {
      child.stdin.write(`${JSON.stringify(message)}\n`, 'utf8', (err) => {
        if (err && this.child === child && !this.stopping) {
          this.emit('stderr', `[atcClient] async stdin write failed: ${err.message}\n`);
        }
      });
      return true;
    } catch (err) {
      this.emit('stderr', `[atcClient] failed to write to stdin: ${String(err)}\n`);
      return false;
    }
  }

  async stop(timeoutMs = 4000): Promise<void> {
    if (this.stopPromise) {
      return this.stopPromise;
    }
    const run = this.stopInternal(timeoutMs);
    this.stopPromise = run;
    const clear = () => {
      if (this.stopPromise === run) {
        this.stopPromise = undefined;
      }
    };
    void run.then(clear, clear);
    return run;
  }

  private async stopInternal(timeoutMs: number): Promise<void> {
    const child = this.child;
    const preserveError = this.preserveErrorOnStop;
    if (!child) {
      this._state = undefined;
      this._setupState = undefined;
      this._readyCaps = undefined;
      this.lastStateRevision = -1;
      if (!preserveError) {
        this.setStatus('stopped');
      }
      return;
    }
    this.stopping = true;
    this.send({ type: 'quit' });
    try {
      child.stdin?.end();
    } catch {
      // ignore
    }

    await new Promise<void>((resolve) => {
      if (child.exitCode !== null) {
        resolve();
        return;
      }
      let settled = false;
      let killTimer: NodeJS.Timeout | undefined;
      let finalTimer: NodeJS.Timeout | undefined;

      const finish = () => {
        if (settled) {
          return;
        }
        settled = true;
        clearTimeout(termTimer);
        if (killTimer) {
          clearTimeout(killTimer);
        }
        if (finalTimer) {
          clearTimeout(finalTimer);
        }
        resolve();
      };

      const termTimer = setTimeout(() => {
        if (child.exitCode !== null) {
          finish();
          return;
        }
        killProcessTree(child, 'SIGTERM');
        killTimer = setTimeout(() => {
          if (child.exitCode === null) {
            killProcessTree(child, 'SIGKILL');
          }
          // Allow a brief window for the OS to reap the killed process before resolving.
          finalTimer = setTimeout(finish, 1500);
        }, 1000);
      }, timeoutMs);

      child.once('close', finish);
    });

    if (this.child === child) {
      this.child = undefined;
    }
    this._state = undefined;
    this._setupState = undefined;
    this._readyCaps = undefined;
    this.lastStateRevision = -1;
    if (!preserveError) {
      this.setStatus('stopped');
    }
  }

  private setStatus(status: ConnectionStatus, message?: string): void {
    this._status = status;
    this.emit('status', status, message);
  }

  private checkProtocolVersion(protocolVersion: unknown, appVersion: unknown): boolean {
    if (protocolVersion === EXPECTED_PROTOCOL_VERSION) {
      return true;
    }
    const verText = typeof protocolVersion === 'number' ? String(protocolVersion) : 'missing';
    const cliText = typeof appVersion === 'string' && appVersion ? ` (${appVersion})` : '';
    const msg = `ATC CLI${cliText} uses IDE protocol v${verText}, but this extension expects v${EXPECTED_PROTOCOL_VERSION}. Update ATC and the VS Code extension together.`;
    this.emit('stderr', `[atcClient] ${msg}\n`);
    this.preserveErrorOnStop = true;
    this.setStatus('error', msg);
    void this.stop(1000);
    return false;
  }

  private handleLine(line: string): void {
    let parsed: unknown;
    try {
      parsed = JSON.parse(line);
    } catch {
      this.emit('stderr', `[atc stdout non-json] ${line}\n`);
      return;
    }
    if (!isObjectRecord(parsed) || typeof parsed.type !== 'string') {
      this.emit('stderr', `[atc stdout invalid event] ${line}\n`);
      return;
    }
    const event = parsed as unknown as ServerEvent;
    if (event.type === 'ready') {
      if (!this.checkProtocolVersion(parsed.protocolVersion, parsed.version)) {
        return;
      }
      if (!isObjectRecord(parsed.state) || !isObjectRecord(parsed.state.model)) {
        this.emit('stderr', `[atc stdout malformed ready state] ${line}\n`);
        return;
      }
      this._version = event.version;
      this._readyCaps = {
        settingSpecs: event.settingSpecs ?? event.state.settingSpecs,
        reasoningEfforts: event.reasoningEfforts ?? event.state.reasoningEfforts,
        imageLimits: event.imageLimits ?? event.state.imageLimits,
      };
      if (event.state.revision !== undefined) {
        this.lastStateRevision = event.state.revision;
      }
      this._state = event.state;
      this._setupState = undefined;
      this.setStatus('ready', `ATC ${event.version}`);
      this.emit('ready', event);
      this.emit('state', event.state);
    } else if (event.type === 'setup_required') {
      if (!this.checkProtocolVersion(parsed.protocolVersion, parsed.version)) {
        return;
      }
      this._version = event.version;
      this._state = undefined;
      this._setupState = event;
      this.setStatus('ready', `ATC ${event.version} (setup)`);
    } else if (event.type === 'state') {
      if (!isObjectRecord(parsed.model)) {
        this.emit('stderr', `[atc stdout malformed state] ${line}\n`);
        return;
      }
      if (event.revision !== undefined) {
        if (event.revision < this.lastStateRevision) {
          return;
        }
        this.lastStateRevision = event.revision;
      }
      if (event.settingSpecs || event.reasoningEfforts || event.imageLimits) {
        this._readyCaps = {
          settingSpecs: event.settingSpecs ?? this._readyCaps?.settingSpecs,
          reasoningEfforts: event.reasoningEfforts ?? this._readyCaps?.reasoningEfforts,
          imageLimits: event.imageLimits ?? this._readyCaps?.imageLimits,
        };
      }
      this._state = event;
      this.emit('state', event);
    }
    this.emit('event', event);
  }
}
