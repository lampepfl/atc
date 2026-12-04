import { ChildProcess, spawn } from 'node:child_process';
import { EventEmitter } from 'node:events';
import { buildLaunchSpec, LaunchOptions, LaunchSpec } from './launcher';
import { ClientMessage, ConnectionStatus, ReadyEvent, ServerEvent, SetupRequiredEvent, StateEvent } from './protocol';

export interface AtcClientEvents {
  status: [ConnectionStatus, string | undefined];
  event: [ServerEvent];
  ready: [ReadyEvent];
  state: [StateEvent];
  stderr: [string];
  exit: [number | null, NodeJS.Signals | null];
}

/** Pure-Node JSONL line framer that handles arbitrary chunk splits and CRLF endings. */
export class JsonlLineSplitter {
  private buffer = '';

  push(chunk: string): string[] {
    this.buffer += chunk;
    const lines: string[] = [];
    let newlineIndex = this.buffer.indexOf('\n');
    while (newlineIndex >= 0) {
      const line = this.buffer.slice(0, newlineIndex).replace(/\r$/, '');
      this.buffer = this.buffer.slice(newlineIndex + 1);
      if (line.trim().length > 0) {
        lines.push(line);
      }
      newlineIndex = this.buffer.indexOf('\n');
    }
    return lines;
  }

  flush(): string[] {
    const rest = this.buffer.replace(/\r$/, '').trim();
    this.buffer = '';
    return rest.length > 0 ? [rest] : [];
  }
}

/** Manages a persistent `atc --ide` child process over UTF-8 JSONL stdin/stdout. */
export class AtcClient extends EventEmitter {
  private child: ChildProcess | undefined;
  private splitter = new JsonlLineSplitter();
  private _status: ConnectionStatus = 'stopped';
  private _state: StateEvent | undefined;
  private _setupState: SetupRequiredEvent | undefined;
  private _launchSpec: LaunchSpec | undefined;
  private _version: string | undefined;
  private stopping = false;

  get status(): ConnectionStatus {
    return this._status;
  }

  get state(): StateEvent | undefined {
    return this._state;
  }

  get setupState(): SetupRequiredEvent | undefined {
    return this._setupState;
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
    this.splitter = new JsonlLineSplitter();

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
    });
    this.child = child;

    child.stdout?.setEncoding('utf8');
    child.stdout?.on('data', (chunk: string) => {
      for (const line of this.splitter.push(chunk)) {
        this.handleLine(line);
      }
    });

    child.stderr?.setEncoding('utf8');
    child.stderr?.on('data', (chunk: string) => {
      this.emit('stderr', chunk);
    });

    child.on('error', (err) => {
      if (this.child === child) {
        this.child = undefined;
        this.setStatus('error', `Failed to launch ATC: ${err.message}`);
      }
    });

    child.on('close', (code, signal) => {
      for (const line of this.splitter.flush()) {
        this.handleLine(line);
      }
      if (this.child === child) {
        this.child = undefined;
        if (this.stopping) {
          this.setStatus('stopped');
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
    if (!child || !child.stdin || child.stdin.destroyed || child.exitCode !== null) {
      return false;
    }
    try {
      child.stdin.write(`${JSON.stringify(message)}\n`, 'utf8');
      return true;
    } catch (err) {
      this.emit('stderr', `[atcClient] failed to write to stdin: ${String(err)}\n`);
      return false;
    }
  }

  async stop(timeoutMs = 4000): Promise<void> {
    const child = this.child;
    if (!child) {
      this.setStatus('stopped');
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
      const timer = setTimeout(() => {
        try {
          child.kill('SIGTERM');
        } catch {
          // ignore
        }
        setTimeout(() => {
          if (child.exitCode === null) {
            try {
              child.kill('SIGKILL');
            } catch {
              // ignore
            }
          }
          resolve();
        }, 1000);
      }, timeoutMs);

      child.once('close', () => {
        clearTimeout(timer);
        resolve();
      });
    });

    if (this.child === child) {
      this.child = undefined;
    }
    this._state = undefined;
    this._setupState = undefined;
    this.setStatus('stopped');
  }

  private setStatus(status: ConnectionStatus, message?: string): void {
    this._status = status;
    this.emit('status', status, message);
  }

  private handleLine(line: string): void {
    let parsed: unknown;
    try {
      parsed = JSON.parse(line);
    } catch {
      this.emit('stderr', `[atc stdout non-json] ${line}\n`);
      return;
    }
    if (!parsed || typeof parsed !== 'object' || typeof (parsed as { type?: unknown }).type !== 'string') {
      this.emit('stderr', `[atc stdout invalid event] ${line}\n`);
      return;
    }
    const event = parsed as ServerEvent;
    if (event.type === 'ready') {
      this._version = event.version;
      this._state = event.state;
      this._setupState = undefined;
      this.setStatus('ready', `ATC ${event.version}`);
      this.emit('ready', event);
      this.emit('state', event.state);
    } else if (event.type === 'setup_required') {
      this._version = event.version;
      this._state = undefined;
      this._setupState = event;
      this.setStatus('ready', `ATC ${event.version} (setup)`);
    } else if (event.type === 'state') {
      this._state = event;
      this.emit('state', event);
    }
    this.emit('event', event);
  }
}
