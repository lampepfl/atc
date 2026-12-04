import { hasApproveAllArg, LaunchOptions, LaunchSpec } from './launcher';

export interface ManagedClient {
  readonly isRunning: boolean;
  start(options: LaunchOptions): LaunchSpec;
  stop(): Promise<void>;
}

export interface LifecycleHooks {
  client: ManagedClient;
  resolveLaunchOptions(): Promise<LaunchOptions | undefined>;
  confirmApproveAll(): Promise<boolean>;
  onLaunched?(spec: LaunchSpec): void;
  onLaunchError?(message: string): void;
}

export interface ManagedLifecycle {
  ensureStarted(): Promise<void>;
  restart(): Promise<void>;
}

/**
 * Serializes backend start and restart operations cleanly so:
 * - Concurrent `ensureStarted()` calls share one in-flight launch attempt.
 * - Completed or failed launches always clear the in-flight slot, so subsequent
 *   restarts or retries after fixing settings always launch a fresh process.
 * - `--approve-all` in `extraArgs` requires explicit user confirmation once per session.
 */
export function createBackendLifecycle(hooks: LifecycleHooks): ManagedLifecycle {
  let inFlightStart: Promise<void> | undefined;
  let approveAllConfirmed = false;

  const ensureStarted = (): Promise<void> => {
    if (hooks.client.isRunning) {
      return Promise.resolve();
    }
    if (inFlightStart) {
      return inFlightStart;
    }

    const run = (async () => {
      try {
        const options = await hooks.resolveLaunchOptions();
        if (!options) {
          return;
        }
        if (hasApproveAllArg(options.extraArgs) && !approveAllConfirmed) {
          const ok = await hooks.confirmApproveAll();
          if (!ok) {
            return;
          }
          approveAllConfirmed = true;
        }
        const spec = hooks.client.start(options);
        hooks.onLaunched?.(spec);
      } catch (err) {
        const message = err instanceof Error ? err.message : String(err);
        hooks.onLaunchError?.(message);
        throw err;
      }
    })();

    inFlightStart = run;
    // Clear after settlement without creating a derived unhandled-rejection promise.
    const clear = () => {
      if (inFlightStart === run) {
        inFlightStart = undefined;
      }
    };
    void run.then(clear, clear);
    return run;
  };

  const restart = async (): Promise<void> => {
    if (inFlightStart) {
      try {
        await inFlightStart;
      } catch {
        // Proceed with restart after a failed launch attempt.
      }
    }
    await hooks.client.stop();
    await ensureStarted();
  };

  return { ensureStarted, restart };
}
