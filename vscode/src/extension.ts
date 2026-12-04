import * as os from 'node:os';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { AtcChatViewProvider, BackendStarter } from './chatViewProvider';
import { registerCommands } from './commands';
import { LaunchOptions } from './launcher';
import { AtcStatusBar } from './statusBar';

let activeClient: AtcClient | undefined;

export function activate(context: vscode.ExtensionContext): void {
  const outputChannel = vscode.window.createOutputChannel('ATC');
  const client = new AtcClient();
  activeClient = client;

  client.on('stderr', (chunk: string) => {
    outputChannel.append(chunk);
  });

  client.on('status', (status, message) => {
    if (message) {
      outputChannel.appendLine(`[atc] (${status}) ${message}`);
    }
  });

  const getWorkspaceRoot = (): string => {
    const folders = vscode.workspace.workspaceFolders;
    if (folders && folders.length > 0 && folders[0]) {
      return folders[0].uri.fsPath;
    }
    return os.homedir();
  };

  const getLaunchOptions = (): LaunchOptions => {
    const cfg = vscode.workspace.getConfiguration('atc');
    return {
      executablePath: cfg.get<string>('executablePath', ''),
      workspaceRoot: getWorkspaceRoot(),
      model: cfg.get<string>('model', ''),
      mode: cfg.get<string>('mode', ''),
      configPath: cfg.get<string>('configPath', ''),
      jvmMaxHeap: cfg.get<string>('jvmMaxHeap', ''),
      extraArgs: cfg.get<string[]>('extraArgs', []),
    };
  };

  let startPromise: Promise<void> | undefined;

  const starter: BackendStarter = {
    getWorkspaceRoot,
    ensureStarted: async () => {
      if (client.isRunning) {
        return;
      }
      if (startPromise) {
        return startPromise;
      }
      startPromise = (async () => {
        try {
          const spec = client.start(getLaunchOptions());
          outputChannel.appendLine(`[atc] launched: ${spec.command} ${spec.args.join(' ')}`);
        } catch (err) {
          const message = err instanceof Error ? err.message : String(err);
          outputChannel.appendLine(`[atc] launch failed: ${message}`);
          void vscode.window
            .showErrorMessage(message, 'Open ATC Settings')
            .then((choice) => {
              if (choice === 'Open ATC Settings') {
                void vscode.commands.executeCommand('workbench.action.openSettings', 'atc.executablePath');
              }
            });
          throw err;
        } finally {
          startPromise = undefined;
        }
      })();
      return startPromise;
    },
    restart: async () => {
      await client.stop();
      await starter.ensureStarted();
    },
  };

  const chatView = new AtcChatViewProvider(context.extensionUri, client, starter);
  const statusBar = new AtcStatusBar(client);

  context.subscriptions.push(
    outputChannel,
    chatView,
    statusBar,
    vscode.window.registerWebviewViewProvider(AtcChatViewProvider.viewType, chatView, {
      webviewOptions: { retainContextWhenHidden: true },
    }),
    {
      dispose: () => {
        void client.stop();
      },
    }
  );

  registerCommands(context, {
    client,
    chatView,
    starter,
    outputChannel,
    getLaunchOptions,
  });
}

export async function deactivate(): Promise<void> {
  if (activeClient) {
    await activeClient.stop();
    activeClient = undefined;
  }
}
