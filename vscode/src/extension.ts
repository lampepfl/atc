import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { AtcChatViewProvider, BackendStarter } from './chatViewProvider';
import { registerCommands, showSavedSessionsQuickPick } from './commands';
import { hasApproveAllArg, LaunchOptions } from './launcher';
import { SavedSessionSummary } from './protocol';
import { createBackendLifecycle } from './starter';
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

  let boundWorkspaceRoot: string | undefined;

  const getActiveWorkspaceFolder = (): string | undefined => {
    const folders = vscode.workspace.workspaceFolders;
    if (!folders || folders.length === 0) {
      return boundWorkspaceRoot;
    }
    if (boundWorkspaceRoot && folders.some((f) => f.uri.fsPath === boundWorkspaceRoot)) {
      return boundWorkspaceRoot;
    }
    const activeUri = vscode.window.activeTextEditor?.document.uri;
    if (activeUri) {
      const owning = vscode.workspace.getWorkspaceFolder(activeUri);
      if (owning) {
        return owning.uri.fsPath;
      }
    }
    return folders[0]?.uri.fsPath;
  };

  const resolveWorkspaceRoot = async (interactive: boolean): Promise<string | undefined> => {
    const existing = getActiveWorkspaceFolder();
    if (existing) {
      boundWorkspaceRoot = existing;
      return existing;
    }
    if (!interactive) {
      return undefined;
    }
    const picked = await vscode.window.showOpenDialog({
      title: 'Select a workspace folder for ATC',
      openLabel: 'Use Folder for ATC',
      canSelectFiles: false,
      canSelectFolders: true,
      canSelectMany: false,
    });
    if (picked && picked[0]) {
      boundWorkspaceRoot = picked[0].fsPath;
      return boundWorkspaceRoot;
    }
    return undefined;
  };

  const buildOptionsForRoot = (workspaceRoot: string): LaunchOptions => {
    const cfg = vscode.workspace.getConfiguration('atc');
    return {
      executablePath: cfg.get<string>('executablePath', ''),
      useCheckoutLauncher: cfg.get<boolean>('useCheckoutLauncher', false),
      workspaceRoot,
      model: cfg.get<string>('model', ''),
      mode: cfg.get<string>('mode', ''),
      configPath: cfg.get<string>('configPath', ''),
      jvmMaxHeap: cfg.get<string>('jvmMaxHeap', ''),
      extraArgs: cfg.get<string[]>('extraArgs', []),
    };
  };

  const confirmApproveAll = async (): Promise<boolean> => {
    const choice = await vscode.window.showWarningMessage(
      'ATC is configured with --approve-all in atc.extraArgs.',
      {
        modal: true,
        detail:
          'Launching with --approve-all disables project trust checks and automatically approves all file, command, network, and skill permission prompts.',
      },
      'Launch with --approve-all'
    );
    return choice === 'Launch with --approve-all';
  };

  const lifecycle = createBackendLifecycle({
    client,
    resolveLaunchOptions: async () => {
      const root = await resolveWorkspaceRoot(false);
      if (!root) {
        const picked = await vscode.window.showInformationMessage(
          'Open a workspace folder before starting ATC (ATC will not silently start in your home directory).',
          'Select Folder…'
        );
        if (picked !== 'Select Folder…') {
          return undefined;
        }
        const chosen = await resolveWorkspaceRoot(true);
        if (!chosen) {
          return undefined;
        }
        return buildOptionsForRoot(chosen);
      }
      return buildOptionsForRoot(root);
    },
    confirmApproveAll,
    onLaunched: (spec) => {
      outputChannel.appendLine(`[atc] launched: ${spec.command} ${spec.args.join(' ')}`);
    },
    onLaunchError: (message) => {
      outputChannel.appendLine(`[atc] launch failed: ${message}`);
      void vscode.window
        .showErrorMessage(message, 'Open ATC Settings')
        .then((choice) => {
          if (choice === 'Open ATC Settings') {
            void vscode.commands.executeCommand('workbench.action.openSettings', 'atc.executablePath');
          }
        });
    },
  });

  const starter: BackendStarter = {
    getWorkspaceRoot: () => getActiveWorkspaceFolder(),
    ensureStarted: () => lifecycle.ensureStarted(),
    restart: () => lifecycle.restart(),
  };

  const pendingResumeRequests = new Set<string>();

  const chatView = new AtcChatViewProvider(context.extensionUri, client, starter, {
    onSessionsList: (sessions: SavedSessionSummary[], requestId?: string) => {
      if (requestId && pendingResumeRequests.has(requestId)) {
        return;
      }
      if (!requestId && pendingResumeRequests.size > 0) {
        return;
      }
      void showSavedSessionsQuickPick(sessions, client, chatView);
    },
  });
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
    getLaunchOptions: async () => {
      const root = await resolveWorkspaceRoot(true);
      if (!root) {
        return undefined;
      }
      const opts = buildOptionsForRoot(root);
      if (hasApproveAllArg(opts.extraArgs) && !(await confirmApproveAll())) {
        return undefined;
      }
      return opts;
    },
    pendingResumeRequests,
  });
}

export async function deactivate(): Promise<void> {
  if (activeClient) {
    await activeClient.stop();
    activeClient = undefined;
  }
}
