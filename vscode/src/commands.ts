import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { AtcChatViewProvider, BackendStarter } from './chatViewProvider';
import { projectSettingsTarget } from './format';
import { sanitizeUiText } from './hostSecurity';
import { buildLaunchSpec, LaunchOptions } from './launcher';
import { confirmEditorContentAccess } from './pathPolicyGuard';
import { ClientMessage, ConnectionStatus, ModeArg, ModelSpecInfo, SavedSessionSummary } from './protocol';
import { requestReply } from './serverRequest';
import { editorPath, formatEditorSelection } from './workspaceContext';

export interface CommandDeps {
  client: AtcClient;
  chatView: AtcChatViewProvider;
  starter: BackendStarter;
  outputChannel: vscode.OutputChannel;
  getLaunchOptions: () => Promise<LaunchOptions | undefined>;
  pendingResumeRequests?: Set<string>;
}

/** Shared QuickPick flow for both `ATC: Resume Saved Session` and `/resume` typed in chat. */
export async function showSavedSessionsQuickPick(
  sessions: SavedSessionSummary[],
  client: AtcClient,
  chatView: AtcChatViewProvider
): Promise<void> {
  if (sessions.length === 0) {
    void vscode.window.showInformationMessage('No saved ATC sessions found.');
    return;
  }

  const picked = await vscode.window.showQuickPick(
    sessions.map((s) => ({
      label: `${s.isCurrentDirectory ? '$(folder-active) [this workspace] ' : ''}${sanitizeUiText(s.preview) || '(no request)'}`,
      description: `${s.age} · ${s.messages} msgs · ${s.model}`,
      detail: s.cwd ?? s.path,
      rawPath: s.rawPath,
    })),
    {
      title: 'ATC: Resume Saved Session',
      matchOnDescription: true,
      matchOnDetail: true,
    }
  );
  if (picked) {
    await chatView.reveal();
    client.send({ type: 'resume_session', path: picked.rawPath });
  }
}

function modelItem(m: ModelSpecInfo, active?: string, classified?: string) {
  const description = [
    m.displayName ?? (m.modelId !== m.alias ? m.modelId : ''),
    m.ref === active ? '• active' : '',
    m.ref === classified ? '• classified' : '',
    m.unavailableReason ? `• unavailable (${m.unavailableReason})` : '',
  ].filter(Boolean).join(' ');
  return { label: m.ref, description, ref: m.ref };
}

let listSessionsSeq = 0;

/** Register all native VS Code commands contributed by the ATC extension. */
export function registerCommands(context: vscode.ExtensionContext, deps: CommandDeps): void {
  const { client, chatView, starter, outputChannel, getLaunchOptions, pendingResumeRequests } = deps;

  const waitForInitialState = (): Promise<void> => {
    if (client.state || !client.isRunning || client.status === 'error' || client.status === 'stopped') {
      return Promise.resolve();
    }
    return new Promise((resolve) => {
      const done = () => {
        clearTimeout(timer);
        client.off('state', done);
        client.off('status', onStatus);
        resolve();
      };
      const onStatus = (status: ConnectionStatus) => {
        if (status === 'error' || status === 'stopped') {
          done();
        }
      };
      const timer = setTimeout(done, 4000);
      client.on('state', done);
      client.on('status', onStatus);
    });
  };

  const ensureReady = async (): Promise<boolean> => {
    if (!client.isRunning) {
      try {
        await starter.ensureStarted();
      } catch {
        return false;
      }
    }
    return true;
  };

  const readyCommand = (name: string, run: () => Promise<void>) =>
    vscode.commands.registerCommand(name, async () => {
      if (await ensureReady()) {
        await run();
      }
    });

  const stateCommand = (name: string, run: () => Promise<void>) =>
    readyCommand(name, async () => {
      await waitForInitialState();
      await run();
    });

  const panelCommand = (name: string, panel: 'providers' | 'permissions' | 'skills') =>
    vscode.commands.registerCommand(name, async () => {
      await chatView.reveal();
      if (await ensureReady()) {
        chatView.openPanel(panel);
      }
    });

  const editorAccess = async (editor: vscode.TextEditor, label: string, mode: 'draft' | 'send' = 'send') => {
    if (mode === 'send') {
      await chatView.reveal();
      if (!(await ensureReady())) {
        return false;
      }
    }
    return confirmEditorContentAccess(client, starter.getWorkspaceRoot(), editor.document.uri, label);
  };

  context.subscriptions.push(
    vscode.commands.registerCommand('atc.openChat', async () => {
      await chatView.reveal();
      await ensureReady();
    }),

    vscode.commands.registerCommand('atc.sendSelection', async () => {
      const editor = vscode.window.activeTextEditor;
      if (!editor || editor.selection.isEmpty) {
        void vscode.window.showInformationMessage('Select some code first to send to ATC.');
        return;
      }
      if (!(await editorAccess(editor, 'Send Selection to Chat', 'draft'))) {
        return;
      }
      const { block } = formatEditorSelection(editor, starter.getWorkspaceRoot());
      await chatView.reveal();
      chatView.insertInput(`Regarding ${block}\n\n`, false);
    }),

    vscode.commands.registerCommand('atc.explainSelection', async () => {
      const editor = vscode.window.activeTextEditor;
      if (!editor || editor.selection.isEmpty) {
        void vscode.window.showInformationMessage('Select some code first to explain.');
        return;
      }
      if (!(await editorAccess(editor, 'Explain Selection'))) {
        return;
      }
      const { block } = formatEditorSelection(editor, starter.getWorkspaceRoot());
      client.send({ type: 'prompt', text: `Explain this code in ${block}` });
    }),

    vscode.commands.registerCommand('atc.fixDiagnostics', async () => {
      const editor = vscode.window.activeTextEditor;
      if (!editor) {
        void vscode.window.showInformationMessage('Open a file to inspect diagnostics.');
        return;
      }
      const diagnostics = vscode.languages
        .getDiagnostics(editor.document.uri)
        .filter((d) => d.severity <= vscode.DiagnosticSeverity.Warning);
      if (diagnostics.length === 0) {
        void vscode.window.showInformationMessage('No errors or warnings in the active file.');
        return;
      }
      if (!(await editorAccess(editor, 'Fix Diagnostics in File'))) {
        return;
      }
      const rel = editorPath(editor, starter.getWorkspaceRoot());
      const formatted = diagnostics
        .slice(0, 20)
        .map((d) => {
          const sev = d.severity === vscode.DiagnosticSeverity.Error ? 'Error' : 'Warning';
          const line = d.range.start.line + 1;
          return `- ${sev} at line ${line}: ${d.message}`;
        })
        .join('\n');
      client.send({
        type: 'prompt',
        text: `Investigate and fix these diagnostics in \`${rel}\`:\n${formatted}`,
      });
    }),

    vscode.commands.registerCommand('atc.runSelectionInRepl', async () => {
      const editor = vscode.window.activeTextEditor;
      if (!editor || editor.selection.isEmpty) {
        void vscode.window.showInformationMessage('Select Scala code to evaluate in the ATC REPL.');
        return;
      }
      const code = editor.document.getText(editor.selection).trim();
      if (!code) {
        return;
      }
      if (!(await editorAccess(editor, 'Run Selection in ATC Scala REPL'))) {
        return;
      }
      client.send({ type: 'run_scala', code });
    }),

    readyCommand('atc.switchMode', async () => {
      const current = client.state?.mode;
      const items: Array<vscode.QuickPickItem & { mode: ModeArg }> = [
        {
          label: '$(lock) read-only',
          description: current === 'read-only' ? '(active)' : 'Read files, print output, ask questions only',
          mode: 'readonly',
        },
        {
          label: '$(shield) local',
          description: current === 'local' ? '(active)' : 'Read/write files and run permitted commands (no network)',
          mode: 'local',
        },
        {
          label: '$(globe) full',
          description: current === 'full' ? '(active)' : 'Read/write files, run commands, and reach permitted hosts',
          mode: 'full',
        },
      ];
      const picked = await vscode.window.showQuickPick(items, {
        title: 'ATC: Switch Sandbox Mode (restarts REPL, keeps conversation)',
        placeHolder: `Current mode: ${current ?? 'unknown'}`,
      });
      if (picked) {
        client.send({ type: 'set_mode', mode: picked.mode });
      }
    }),

    stateCommand('atc.switchModel', async () => {
      const state = client.state;
      if (!state || state.models.length === 0) {
        void vscode.window.showInformationMessage('No models available yet. Wait for ATC to finish starting.');
        return;
      }
      const items = state.models.map((m) => modelItem(m, state.model.ref, state.classifiedModel?.ref));
      const picked = await vscode.window.showQuickPick(items, {
        title: 'ATC: Switch Agent Model',
        placeHolder: `Current model: ${state.model.ref}`,
        matchOnDescription: true,
      });
      if (picked) {
        client.send({ type: 'set_model', model: picked.ref });
      }
    }),

    stateCommand('atc.switchEffort', async () => {
      const model = client.state?.model;
      if (!model || model.efforts.length === 0) {
        void vscode.window.showInformationMessage(`${model?.ref ?? 'Current model'} does not expose reasoning effort choices.`);
        return;
      }
      const picked = await vscode.window.showQuickPick(
        model.efforts.map((level) => ({
          label: level,
          description: level === model.effort ? '(active)' : undefined,
        })),
        {
          title: `ATC: Reasoning Effort (${model.ref})`,
          placeHolder: `Current effort: ${model.effort}`,
        }
      );
      if (picked) {
        client.send({ type: 'set_effort', effort: picked.label });
      }
    }),

    stateCommand('atc.switchClassifiedModel', async () => {
      const state = client.state;
      if (!state) {
        return;
      }
      const items: Array<vscode.QuickPickItem & { ref: string }> = [
        {
          label: '$(circle-slash) none',
          description: state.classifiedModel === null ? '(active) classifiedChat disabled' : 'Disable classifiedChat',
          ref: 'none',
        },
        ...state.classifiedModels.map((m) => modelItem(m, state.classifiedModel?.ref)),
      ];
      const picked = await vscode.window.showQuickPick(items, {
        title: 'ATC: Classified Model (trusted isolated endpoint for classifiedChat)',
        placeHolder: `Current: ${state.classifiedModel?.ref ?? '(none)'}`,
        matchOnDescription: true,
      });
      if (picked) {
        client.send({ type: 'set_classified_model', model: picked.ref });
      }
    }),

    panelCommand('atc.manageProviders', 'providers'),

    stateCommand('atc.configureSettings', async () => {
      const current = client.state?.settings ?? {};
      const serverSpecs = client.state?.settingSpecs ?? client.readyCapabilities?.settingSpecs;
      const defs =
        serverSpecs && serverSpecs.length > 0
          ? serverSpecs.map((spec) => ({
              key: spec.key,
              help: spec.help,
              choices: spec.kind === 'toggle' ? ['true', 'false'] : (spec.choices ?? []),
            }))
          : [
              { key: 'startup', help: 'On startup: resume the last session, start fresh, or ask', choices: ['resume', 'fresh', 'ask'] },
              { key: 'predictInput', help: 'Suggest the next request after each turn', choices: ['true', 'false'] },
              { key: 'webSearch', help: 'Provider web search unless model overrides', choices: ['true', 'false'] },
              { key: 'apiReference', help: 'API docs verbosity in system prompt', choices: ['compact', 'full'] },
              { key: 'autoCompactThreshold', help: 'Context ratio that triggers compaction (0 = off)', choices: ['0', '0.5', '0.7', '0.8', '0.9'] },
              { key: 'compactKeepRatio', help: 'Context share kept verbatim during compaction', choices: ['0', '0.1', '0.2', '0.3', '0.5'] },
              { key: 'notifications', help: 'Turn-end / input-wait notifications', choices: ['auto', 'system', 'terminal', 'bell', 'off'] },
            ];
      const setting = await vscode.window.showQuickPick(
        defs.map((d) => ({
          label: d.key,
          description: current[d.key] ? `= ${current[d.key]}` : '',
          detail: d.help,
          def: d,
        })),
        { title: 'ATC: Configure Setting (/config)', matchOnDetail: true }
      );
      if (!setting) {
        return;
      }
      const val = await vscode.window.showQuickPick(
        setting.def.choices.map((c) => ({
          label: c,
          description: c === current[setting.def.key] ? '(current)' : undefined,
        })),
        { title: `${setting.def.key}: choose value` }
      );
      if (!val) {
        return;
      }
      const project = projectSettingsTarget(client.state);
      const scopes = [
        ...(setting.def.key === 'startup' ? [] : [{ label: 'session', description: 'This session only' }]),
        ...(project ? [{ label: 'project', description: `Save to ${sanitizeUiText(project)}` }] : []),
        { label: 'global', description: 'Save to ~/.atc/config.json' },
      ];
      const scope = await vscode.window.showQuickPick(scopes, {
        title: `Keep ${setting.def.key} = ${val.label} in:`,
      });
      if (scope) {
        client.send({ type: 'command', line: `/config ${setting.def.key} ${val.label} ${scope.label}` });
      }
    }),

    readyCommand('atc.newSession', async () => {
      client.send({ type: 'new_session' });
    }),

    readyCommand('atc.resetRepl', async () => {
      client.send({ type: 'reset_repl' });
    }),

    readyCommand('atc.compact', async () => {
      const focus = await vscode.window.showInputBox({
        title: 'ATC: Compact Context',
        prompt: 'Optional focus instructions for compaction (leave empty for default)',
        placeHolder: 'e.g., preserve API decisions and test commands',
      });
      if (focus !== undefined) {
        client.send({ type: 'compact', instructions: focus });
      }
    }),

    readyCommand('atc.saveSession', async () => {
      const target = await vscode.window.showInputBox({
        title: 'ATC: Save Conversation',
        prompt: 'Leave empty to save a timestamped file under ~/.atc/sessions/, or enter a path',
        placeHolder: '(auto timestamped in ~/.atc/sessions/)',
      });
      if (target !== undefined) {
        client.send({ type: 'save_session', path: target });
      }
    }),

    readyCommand('atc.resumeSession', async () => {
      const requestId = `ls-${++listSessionsSeq}-${Date.now()}`;
      pendingResumeRequests?.add(requestId);
      let sessions: SavedSessionSummary[] | undefined;
      try {
        sessions = await requestReply(client, { type: 'list_sessions', requestId }, 5000, (event) => {
          // Only legacy servers omit the list request id.
          if (event.type === 'sessions_list' && (event.requestId === undefined || event.requestId === requestId)) {
            return event.sessions;
          }
          return undefined;
        });
      } finally {
        pendingResumeRequests?.delete(requestId);
      }

      if (sessions === undefined) {
        void vscode.window.showWarningMessage('Timed out waiting for saved sessions from ATC.');
        return;
      }
      await showSavedSessionsQuickPick(sessions, client, chatView);
    }),

    panelCommand('atc.managePermissions', 'permissions'),

    panelCommand('atc.manageSkills', 'skills'),

    stateCommand('atc.manageBackground', async () => {
      const state = client.state;
      if (!state) {
        return;
      }
      const items: Array<vscode.QuickPickItem & { message: ClientMessage }> = [
        { label: '$(terminal) Show Process Summary (/ps)', message: { type: 'command', line: '/ps' } },
        { label: '$(eye) Show Monitor Summary (/monitors)', message: { type: 'command', line: '/monitors' } },
      ];
      for (const target of state.processes.ids.filter(Boolean)) {
        items.push({ label: `$(debug-stop) Kill process ${target}`, message: { type: 'kill_process', target } });
      }
      for (const target of state.monitors.ids.filter(Boolean)) {
        items.push({ label: `$(debug-stop) Stop monitor ${target}`, message: { type: 'stop_monitor', target } });
      }
      if (state.processes.ids.length > 1) {
        items.push({ label: '$(clear-all) Kill All Processes', message: { type: 'kill_process', target: 'all' } });
      }
      if (state.monitors.ids.length > 1) {
        items.push({ label: '$(clear-all) Stop All Monitors', message: { type: 'stop_monitor', target: 'all' } });
      }
      const picked = await vscode.window.showQuickPick(items, { title: 'ATC: Background Processes & Monitors' });
      if (picked) {
        if (picked.message.type === 'command') {
          await chatView.reveal();
        }
        client.send(picked.message);
      }
    }),

    readyCommand('atc.initProject', async () => {
      client.send({ type: 'init_project' });
    }),

    vscode.commands.registerCommand('atc.openConfig', async () => {
      const root = starter.getWorkspaceRoot();
      const projectCfg = root ? path.join(root, '.atc', 'config.json') : undefined;
      const globalCfg = path.join(os.homedir(), '.atc', 'config.json');
      const choices: Array<vscode.QuickPickItem & { filePath: string }> = [];
      if (projectCfg && fs.existsSync(projectCfg)) {
        choices.push({ label: '$(folder) Project Config', description: '.atc/config.json', filePath: projectCfg });
      }
      if (fs.existsSync(globalCfg)) {
        choices.push({ label: '$(home) Global Config', description: '~/.atc/config.json', filePath: globalCfg });
      }
      if (choices.length === 0) {
        if (!root) {
          void vscode.window.showInformationMessage('No global ~/.atc/config.json found yet. Open a workspace folder to initialize a project config.');
          return;
        }
        const create = await vscode.window.showInformationMessage(
          'No ATC config file found yet. Create a starter .atc/config.json in this workspace?',
          'Create Project Config'
        );
        if (create === 'Create Project Config') {
          await vscode.commands.executeCommand('atc.initProject');
        }
        return;
      }
      const target =
        choices.length === 1
          ? choices[0]
          : await vscode.window.showQuickPick(choices, { title: 'ATC: Open Configuration File' });
      if (target) {
        const doc = await vscode.workspace.openTextDocument(vscode.Uri.file(target.filePath));
        await vscode.window.showTextDocument(doc);
      }
    }),

    vscode.commands.registerCommand('atc.openInTerminal', async () => {
      try {
        const opts = await getLaunchOptions();
        if (!opts) {
          return;
        }
        const spec = buildLaunchSpec(opts, false);
        const terminalEnv: Record<string, string> = { ATC_CHECK_UPDATES: '0' };
        if (spec.env.ATC_SKIP_BUILD !== undefined) {
          terminalEnv.ATC_SKIP_BUILD = spec.env.ATC_SKIP_BUILD;
        }
        const terminal = vscode.window.createTerminal({
          name: 'ATC',
          cwd: spec.cwd,
          shellPath: spec.command,
          shellArgs: spec.args,
          env: terminalEnv,
        });
        terminal.show();
      } catch (err) {
        void vscode.window.showErrorMessage(err instanceof Error ? err.message : String(err));
      }
    }),

    vscode.commands.registerCommand('atc.restart', async () => {
      try {
        await starter.restart();
      } catch {
        // Launch error already logged and notified.
      }
    }),

    vscode.commands.registerCommand('atc.showLogs', () => {
      outputChannel.show(true);
    })
  );
}
