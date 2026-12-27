import * as fs from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { AtcChatViewProvider, BackendStarter } from './chatViewProvider';
import { sanitizeUiText } from './hostSecurity';
import { buildLaunchSpec, LaunchOptions } from './launcher';
import { confirmEditorContentAccess } from './pathPolicyGuard';
import { ConnectionStatus, ModeArg, SavedSessionSummary, ServerEvent } from './protocol';
import { formatEditorSelection } from './workspaceContext';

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

let listSessionsSeq = 0;

/** Register all native VS Code commands contributed by the ATC extension. */
export function registerCommands(context: vscode.ExtensionContext, deps: CommandDeps): void {
  const { client, chatView, starter, outputChannel, getLaunchOptions, pendingResumeRequests } = deps;

  const waitForInitialState = (timeoutMs = 4000): Promise<boolean> => {
    if (client.state) {
      return Promise.resolve(true);
    }
    if (!client.isRunning || client.status === 'error' || client.status === 'stopped') {
      return Promise.resolve(false);
    }
    return new Promise((resolve) => {
      const done = (ok: boolean) => {
        clearTimeout(timer);
        client.off('state', onState);
        client.off('status', onStatus);
        resolve(ok);
      };
      const onState = () => done(true);
      const onStatus = (status: ConnectionStatus) => {
        if (status === 'error' || status === 'stopped') {
          done(false);
        }
      };
      const timer = setTimeout(() => done(Boolean(client.state)), timeoutMs);
      client.on('state', onState);
      client.on('status', onStatus);
    });
  };

  const ensureReady = async (needState = false): Promise<boolean> => {
    if (!client.isRunning) {
      try {
        await starter.ensureStarted();
      } catch {
        return false;
      }
    }
    if (needState && !client.state) {
      await waitForInitialState();
    }
    return true;
  };

  context.subscriptions.push(
    vscode.commands.registerCommand('atc.openChat', async () => {
      await chatView.reveal();
      if (!client.isRunning) {
        try {
          await starter.ensureStarted();
        } catch {
          // Error already surfaced via notification.
        }
      }
    }),

    vscode.commands.registerCommand('atc.sendSelection', async () => {
      const editor = vscode.window.activeTextEditor;
      if (!editor || editor.selection.isEmpty) {
        void vscode.window.showInformationMessage('Select some code first to send to ATC.');
        return;
      }
      const allowed = await confirmEditorContentAccess(
        client,
        starter.getWorkspaceRoot(),
        editor.document.uri,
        'Send Selection to Chat'
      );
      if (!allowed) {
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
      await chatView.reveal();
      if (!(await ensureReady())) {
        return;
      }
      const allowed = await confirmEditorContentAccess(
        client,
        starter.getWorkspaceRoot(),
        editor.document.uri,
        'Explain Selection'
      );
      if (!allowed) {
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
      await chatView.reveal();
      if (!(await ensureReady())) {
        return;
      }
      const allowed = await confirmEditorContentAccess(
        client,
        starter.getWorkspaceRoot(),
        editor.document.uri,
        'Fix Diagnostics in File'
      );
      if (!allowed) {
        return;
      }
      const root = starter.getWorkspaceRoot();
      const rel = root
        ? path.relative(root, editor.document.uri.fsPath).replace(/\\/g, '/')
        : editor.document.uri.fsPath;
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
      await chatView.reveal();
      if (!(await ensureReady())) {
        return;
      }
      const allowed = await confirmEditorContentAccess(
        client,
        starter.getWorkspaceRoot(),
        editor.document.uri,
        'Run Selection in ATC Scala REPL'
      );
      if (!allowed) {
        return;
      }
      client.send({ type: 'run_scala', code });
    }),

    vscode.commands.registerCommand('atc.switchMode', async () => {
      if (!(await ensureReady())) {
        return;
      }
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

    vscode.commands.registerCommand('atc.switchModel', async () => {
      if (!(await ensureReady(true))) {
        return;
      }
      const state = client.state;
      if (!state || state.models.length === 0) {
        void vscode.window.showInformationMessage('No models available yet. Wait for ATC to finish starting.');
        return;
      }
      const items = state.models.map((m) => ({
        label: m.ref,
        description: [
          m.displayName ?? (m.modelId !== m.alias ? m.modelId : ''),
          m.ref === state.model.ref ? '• active' : '',
          state.classifiedModel?.ref === m.ref ? '• classified' : '',
          m.unavailableReason ? `• unavailable (${m.unavailableReason})` : '',
        ]
          .filter(Boolean)
          .join(' '),
        ref: m.ref,
      }));
      const picked = await vscode.window.showQuickPick(items, {
        title: 'ATC: Switch Agent Model',
        placeHolder: `Current model: ${state.model.ref}`,
        matchOnDescription: true,
      });
      if (picked) {
        client.send({ type: 'set_model', model: picked.ref });
      }
    }),

    vscode.commands.registerCommand('atc.switchEffort', async () => {
      if (!(await ensureReady(true))) {
        return;
      }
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

    vscode.commands.registerCommand('atc.switchClassifiedModel', async () => {
      if (!(await ensureReady(true))) {
        return;
      }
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
        ...state.classifiedModels.map((m) => ({
          label: m.ref,
          description: [
            m.displayName ?? (m.modelId !== m.alias ? m.modelId : ''),
            state.classifiedModel?.ref === m.ref ? '• active' : '',
            m.unavailableReason ? `• unavailable (${m.unavailableReason})` : '',
          ]
            .filter(Boolean)
            .join(' '),
          ref: m.ref,
        })),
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

    vscode.commands.registerCommand('atc.manageProviders', async () => {
      await chatView.reveal();
      if (!client.isRunning) {
        try {
          await starter.ensureStarted();
        } catch {
          return;
        }
      }
      chatView.openPanel('providers');
    }),

    vscode.commands.registerCommand('atc.configureSettings', async () => {
      if (!(await ensureReady(true))) {
        return;
      }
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
      const scopes = [
        ...(setting.def.key === 'startup' ? [] : [{ label: 'session', description: 'This session only' }]),
        ...(client.state?.projectConfigExists ? [{ label: 'project', description: 'Save to .atc/config.json' }] : []),
        { label: 'global', description: 'Save to ~/.atc/config.json' },
      ];
      const scope = await vscode.window.showQuickPick(scopes, {
        title: `Keep ${setting.def.key} = ${val.label} in:`,
      });
      if (scope) {
        client.send({ type: 'command', line: `/config ${setting.def.key} ${val.label} ${scope.label}` });
      }
    }),

    vscode.commands.registerCommand('atc.newSession', async () => {
      if (await ensureReady()) {
        client.send({ type: 'new_session' });
      }
    }),

    vscode.commands.registerCommand('atc.resetRepl', async () => {
      if (await ensureReady()) {
        client.send({ type: 'reset_repl' });
      }
    }),

    vscode.commands.registerCommand('atc.compact', async () => {
      if (!(await ensureReady())) {
        return;
      }
      const focus = await vscode.window.showInputBox({
        title: 'ATC: Compact Context',
        prompt: 'Optional focus instructions for compaction (leave empty for default)',
        placeHolder: 'e.g., preserve API decisions and test commands',
      });
      if (focus !== undefined) {
        client.send({ type: 'compact', instructions: focus });
      }
    }),

    vscode.commands.registerCommand('atc.saveSession', async () => {
      if (!(await ensureReady())) {
        return;
      }
      const target = await vscode.window.showInputBox({
        title: 'ATC: Save Conversation',
        prompt: 'Leave empty to save a timestamped file under ~/.atc/sessions/, or enter a path',
        placeHolder: '(auto timestamped in ~/.atc/sessions/)',
      });
      if (target !== undefined) {
        client.send({ type: 'save_session', path: target });
      }
    }),

    vscode.commands.registerCommand('atc.resumeSession', async () => {
      if (!(await ensureReady())) {
        return;
      }
      const requestId = `ls-${++listSessionsSeq}-${Date.now()}`;
      pendingResumeRequests?.add(requestId);
      let sessions: SavedSessionSummary[] | undefined;
      try {
        sessions = await new Promise<SavedSessionSummary[] | undefined>((resolve) => {
          const timeout = setTimeout(() => {
            client.off('event', listener);
            resolve(undefined);
          }, 5000);
          const listener = (ev: ServerEvent) => {
            if (ev.type !== 'sessions_list') {
              return;
            }
            // Match exact requestId when echoed by the backend, or accept an untagged legacy reply.
            if (ev.requestId !== undefined && ev.requestId !== requestId) {
              return;
            }
            clearTimeout(timeout);
            client.off('event', listener);
            resolve(ev.sessions);
          };
          client.on('event', listener);
          if (!client.send({ type: 'list_sessions', requestId })) {
            clearTimeout(timeout);
            client.off('event', listener);
            resolve(undefined);
          }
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

    vscode.commands.registerCommand('atc.managePermissions', async () => {
      await chatView.reveal();
      if (!(await ensureReady())) {
        return;
      }
      chatView.openPanel('permissions');
    }),

    vscode.commands.registerCommand('atc.manageSkills', async () => {
      await chatView.reveal();
      if (!(await ensureReady())) {
        return;
      }
      chatView.openPanel('skills');
    }),

    vscode.commands.registerCommand('atc.manageBackground', async () => {
      if (!(await ensureReady(true))) {
        return;
      }
      const state = client.state;
      if (!state) {
        return;
      }
      const items: Array<vscode.QuickPickItem & { action: 'kill' | 'stop' | 'show_ps' | 'show_mon'; target?: string }> = [
        { label: '$(terminal) Show Process Summary (/ps)', action: 'show_ps' },
        { label: '$(eye) Show Monitor Summary (/monitors)', action: 'show_mon' },
        ...state.processes.ids.map((id) => ({
          label: `$(debug-stop) Kill process ${id}`,
          action: 'kill' as const,
          target: id,
        })),
        ...state.monitors.ids.map((id) => ({
          label: `$(debug-stop) Stop monitor ${id}`,
          action: 'stop' as const,
          target: id,
        })),
      ];
      if (state.processes.ids.length > 1) {
        items.push({ label: '$(clear-all) Kill All Processes', action: 'kill', target: 'all' });
      }
      if (state.monitors.ids.length > 1) {
        items.push({ label: '$(clear-all) Stop All Monitors', action: 'stop', target: 'all' });
      }

      const picked = await vscode.window.showQuickPick(items, {
        title: 'ATC: Background Processes & Monitors',
      });
      if (!picked) {
        return;
      }
      if (picked.action === 'show_ps') {
        await chatView.reveal();
        client.send({ type: 'command', line: '/ps' });
      } else if (picked.action === 'show_mon') {
        await chatView.reveal();
        client.send({ type: 'command', line: '/monitors' });
      } else if (picked.action === 'kill' && picked.target) {
        client.send({ type: 'kill_process', target: picked.target });
      } else if (picked.action === 'stop' && picked.target) {
        client.send({ type: 'stop_monitor', target: picked.target });
      }
    }),

    vscode.commands.registerCommand('atc.initProject', async () => {
      if (await ensureReady()) {
        client.send({ type: 'init_project' });
      }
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
