import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { ConnectionStatus, StateEvent } from './protocol';

function formatCompactTokens(n: number): string {
  if (n >= 1_000_000) {
    return `${(n / 1_000_000).toFixed(1)}M`;
  }
  if (n >= 1_000) {
    return `${(n / 1_000).toFixed(1)}k`;
  }
  return String(n);
}

/** Native VS Code Status Bar indicator for ATC mode, model, context usage, and live activity. */
export class AtcStatusBar implements vscode.Disposable {
  private readonly item: vscode.StatusBarItem;
  private readonly disposables: vscode.Disposable[] = [];

  constructor(private readonly client: AtcClient) {
    this.item = vscode.window.createStatusBarItem(vscode.StatusBarAlignment.Right, 100);
    this.item.command = 'atc.openChat';
    this.disposables.push(this.item);

    const onStatus = (status: ConnectionStatus, message?: string) => this.render(status, this.client.state, message);
    const onState = (state: StateEvent) => this.render(this.client.status, state);

    client.on('status', onStatus);
    client.on('state', onState);
    this.disposables.push({
      dispose: () => {
        client.off('status', onStatus);
        client.off('state', onState);
      },
    });

    this.render(client.status, client.state);
    this.item.show();
  }

  private render(status: ConnectionStatus, state?: StateEvent, message?: string): void {
    this.item.backgroundColor = undefined;
    this.item.color = undefined;

    if (status === 'starting') {
      this.item.text = '$(loading~spin) ATC';
      this.item.tooltip = message ?? 'Starting ATC...';
      return;
    }

    if (status === 'error') {
      this.item.text = '$(error) ATC';
      this.item.backgroundColor = new vscode.ThemeColor('statusBarItem.errorBackground');
      this.item.tooltip = message ?? 'ATC backend error (click to open)';
      return;
    }

    if (status === 'ready' && !state && this.client.setupState) {
      this.item.text = '$(sparkle) ATC · Setup';
      this.item.tooltip = 'ATC first-run setup — click to connect a model provider';
      return;
    }

    if (status === 'stopped' || !state) {
      this.item.text = '$(shield) ATC';
      this.item.tooltip = 'ATC is stopped — click to open ATC Chat';
      return;
    }

    const icon = state.busy
      ? '$(loading~spin)'
      : state.mode === 'read-only'
        ? '$(lock)'
        : state.mode === 'local'
          ? '$(shield)'
          : '$(globe)';

    const parts: string[] = [`${icon} ATC · ${state.mode}`];
    if (state.model.label) {
      parts.push(state.model.label);
    }

    if (state.context.tokens > 0) {
      const ctx = state.context.window
        ? `${Math.round((state.context.tokens / state.context.window) * 100)}%`
        : formatCompactTokens(state.context.tokens);
      parts.push(ctx);
    }

    const bgParts: string[] = [];
    if (state.processes.count > 0) {
      bgParts.push(`${state.processes.count}p`);
    }
    if (state.monitors.count > 0) {
      bgParts.push(`${state.monitors.count}m`);
    }
    if (bgParts.length > 0) {
      parts.push(`[${bgParts.join(' ')}]`);
    }

    this.item.text = parts.join(' · ');

    if (state.approveAll) {
      this.item.backgroundColor = new vscode.ThemeColor('statusBarItem.warningBackground');
    }

    // Restrict trusted command URIs strictly to the three actions below and append all dynamic
    // strings as plain text so project-defined aliases cannot inject Markdown command links.
    const md = new vscode.MarkdownString();
    md.isTrusted = { enabledCommands: ['atc.openChat', 'atc.switchMode', 'atc.switchModel'] };
    md.appendMarkdown('**ATC');
    if (this.client.version) {
      md.appendText(` ${this.client.version}`);
    }
    md.appendMarkdown('**\n\n- **Mode:** ');
    md.appendText(`${state.mode} — ${state.modeDescription}`);
    md.appendMarkdown('\n- **Model:** ');
    md.appendText(
      state.model.effort !== 'default' ? `${state.model.ref} (${state.model.effort})` : state.model.ref
    );
    if (state.classifiedModel) {
      md.appendMarkdown('\n- **Classified Model:** ');
      md.appendText(state.classifiedModel.ref);
    }
    if (state.context.tokens > 0) {
      const win = state.context.window ? ` / ${formatCompactTokens(state.context.window)}` : '';
      md.appendMarkdown('\n- **Context:** ');
      md.appendText(`${formatCompactTokens(state.context.tokens)}${win} tokens`);
    }
    if (state.sessionGrants.length > 0) {
      md.appendMarkdown('\n- **Session Grants:** ');
      md.appendText(String(state.sessionGrants.length));
    }
    if (state.processes.count > 0 || state.monitors.count > 0) {
      md.appendMarkdown('\n- **Background:** ');
      md.appendText(`${state.processes.count} process(es), ${state.monitors.count} monitor(s)`);
    }
    md.appendMarkdown(
      '\n\n[Open Chat](command:atc.openChat) · [Switch Mode](command:atc.switchMode) · [Switch Model](command:atc.switchModel)'
    );
    this.item.tooltip = md;
  }

  dispose(): void {
    for (const d of this.disposables) {
      d.dispose();
    }
  }
}
