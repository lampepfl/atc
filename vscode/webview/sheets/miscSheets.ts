import { ModeArg, MonitorItemInfo, SandboxMode, StateEvent, TaskNotes, TodoItem } from '../../src/protocol';
import { escapeHtml } from '../highlight';

interface ModeOptionDef {
  id: SandboxMode;
  arg: ModeArg;
  dotClass: string;
  description: string;
  caps: Array<{ label: string; on: boolean }>;
}

const MODE_OPTIONS: readonly ModeOptionDef[] = [
  {
    id: 'read-only',
    arg: 'readonly',
    dotClass: 'mode-read-only',
    description: 'Files can only be read; no writes, commands, or network.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: false },
      { label: 'Exec', on: false },
      { label: 'Net', on: false },
    ],
  },
  {
    id: 'local',
    arg: 'local',
    dotClass: 'mode-local',
    description: 'Read/write permitted files and run commands; no network.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: true },
      { label: 'Exec', on: true },
      { label: 'Net', on: false },
    ],
  },
  {
    id: 'full',
    arg: 'full',
    dotClass: 'mode-full',
    description: 'Permitted files, commands, and network hosts.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: true },
      { label: 'Exec', on: true },
      { label: 'Net', on: true },
    ],
  },
];

export function renderModeSheetHtml(activeMode: SandboxMode): string {
  const cards = MODE_OPTIONS.map((opt) => {
    const isActive = opt.id === activeMode;
    const capsHtml = opt.caps
      .map((c) => `<span class="mode-cap-chip${c.on ? ' is-on' : ''}">${c.on ? '✓ ' : ''}${escapeHtml(c.label)}</span>`)
      .join('');
    return `<button type="button" class="mode-option-card${isActive ? ' is-active' : ''}" data-select-mode="${opt.arg}" data-mode-id="${opt.id}">
      <div class="mode-option-top">
        <span class="mode-option-title">
          <span class="mode-dot-wrap ${opt.dotClass}"><span class="mode-dot"></span></span>
          <span>${escapeHtml(opt.id)}</span>
        </span>
        ${isActive ? '<span class="status-pill is-ok">Active</span>' : ''}
      </div>
      <div class="mode-option-desc">${escapeHtml(opt.description)}</div>
      <div class="mode-cap-row">${capsHtml}</div>
    </button>`;
  }).join('');

  return `
    <div class="mode-option-list">${cards}</div>
    <div class="mode-sheet-footer-row">
      <p class="field-help mode-sheet-note">Changing mode restarts the Scala REPL with the new compile-time capabilities while keeping chat history.</p>
      <button type="button" class="text-link-btn mode-perms-link" data-mode-open-perms>Permissions…</button>
    </div>
  `;
}

export function renderTaskNotesHtml(task?: TaskNotes): string {
  if (!task) return '';
  const sections: [string, string[]][] = [
    ['Goal', task.goal ? [task.goal] : []],
    ['Constraints', task.constraints],
    ['Completed', task.completed],
    ['Remaining', task.remaining],
  ];
  return sections
    .filter(([, lines]) => lines.length > 0)
    .map(
      ([label, lines]) =>
        `<li class="task-notes"><strong>${label}</strong>${lines
          .map((text) => `<div>${escapeHtml(text)}</div>`)
          .join('')}</li>`
    )
    .join('');
}

export function renderTodoListHtml(items: TodoItem[], notesHtml: string): string {
  return (
    items
      .map((item) => {
        const cls = item.status === 'Done' ? 'done' : item.status === 'InProgress' ? 'in-progress' : 'pending';
        const g = item.status === 'Done' ? '✓' : item.status === 'InProgress' ? '◐' : '○';
        return `<li class="todo-item ${cls}"><span class="todo-glyph">${g}</span><span>${escapeHtml(item.text)}</span></li>`;
      })
      .join('') + notesHtml
  );
}

export function renderBackgroundRowsHtml(state: StateEvent): { summary: string; html: string } {
  const procs = state.processes.items ?? state.processes.ids.map((id) => ({ id, command: id }));
  const mons: MonitorItemInfo[] =
    state.monitors.items ?? state.monitors.ids.map((id) => ({ id, name: id, runs: 0 }));
  const heldPending = Boolean(state.monitors.held && (state.monitors.pendingMessages ?? 0) > 0);

  if (procs.length === 0 && mons.length === 0 && !heldPending) {
    return { summary: '', html: '' };
  }

  const summaryParts: string[] = [];
  if (procs.length > 0) {
    summaryParts.push(`${procs.length} proc`);
  }
  if (mons.length > 0) {
    summaryParts.push(`${mons.length} mon`);
  }

  const rows: string[] = [];
  for (const p of procs) {
    rows.push(
      `<div class="bg-row">
        <div class="bg-row-info">
          <div class="bg-row-main">
            <span class="bg-id">${escapeHtml(p.id)}</span>
            <span class="bg-cmd" title="${escapeHtml(p.command)}">${escapeHtml(p.command)}</span>
          </div>
        </div>
        <button type="button" class="code-action-btn" data-kill-proc="${escapeHtml(p.id)}"
          data-tip="Kill background process ${escapeHtml(p.id)}"
          data-tip-sub="Terminates this spawned process (/kill ${escapeHtml(p.id)})">Kill</button>
      </div>`
    );
  }
  for (const m of mons) {
    const runsLabel = `${m.runs} run${m.runs === 1 ? '' : 's'}`;
    const errLine = m.lastError
      ? `<span class="bg-sub is-err" title="${escapeHtml(m.lastError)}">failed: ${escapeHtml(m.lastError)}</span>`
      : '';
    rows.push(
      `<div class="bg-row">
        <div class="bg-row-info">
          <div class="bg-row-main">
            <span class="bg-id is-monitor">${escapeHtml(m.id)}</span>
            <span class="bg-cmd" title="${escapeHtml(m.name)}">${escapeHtml(m.name)}</span>
            <span class="bg-sub">${escapeHtml(runsLabel)}</span>
          </div>
          ${errLine}
        </div>
        <button type="button" class="code-action-btn" data-stop-mon="${escapeHtml(m.id)}"
          data-tip="Stop background monitor ${escapeHtml(m.id)}"
          data-tip-sub="Stops scheduled ticks (/monitors stop ${escapeHtml(m.id)})">Stop</button>
      </div>`
    );
  }
  if (heldPending) {
    rows.push(
      `<div class="bg-held-note">⏸ ${state.monitors.pendingMessages} monitor message(s) held — send a message to resume.</div>`
    );
  }

  return { summary: summaryParts.join(' · '), html: rows.join('') };
}
