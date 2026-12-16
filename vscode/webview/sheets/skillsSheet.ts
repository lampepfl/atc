import { SkillInfo } from '../../src/protocol';
import { escapeHtml } from '../highlight';

export function skillKey(skill: Pick<SkillInfo, 'source' | 'name'>): string {
  return `${skill.source}:${skill.name}`;
}

export function formatSkillsCountTag(skills: SkillInfo[]): string {
  const enabledCount = skills.filter((s) => s.enabled).length;
  const disabledCount = skills.length - enabledCount;
  if (skills.length === 0) {
    return '0';
  }
  return disabledCount > 0 ? `${enabledCount} on · ${disabledCount} off` : `${enabledCount}`;
}

export function renderSkillsSheetBodyHtml(skills: SkillInfo[], pendingDeleteSkillKey: string | null): string {
  if (skills.length === 0) {
    return `
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">No skills found</span>
        </div>
        <p class="field-help">
          Add Markdown skills in <code class="inline-code">.atc/skills/&lt;name&gt;/SKILL.md</code> (project)
          or <code class="inline-code">~/.atc/skills/&lt;name&gt;/SKILL.md</code> (user), or ask ATC to create one.
        </p>
      </div>
    `;
  }

  const renderGroup = (title: string, subtitle: string, items: SkillInfo[]): string => {
    const rows = items
      .map((s) => {
        const key = skillKey(s);
        const confirming = pendingDeleteSkillKey === key;
        const badges: string[] = [];
        if (!s.enabled) {
          badges.push('<span class="skill-pill is-off">disabled</span>');
        }
        if (s.disableModelInvocation) {
          badges.push(
            '<span class="skill-pill is-manual" data-tip="Manual only" data-tip-sub="Hidden from agent catalog; invoke explicitly via slash command">manual</span>'
          );
        }
        if (s.shadowed) {
          badges.push(
            '<span class="skill-pill is-warn" data-tip="Shadowed" data-tip-sub="An enabled user skill with the same name takes precedence">shadowed</span>'
          );
        }
        if (s.resourceCount && s.resourceCount > 0) {
          const n = s.resourceCount;
          badges.push(`<span class="skill-pill">+${n} file${n === 1 ? '' : 's'}</span>`);
        }

        const nameHtml = s.enabled
          ? `<button type="button" class="skill-name-btn" data-skill-run="${escapeHtml(s.slashName)}"
               data-tip="Use ${escapeHtml(s.slashName)}"
               data-tip-sub="Inserts ${escapeHtml(s.slashName)} into the prompt composer">${escapeHtml(s.slashName)}</button>`
          : `<span class="skill-name-text">${escapeHtml(s.slashName)}</span>`;

        const controlsHtml = confirming
          ? `<span class="skill-confirm-group">
               <button type="button" class="btn btn-danger btn-xs"
                 data-skill-delete-confirm data-skill-name="${escapeHtml(s.name)}" data-skill-source="${escapeHtml(s.source)}">Delete</button>
               <button type="button" class="code-action-btn" data-skill-delete-cancel>Cancel</button>
             </span>`
          : `<button type="button" class="config-toggle${s.enabled ? ' is-on' : ''}" role="switch"
               aria-checked="${s.enabled ? 'true' : 'false'}"
               aria-label="${s.enabled ? 'Disable' : 'Enable'} ${escapeHtml(s.slashName)}"
               data-skill-toggle data-skill-name="${escapeHtml(s.name)}" data-skill-source="${escapeHtml(s.source)}"
               data-skill-enabled="${s.enabled ? 'true' : 'false'}"
               data-tip="${s.enabled ? 'Disable skill' : 'Enable skill'}"
               data-tip-sub="${s.enabled ? 'Hides from / commands and the agent catalog' : 'Re-enables this skill in / commands and catalog'}"></button>
             <button type="button" class="code-action-btn skill-delete-btn"
               data-skill-delete-arm="${escapeHtml(key)}"
               data-tip="Delete ${escapeHtml(s.slashName)}"
               data-tip-sub="Removes ${escapeHtml(s.location ?? s.name)} from disk">Delete</button>`;

        const locHtml = s.location
          ? s.source === 'project'
            ? `<button type="button" class="skill-loc-link" data-skill-open-file="${escapeHtml(s.location)}"
                 title="Open ${escapeHtml(s.location)}">${escapeHtml(s.location)}</button>`
            : `<span class="skill-loc-text" title="${escapeHtml(s.location)}">${escapeHtml(s.location)}</span>`
          : '';

        return `<div class="skill-item-row${s.enabled ? '' : ' is-disabled'}${confirming ? ' is-confirming' : ''}">
          <div class="skill-item-top">
            <div class="skill-item-title">
              ${nameHtml}
              ${badges.join('')}
            </div>
            <div class="skill-item-actions">${controlsHtml}</div>
          </div>
          <div class="skill-item-desc">${escapeHtml(s.description)}</div>
          ${locHtml ? `<div class="skill-item-foot">${locHtml}</div>` : ''}
        </div>`;
      })
      .join('');

    return `
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">${escapeHtml(title)} <span class="sheet-count">(${items.length})</span></span>
          <span class="config-key-tag">${escapeHtml(subtitle)}</span>
        </div>
        <div class="skill-item-list">${rows}</div>
      </div>
    `;
  };

  const projectSkills = skills.filter((s) => s.source === 'project');
  const userSkills = skills.filter((s) => s.source === 'user');
  const blocks: string[] = [];
  if (projectSkills.length > 0) {
    blocks.push(renderGroup('Project Skills', '.atc/skills', projectSkills));
  }
  if (userSkills.length > 0) {
    blocks.push(renderGroup('User Skills', '~/.atc/skills', userSkills));
  }
  return blocks.join('');
}

export function renderSkillsSheetFooterHtml(): string {
  return `
    <span class="skills-footer-hint">Toggle to enable/disable; click a project path to open</span>
    <button type="button" class="btn btn-secondary btn-xs" data-skills-refresh
      data-tip="Rescan skills"
      data-tip-sub="Reload .atc/skills and ~/.atc/skills from disk">Refresh</button>
  `;
}
