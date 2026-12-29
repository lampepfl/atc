// Keep links to the sections that moved to the technical guide working.
const guideSections = ['#guarantees', '#mechanisms', '#interfaces', '#architecture'];
if (guideSections.includes(location.hash)) {
  location.replace('details.html' + location.search + location.hash);
}

// Theme toggle (defaults to browser preference, persists via shared atc-theme key).
const themeBtn = document.getElementById('theme-toggle');
function syncThemeButton(theme) {
  if (!themeBtn) return;
  const isDark = theme === 'dark';
  themeBtn.setAttribute('aria-pressed', String(isDark));
  themeBtn.setAttribute('aria-label', isDark ? 'Switch to light theme' : 'Switch to dark theme');
}

function setTheme(theme, persist) {
  document.documentElement.setAttribute('data-theme', theme);
  syncThemeButton(theme);
  if (persist) {
    try { localStorage.setItem('atc-theme', theme); } catch {}
  }
}

syncThemeButton(document.documentElement.getAttribute('data-theme') || 'light');

if (themeBtn) {
  themeBtn.addEventListener('click', () => {
    const currentTheme = document.documentElement.getAttribute('data-theme');
    setTheme(currentTheme === 'dark' ? 'light' : 'dark', true);
  });
}

try {
  const mql = window.matchMedia('(prefers-color-scheme: dark)');
  mql.addEventListener('change', event => {
    let saved = null;
    try { saved = localStorage.getItem('atc-theme'); } catch {}
    if (!saved) setTheme(event.matches ? 'dark' : 'light', false);
  });
} catch {}

// The plain HTML shows every method, even without JavaScript.
const toolbar = document.querySelector('.toolbar');
const tablist = toolbar.querySelector('[role="tablist"]');
const panels = [...document.querySelectorAll('.method')];
const copy = toolbar.querySelector('.copy');
const copyStatus = copy.querySelector('span');
let current;
let timeout;

const tabs = panels.map((panel, index) => {
  const heading = panel.querySelector('h3');
  const tab = document.createElement('button');
  tab.type = 'button';
  tab.id = 'tab-' + panel.id;
  tab.textContent = heading.textContent;
  tab.setAttribute('role', 'tab');
  tab.setAttribute('aria-controls', panel.id);
  tab.addEventListener('click', () => select(index));
  tablist.append(tab);

  panel.setAttribute('role', 'tabpanel');
  panel.setAttribute('aria-labelledby', tab.id);
  panel.tabIndex = 0;
  heading.hidden = true;
  return tab;
});

function resetCopy() {
  clearTimeout(timeout);
  copyStatus.textContent = 'Copy';
}

function select(index) {
  current = panels[index];
  tabs.forEach((tab, i) => {
    const selected = i === index;
    tab.setAttribute('aria-selected', selected);
    tab.tabIndex = selected ? 0 : -1;
    panels[i].hidden = !selected;
  });
  resetCopy();
}

tablist.addEventListener('keydown', event => {
  const index = tabs.indexOf(event.target);
  const next = {
    ArrowLeft: (index + tabs.length - 1) % tabs.length,
    ArrowRight: (index + 1) % tabs.length,
    Home: 0,
    End: tabs.length - 1,
  }[event.key];
  if (next === undefined) return;
  event.preventDefault();
  select(next);
  tabs[next].focus();
});

copy.addEventListener('click', async () => {
  const code = current.querySelector('code');
  let copied = false;
  try {
    await navigator.clipboard.writeText(code.textContent);
    copied = true;
  } catch {
    // If clipboard access is blocked, leave the commands selected for manual copying.
    if (current.contains(code)) window.getSelection().selectAllChildren(code);
  }
  if (!current.contains(code)) return;
  clearTimeout(timeout);
  copyStatus.textContent = copied ? 'Copied' : 'Selected';
  timeout = setTimeout(resetCopy, 2000);
});

select(0);
toolbar.hidden = false;
