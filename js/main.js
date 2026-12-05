/* ==========================================================================
   ATC Website — Theme, Accessible Language Menu & Interactive Showcases
   ========================================================================== */

(function () {
  'use strict';

  var SUPPORTED_LANGS = ['en', 'fr', 'de', 'pl', 'zh', 'jp'];
  var currentLang = 'en';

  function t(key) {
    if (!window.ATC_I18N) return key;
    var dict = window.ATC_I18N[currentLang] || window.ATC_I18N.en || {};
    if (Object.prototype.hasOwnProperty.call(dict, key)) return dict[key];
    var fallback = window.ATC_I18N.en || {};
    return Object.prototype.hasOwnProperty.call(fallback, key) ? fallback[key] : key;
  }

  /* ------------------------------------------------------------------------
     1. Language Detection, Application & Disclosure Menu (en, fr, de, pl, zh, jp)
     ------------------------------------------------------------------------ */
  function detectInitialLang() {
    try {
      var qLang = (new URLSearchParams(window.location.search).get('lang') || '').toLowerCase();
      if (qLang === 'ja') qLang = 'jp';
      if (SUPPORTED_LANGS.indexOf(qLang) !== -1) return qLang;
    } catch (e) {}

    try {
      var saved = (localStorage.getItem('atc-lang') || '').toLowerCase();
      if (saved === 'ja') saved = 'jp';
      if (SUPPORTED_LANGS.indexOf(saved) !== -1) return saved;
    } catch (e) {}

    try {
      var nav = (navigator.language || 'en').toLowerCase();
      if (nav.indexOf('fr') === 0) return 'fr';
      if (nav.indexOf('de') === 0) return 'de';
      if (nav.indexOf('pl') === 0) return 'pl';
      if (nav.indexOf('zh') === 0) return 'zh';
      if (nav.indexOf('ja') === 0) return 'jp';
    } catch (e) {}

    return 'en';
  }

  function applyLanguage(lang, persist) {
    if (!window.ATC_I18N) return;
    if (lang === 'ja') lang = 'jp';
    if (SUPPORTED_LANGS.indexOf(lang) === -1) lang = 'en';
    currentLang = lang;
    var dict = window.ATC_I18N[lang] || window.ATC_I18N.en;

    document.documentElement.setAttribute('lang', dict.htmlLang || lang);
    document.title = t('meta.title');

    var metaDesc = document.querySelector('meta[name="description"]');
    if (metaDesc) metaDesc.setAttribute('content', t('meta.description'));

    var currentLabel = document.getElementById('lang-current-label');
    if (currentLabel) currentLabel.textContent = dict.langShort || lang.toUpperCase();

    /* Invariant: ATC_I18N contains only trusted static markup strings. */
    var nodes = document.querySelectorAll('[data-i18n]');
    for (var i = 0; i < nodes.length; i++) {
      var el = nodes[i];
      var val = t(el.getAttribute('data-i18n'));
      if (el.namespaceURI === 'http://www.w3.org/2000/svg') {
        el.textContent = val;
      } else {
        el.innerHTML = val;
      }
    }

    var ariaNodes = document.querySelectorAll('[data-i18n-aria]');
    for (var j = 0; j < ariaNodes.length; j++) {
      ariaNodes[j].setAttribute('aria-label', t(ariaNodes[j].getAttribute('data-i18n-aria')));
    }

    var menuBtn = document.getElementById('menu-toggle');
    if (menuBtn) {
      var open = menuBtn.getAttribute('aria-expanded') === 'true';
      menuBtn.setAttribute('aria-label', t(open ? 'a11y.menuClose' : 'a11y.menuOpen'));
    }

    var options = document.querySelectorAll('.lang-option[data-lang]');
    for (var k = 0; k < options.length; k++) {
      var active = options[k].getAttribute('data-lang') === lang;
      options[k].classList.toggle('is-active', active);
      options[k].setAttribute('aria-current', active ? 'true' : 'false');
    }

    var copiedBtns = document.querySelectorAll('.copy-btn.is-copied');
    for (var c = 0; c < copiedBtns.length; c++) {
      resetCopyButton(copiedBtns[c]);
    }

    if (persist) {
      try { localStorage.setItem('atc-lang', lang); } catch (e) {}
    }
  }

  function initLanguageDropdown() {
    var wrapper = document.getElementById('lang-dropdown');
    var trigger = document.getElementById('lang-trigger');
    var menu = document.getElementById('lang-menu');
    if (!wrapper || !trigger || !menu) return;

    var options = Array.prototype.slice.call(menu.querySelectorAll('.lang-option[data-lang]'));

    function setOpen(open) {
      menu.hidden = !open;
      trigger.setAttribute('aria-expanded', open ? 'true' : 'false');
    }

    trigger.addEventListener('click', function (e) {
      e.stopPropagation();
      var willOpen = menu.hidden;
      setOpen(willOpen);
      if (willOpen) {
        var activeBtn = menu.querySelector('.lang-option.is-active') || options[0];
        if (activeBtn) activeBtn.focus();
      }
    });

    trigger.addEventListener('keydown', function (e) {
      if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
        e.preventDefault();
        setOpen(true);
        var idx = e.key === 'ArrowUp' ? options.length - 1 : 0;
        if (options[idx]) options[idx].focus();
      }
    });

    for (var i = 0; i < options.length; i++) {
      options[i].addEventListener('click', function () {
        applyLanguage(this.getAttribute('data-lang'), true);
        setOpen(false);
        trigger.focus();
      });

      options[i].addEventListener('keydown', function (e) {
        var idx = options.indexOf(this);
        if (e.key === 'ArrowDown') {
          e.preventDefault();
          options[(idx + 1) % options.length].focus();
        } else if (e.key === 'ArrowUp') {
          e.preventDefault();
          options[(idx - 1 + options.length) % options.length].focus();
        } else if (e.key === 'Home') {
          e.preventDefault();
          options[0].focus();
        } else if (e.key === 'End') {
          e.preventDefault();
          options[options.length - 1].focus();
        } else if (e.key === 'Tab') {
          setOpen(false);
        }
      });
    }

    document.addEventListener('click', function (e) {
      if (!menu.hidden && !wrapper.contains(e.target)) setOpen(false);
    });

    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape' && !menu.hidden) {
        setOpen(false);
        trigger.focus();
      }
    });
  }

  /* ------------------------------------------------------------------------
     2. Bright / Dark Theme Toggle
     ------------------------------------------------------------------------ */
  function initThemeToggle() {
    var toggle = document.getElementById('theme-toggle');
    if (!toggle) return;

    function syncPressed() {
      var isDark = document.documentElement.getAttribute('data-theme') === 'dark';
      toggle.setAttribute('aria-pressed', isDark ? 'true' : 'false');
    }

    syncPressed();
    toggle.addEventListener('click', function () {
      var current = document.documentElement.getAttribute('data-theme') === 'dark' ? 'dark' : 'light';
      var next = current === 'dark' ? 'light' : 'dark';
      document.documentElement.setAttribute('data-theme', next);
      syncPressed();
      try { localStorage.setItem('atc-theme', next); } catch (e) {}
    });
  }

  /* ------------------------------------------------------------------------
     3. Mobile Navigation Drawer
     ------------------------------------------------------------------------ */
  function initMobileMenu() {
    var btn = document.getElementById('menu-toggle');
    var drawer = document.getElementById('mobile-drawer');
    if (!btn || !drawer) return;

    function setOpen(open) {
      drawer.hidden = !open;
      btn.setAttribute('aria-expanded', open ? 'true' : 'false');
      btn.setAttribute('aria-label', t(open ? 'a11y.menuClose' : 'a11y.menuOpen'));
    }

    btn.addEventListener('click', function () { setOpen(drawer.hidden); });
    drawer.addEventListener('click', function (e) { if (e.target.tagName === 'A') setOpen(false); });
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape' && !drawer.hidden) {
        setOpen(false);
        btn.focus();
      }
    });
  }

  /* ------------------------------------------------------------------------
     4. Accessible Tab Binder (roving tabindex + arrow/Home/End navigation)
     ------------------------------------------------------------------------ */
  function bindTabGroup(tabSelector, panelSelector, tabAttr, panelAttr, onChange) {
    var tabs = Array.prototype.slice.call(document.querySelectorAll(tabSelector));
    var panels = document.querySelectorAll(panelSelector);
    if (!tabs.length) return null;

    var tablist = tabs[0].closest('[role="tablist"]');
    var isVertical = tablist && tablist.getAttribute('aria-orientation') === 'vertical';

    function activate(targetKey, shouldFocus) {
      for (var i = 0; i < tabs.length; i++) {
        var on = tabs[i].getAttribute(tabAttr) === targetKey;
        tabs[i].classList.toggle('is-active', on);
        tabs[i].setAttribute('aria-selected', on ? 'true' : 'false');
        tabs[i].setAttribute('tabindex', on ? '0' : '-1');
        if (on && shouldFocus) tabs[i].focus();
      }
      for (var j = 0; j < panels.length; j++) {
        var pOn = panels[j].getAttribute(panelAttr) === targetKey;
        panels[j].classList.toggle('is-active', pOn);
        panels[j].hidden = !pOn;
      }
      if (onChange) onChange(targetKey);
    }

    for (var i = 0; i < tabs.length; i++) {
      tabs[i].addEventListener('click', function () {
        activate(this.getAttribute(tabAttr), false);
      });

      tabs[i].addEventListener('keydown', function (e) {
        var idx = tabs.indexOf(this);
        var nextIdx = null;
        if ((!isVertical && e.key === 'ArrowRight') || (isVertical && e.key === 'ArrowDown')) {
          nextIdx = (idx + 1) % tabs.length;
        } else if ((!isVertical && e.key === 'ArrowLeft') || (isVertical && e.key === 'ArrowUp')) {
          nextIdx = (idx - 1 + tabs.length) % tabs.length;
        } else if (e.key === 'Home') {
          nextIdx = 0;
        } else if (e.key === 'End') {
          nextIdx = tabs.length - 1;
        }
        if (nextIdx !== null) {
          e.preventDefault();
          activate(tabs[nextIdx].getAttribute(tabAttr), true);
        }
      });
    }

    return activate;
  }

  /* ------------------------------------------------------------------------
     5. Interactive TUI Showcase (Synced Header/Footer + Keyboard Shortcuts)
     ------------------------------------------------------------------------ */
  function initTuiShowcase() {
    var titleEl = document.getElementById('tui-window-title');
    var modeEl = document.getElementById('tui-window-mode');
    var footerModeEl = document.getElementById('tui-footer-mode');

    bindTabGroup('[data-tui-scene]', '[data-tui-panel]', 'data-tui-scene', 'data-tui-panel', function (scene) {
      if (!titleEl || !modeEl) return;
      if (scene === 'perm') {
        titleEl.textContent = '? atc · my-scala-app';
        modeEl.textContent = 'local';
        modeEl.className = 'term-mode-tag';
        if (footerModeEl) { footerModeEl.textContent = 'local'; footerModeEl.className = 't-cyan'; }
      } else if (scene === 'classified') {
        titleEl.textContent = 'atc · my-scala-app';
        modeEl.textContent = 'local';
        modeEl.className = 'term-mode-tag';
        if (footerModeEl) { footerModeEl.textContent = 'local'; footerModeEl.className = 't-cyan'; }
      } else {
        titleEl.textContent = 'atc · my-scala-app';
        modeEl.textContent = 'read-only';
        modeEl.className = 'term-mode-tag is-ro';
        if (footerModeEl) { footerModeEl.textContent = 'read-only'; footerModeEl.className = 't-green'; }
      }
    });

    var menu = document.getElementById('tui-perm-menu');
    var resultEl = document.getElementById('tui-choice-result');
    if (!menu || !resultEl) return;

    var items = Array.prototype.slice.call(menu.querySelectorAll('.term-menu-item'));
    var outcomes = {
      once: { cls: 't-green', text: '→ allowed once (capability revoked on block exit)' },
      session: { cls: 't-green', text: '→ allowed for this session (revoke anytime with /perms)' },
      always: { cls: 't-green', text: '→ allowed, and saved to .atc/config.json' },
      deny: { cls: 't-red', text: '→ denied' },
      revise: { cls: 't-cyan', text: '→ sent to the agent' }
    };

    function highlightItem(targetItem) {
      for (var j = 0; j < items.length; j++) {
        var sel = items[j] === targetItem;
        items[j].classList.toggle('is-selected', sel);
        var ptr = items[j].querySelector('.term-pointer');
        if (ptr) ptr.textContent = sel ? '❯' : ' ';
      }
    }

    function commitChoice(targetItem) {
      highlightItem(targetItem);
      var choice = targetItem.getAttribute('data-tui-choice');
      var out = outcomes[choice];
      if (!out) return;
      resultEl.textContent = '';
      var span = document.createElement('span');
      span.className = out.cls;
      span.textContent = out.text;
      resultEl.appendChild(span);
    }

    for (var i = 0; i < items.length; i++) {
      items[i].addEventListener('click', function () {
        commitChoice(this);
      });
    }

    menu.addEventListener('keydown', function (e) {
      var idx = items.indexOf(document.activeElement);
      if (e.key === 'ArrowDown') {
        e.preventDefault();
        var next = items[(idx + 1) % items.length];
        highlightItem(next);
        next.focus();
      } else if (e.key === 'ArrowUp') {
        e.preventDefault();
        var prev = items[(idx - 1 + items.length) % items.length];
        highlightItem(prev);
        prev.focus();
      } else if (e.key === 'Escape') {
        e.preventDefault();
        var denyBtn = menu.querySelector('[data-tui-choice="deny"]');
        if (denyBtn) {
          commitChoice(denyBtn);
          denyBtn.focus();
        }
      } else if (/^[1-5]$/.test(e.key)) {
        var pick = items[parseInt(e.key, 10) - 1];
        if (pick) {
          e.preventDefault();
          commitChoice(pick);
          pick.focus();
        }
      }
    });
  }

  /* ------------------------------------------------------------------------
     6. Interactive VS Code Extension Showcase
     ------------------------------------------------------------------------ */
  function initVscodeShowcase() {
    var thinkBtn = document.getElementById('vsc-thinking-toggle');
    var thinkBody = document.getElementById('vsc-thinking-body');
    if (thinkBtn && thinkBody) {
      thinkBtn.addEventListener('click', function () {
        var expanded = thinkBtn.getAttribute('aria-expanded') === 'true';
        thinkBtn.setAttribute('aria-expanded', expanded ? 'false' : 'true');
        thinkBody.hidden = expanded;
      });
    }

    var activateEditorTab = bindTabGroup('[data-vsc-tab]', '[data-vsc-file]', 'data-vsc-tab', 'data-vsc-file');

    var fileTriggers = document.querySelectorAll('[data-vsc-open]');
    for (var f = 0; f < fileTriggers.length; f++) {
      fileTriggers[f].addEventListener('click', function () {
        var targetFile = this.getAttribute('data-vsc-open');
        if (activateEditorTab && targetFile) activateEditorTab(targetFile, false);
      });
    }

    var card = document.getElementById('vsc-perm-card');
    var dot = document.getElementById('vsc-perm-dot');
    var icon = document.getElementById('vsc-perm-icon');
    var badge = document.getElementById('vsc-perm-badge');
    var actions = document.getElementById('vsc-perm-actions');
    var resetRow = document.getElementById('vsc-perm-reset-row');
    var resetBtn = document.getElementById('vsc-perm-reset');
    if (!card || !actions) return;

    var decisionConfig = {
      'allow-once': { cls: 'outcome-allow', dot: 'is-ok', icon: '✓', label: 'Allowed once' },
      'allow-session': { cls: 'outcome-allow', dot: 'is-ok', icon: '✓', label: 'Allowed (session)' },
      'allow-always': { cls: 'outcome-always', dot: 'is-purple', icon: '✓', label: 'Saved to .atc/config.json' },
      'deny': { cls: 'outcome-deny', dot: 'is-deny', icon: '✗', label: 'Denied' },
      'revise': { cls: 'outcome-revise', dot: 'is-accent', icon: '↺', label: 'Revision sent' }
    };

    var btns = actions.querySelectorAll('[data-vsc-decision]');
    for (var i = 0; i < btns.length; i++) {
      btns[i].addEventListener('click', function () {
        var d = this.getAttribute('data-vsc-decision');
        var cfg = decisionConfig[d];
        if (!cfg) return;
        card.className = 'vsc-perm-card is-resolved ' + cfg.cls;
        if (dot) dot.className = 'vsc-dot ' + cfg.dot;
        if (icon) icon.textContent = cfg.icon;
        if (badge) badge.textContent = cfg.label;
        actions.hidden = true;
        if (resetRow) resetRow.hidden = false;
        if (resetBtn) resetBtn.focus();
      });
    }

    if (resetBtn) {
      resetBtn.addEventListener('click', function () {
        card.className = 'vsc-perm-card';
        if (dot) dot.className = 'vsc-dot is-warn';
        if (icon) icon.textContent = '⚠';
        if (badge) badge.textContent = '';
        actions.hidden = false;
        if (resetRow) resetRow.hidden = true;
        if (btns[0]) btns[0].focus();
      });
    }
  }

  /* ------------------------------------------------------------------------
     7. Copy-to-Clipboard (Accurate Success & Failure Reporting)
     ------------------------------------------------------------------------ */
  function fallbackCopy(text) {
    var area = document.createElement('textarea');
    area.value = text;
    area.setAttribute('readonly', '');
    area.style.position = 'fixed';
    area.style.opacity = '0';
    document.body.appendChild(area);
    area.select();
    var ok = false;
    try {
      ok = document.execCommand('copy') === true;
    } catch (e) {
      ok = false;
    }
    document.body.removeChild(area);
    return ok;
  }

  function resetCopyButton(btn) {
    if (!btn) return;
    if (btn._copyTimer) {
      clearTimeout(btn._copyTimer);
      btn._copyTimer = null;
    }
    btn.classList.remove('is-copied');
    var label = btn.querySelector('.copy-label') || btn;
    label.textContent = t('start.copy');
  }

  function initInstallTabs() {
    var shellTag = document.getElementById('install-shell-tag');
    var copyBtn = document.getElementById('install-copy-btn');
    var meta = {
      unix: { target: 'code-unix', shell: 'bash / zsh' },
      win: { target: 'code-win', shell: 'PowerShell' },
      vscode: { target: 'code-vscode', shell: 'VS Code CLI' }
    };

    bindTabGroup('[data-install]', '[data-install-panel]', 'data-install', 'data-install-panel', function (key) {
      var cfg = meta[key];
      if (!cfg) return;
      if (shellTag) shellTag.textContent = cfg.shell;
      if (copyBtn) {
        copyBtn.setAttribute('data-copy-target', cfg.target);
        resetCopyButton(copyBtn);
      }
    });
  }

  function initCopyButtons() {
    var buttons = document.querySelectorAll('.copy-btn[data-copy-target]');
    for (var i = 0; i < buttons.length; i++) {
      buttons[i].addEventListener('click', function () {
        var btn = this;
        var target = document.getElementById(btn.getAttribute('data-copy-target'));
        if (!target) return;
        var text = target.textContent || '';

        function showStatus(ok) {
          if (btn._copyTimer) clearTimeout(btn._copyTimer);
          var label = btn.querySelector('.copy-label') || btn;
          label.textContent = t(ok ? 'start.copied' : 'start.copyFailed');
          btn.classList.toggle('is-copied', !!ok);
          btn._copyTimer = setTimeout(function () {
            resetCopyButton(btn);
          }, 1600);
        }

        if (navigator.clipboard && navigator.clipboard.writeText) {
          navigator.clipboard.writeText(text).then(
            function () { showStatus(true); },
            function () { showStatus(fallbackCopy(text)); }
          );
        } else {
          showStatus(fallbackCopy(text));
        }
      });
    }
  }

  /* ------------------------------------------------------------------------
     8. Bootstrap (Runs Immediately Since Script Is at End of <body>)
     ------------------------------------------------------------------------ */
  function init() {
    applyLanguage(detectInitialLang(), false);
    initLanguageDropdown();
    initThemeToggle();
    initMobileMenu();
    bindTabGroup('[data-mech]', '[data-mech-panel]', 'data-mech', 'data-mech-panel');
    initInstallTabs();
    initTuiShowcase();
    initVscodeShowcase();
    initCopyButtons();
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', init);
  } else {
    init();
  }
})();
