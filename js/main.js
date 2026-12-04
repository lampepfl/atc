/* ==========================================================================
   ATC Website — Theme, Compact Language Dropdown & Interactive Showcases
   ========================================================================== */

(function () {
  'use strict';

  var SUPPORTED_LANGS = ['en', 'fr', 'zh', 'jp'];
  var currentLang = 'en';
  var lastTuiChoice = null;
  var lastVscDecision = null;

  function t(key) {
    var dict = (window.ATC_I18N && window.ATC_I18N[currentLang]) || (window.ATC_I18N && window.ATC_I18N.en) || {};
    if (Object.prototype.hasOwnProperty.call(dict, key)) return dict[key];
    var fallback = (window.ATC_I18N && window.ATC_I18N.en) || {};
    return Object.prototype.hasOwnProperty.call(fallback, key) ? fallback[key] : key;
  }

  /* ------------------------------------------------------------------------
     1. Language Detection, Application & Compact Dropdown (en, fr, zh, jp)
     ------------------------------------------------------------------------ */
  function detectInitialLang() {
    try {
      var params = new URLSearchParams(window.location.search);
      var qLang = (params.get('lang') || '').toLowerCase();
      if (qLang === 'ja') qLang = 'jp';
      if (SUPPORTED_LANGS.indexOf(qLang) !== -1) return qLang;

      var saved = (localStorage.getItem('atc-lang') || '').toLowerCase();
      if (SUPPORTED_LANGS.indexOf(saved) !== -1) return saved;

      var nav = (navigator.language || 'en').toLowerCase();
      if (nav.indexOf('fr') === 0) return 'fr';
      if (nav.indexOf('zh') === 0) return 'zh';
      if (nav.indexOf('ja') === 0) return 'jp';
    } catch (e) {}
    return 'en';
  }

  function applyLanguage(lang, persist) {
    if (SUPPORTED_LANGS.indexOf(lang) === -1) lang = 'en';
    currentLang = lang;
    var dict = window.ATC_I18N[lang] || window.ATC_I18N.en;

    document.documentElement.setAttribute('lang', dict.htmlLang || lang);
    document.title = t('meta.title');

    var metaDesc = document.querySelector('meta[name="description"]');
    if (metaDesc) metaDesc.setAttribute('content', t('meta.description'));

    var currentLabel = document.getElementById('lang-current-label');
    if (currentLabel) currentLabel.textContent = dict.langShort || lang.toUpperCase();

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

    var options = document.querySelectorAll('.lang-option[data-lang]');
    for (var k = 0; k < options.length; k++) {
      var active = options[k].getAttribute('data-lang') === lang;
      options[k].classList.toggle('is-active', active);
      options[k].setAttribute('aria-selected', active ? 'true' : 'false');
    }

    var resetBtn = document.getElementById('vsc-perm-reset');
    if (resetBtn) resetBtn.textContent = t('vsc.reset');

    if (lastTuiChoice) {
      var resEl = document.getElementById('tui-choice-result');
      var tuiColors = { once: 't-green', session: 't-green', always: 't-green', deny: 't-red', revise: 't-cyan' };
      if (resEl) {
        resEl.innerHTML = '<span class="' + (tuiColors[lastTuiChoice] || 't-cyan') + '">' + t('tui.choice.' + lastTuiChoice) + '</span>';
      }
    }

    if (lastVscDecision) {
      var badgeEl = document.getElementById('vsc-perm-badge');
      var map = {
        'allow-once': 'vsc.decision.allowOnce',
        'allow-session': 'vsc.decision.allowSession',
        'allow-always': 'vsc.decision.allowAlways',
        'deny': 'vsc.decision.deny'
      };
      if (badgeEl && map[lastVscDecision]) badgeEl.textContent = t(map[lastVscDecision]);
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

    function setOpen(open) {
      menu.hidden = !open;
      trigger.setAttribute('aria-expanded', open ? 'true' : 'false');
    }

    trigger.addEventListener('click', function (e) {
      e.stopPropagation();
      setOpen(menu.hidden);
    });

    var options = menu.querySelectorAll('.lang-option[data-lang]');
    for (var i = 0; i < options.length; i++) {
      options[i].addEventListener('click', function () {
        applyLanguage(this.getAttribute('data-lang'), true);
        setOpen(false);
        trigger.focus();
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

    toggle.addEventListener('click', function () {
      var current = document.documentElement.getAttribute('data-theme') === 'dark' ? 'dark' : 'light';
      var next = current === 'dark' ? 'light' : 'dark';
      document.documentElement.setAttribute('data-theme', next);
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
    }

    btn.addEventListener('click', function () { setOpen(drawer.hidden); });
    drawer.addEventListener('click', function (e) { if (e.target.tagName === 'A') setOpen(false); });
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && !drawer.hidden) setOpen(false); });
  }

  /* ------------------------------------------------------------------------
     4. Reusable Tab Binder
     ------------------------------------------------------------------------ */
  function bindTabGroup(tabSelector, panelSelector, tabAttr, panelAttr, onChange) {
    var tabs = document.querySelectorAll(tabSelector);
    var panels = document.querySelectorAll(panelSelector);
    if (!tabs.length) return;

    function activate(targetKey) {
      for (var i = 0; i < tabs.length; i++) {
        var on = tabs[i].getAttribute(tabAttr) === targetKey;
        tabs[i].classList.toggle('is-active', on);
        tabs[i].setAttribute('aria-selected', on ? 'true' : 'false');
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
        activate(this.getAttribute(tabAttr));
      });
    }
  }

  /* ------------------------------------------------------------------------
     5. Interactive TUI Showcase
     ------------------------------------------------------------------------ */
  function initTuiShowcase() {
    var titleEl = document.getElementById('tui-window-title');
    var modeEl = document.getElementById('tui-window-mode');

    bindTabGroup('[data-tui-scene]', '[data-tui-panel]', 'data-tui-scene', 'data-tui-panel', function (scene) {
      if (!titleEl || !modeEl) return;
      if (scene === 'perm') {
        titleEl.textContent = '? atc · my-scala-app';
        modeEl.textContent = 'local';
        modeEl.className = 'term-mode-tag';
      } else if (scene === 'classified') {
        titleEl.textContent = 'atc · my-scala-app';
        modeEl.textContent = 'local';
        modeEl.className = 'term-mode-tag';
      } else {
        titleEl.textContent = 'atc · my-scala-app';
        modeEl.textContent = 'read-only';
        modeEl.className = 'term-mode-tag is-ro';
      }
    });

    var menu = document.getElementById('tui-perm-menu');
    var resultEl = document.getElementById('tui-choice-result');
    if (!menu || !resultEl) return;

    var items = menu.querySelectorAll('.term-menu-item');
    var colorMap = { once: 't-green', session: 't-green', always: 't-green', deny: 't-red', revise: 't-cyan' };

    for (var i = 0; i < items.length; i++) {
      items[i].addEventListener('click', function () {
        var choice = this.getAttribute('data-tui-choice');
        lastTuiChoice = choice;
        for (var j = 0; j < items.length; j++) {
          var sel = items[j] === this;
          items[j].classList.toggle('is-selected', sel);
          var ptr = items[j].querySelector('.term-pointer');
          if (ptr) ptr.textContent = sel ? '❯' : ' ';
        }
        resultEl.innerHTML = '<span class="' + (colorMap[choice] || 't-cyan') + '">' + t('tui.choice.' + choice) + '</span>';
      });
    }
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

    bindTabGroup('[data-vsc-tab]', '[data-vsc-file]', 'data-vsc-tab', 'data-vsc-file');

    var card = document.getElementById('vsc-perm-card');
    var dot = document.getElementById('vsc-perm-dot');
    var icon = document.getElementById('vsc-perm-icon');
    var badge = document.getElementById('vsc-perm-badge');
    var actions = document.getElementById('vsc-perm-actions');
    var resetRow = document.getElementById('vsc-perm-reset-row');
    var resetBtn = document.getElementById('vsc-perm-reset');
    if (!card || !actions) return;

    var decisionConfig = {
      'allow-once': { cls: 'outcome-allow', dot: 'is-ok', icon: '✓', key: 'vsc.decision.allowOnce' },
      'allow-session': { cls: 'outcome-allow', dot: 'is-ok', icon: '✓', key: 'vsc.decision.allowSession' },
      'allow-always': { cls: 'outcome-always', dot: 'is-purple', icon: '✓', key: 'vsc.decision.allowAlways' },
      'deny': { cls: 'outcome-deny', dot: 'is-deny', icon: '✗', key: 'vsc.decision.deny' }
    };

    var btns = actions.querySelectorAll('[data-vsc-decision]');
    for (var i = 0; i < btns.length; i++) {
      btns[i].addEventListener('click', function () {
        var d = this.getAttribute('data-vsc-decision');
        var cfg = decisionConfig[d];
        if (!cfg) return;
        lastVscDecision = d;
        card.className = 'vsc-perm-card is-resolved ' + cfg.cls;
        if (dot) dot.className = 'vsc-dot ' + cfg.dot;
        if (icon) icon.textContent = cfg.icon;
        if (badge) badge.textContent = t(cfg.key);
        actions.hidden = true;
        if (resetRow) resetRow.hidden = false;
      });
    }

    if (resetBtn) {
      resetBtn.addEventListener('click', function () {
        lastVscDecision = null;
        card.className = 'vsc-perm-card';
        if (dot) dot.className = 'vsc-dot is-warn';
        if (icon) icon.textContent = '⚠';
        if (badge) badge.textContent = '';
        actions.hidden = false;
        if (resetRow) resetRow.hidden = true;
      });
    }
  }

  /* ------------------------------------------------------------------------
     7. Copy-to-Clipboard
     ------------------------------------------------------------------------ */
  function initCopyButtons() {
    var buttons = document.querySelectorAll('.copy-btn[data-copy-target]');
    for (var i = 0; i < buttons.length; i++) {
      buttons[i].addEventListener('click', function () {
        var btn = this;
        var target = document.getElementById(btn.getAttribute('data-copy-target'));
        if (!target) return;
        var text = target.textContent || '';

        function markCopied() {
          btn.textContent = t('start.copied');
          setTimeout(function () { btn.textContent = t('start.copy'); }, 1500);
        }

        if (navigator.clipboard && navigator.clipboard.writeText) {
          navigator.clipboard.writeText(text).then(markCopied, function () { fallbackCopy(text); markCopied(); });
        } else {
          fallbackCopy(text);
          markCopied();
        }
      });
    }
  }

  function fallbackCopy(text) {
    var area = document.createElement('textarea');
    area.value = text;
    area.style.position = 'fixed';
    area.style.opacity = '0';
    document.body.appendChild(area);
    area.select();
    try { document.execCommand('copy'); } catch (e) {}
    document.body.removeChild(area);
  }

  /* ------------------------------------------------------------------------
     8. Bootstrap
     ------------------------------------------------------------------------ */
  document.addEventListener('DOMContentLoaded', function () {
    applyLanguage(detectInitialLang(), false);
    initLanguageDropdown();
    initThemeToggle();
    initMobileMenu();
    bindTabGroup('[data-mech]', '[data-mech-panel]', 'data-mech', 'data-mech-panel');
    bindTabGroup('[data-install]', '[data-install-panel]', 'data-install', 'data-install-panel');
    initTuiShowcase();
    initVscodeShowcase();
    initCopyButtons();
  });
})();
