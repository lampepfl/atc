import { escapeHtml } from './highlight';

/** Smart floating hover tooltip using a single document-level capture scroll listener. */
export function initTooltip(tooltipEl: HTMLDivElement): { hideTooltip: () => void } {
  let tipTimer: number | undefined;
  let tipTarget: HTMLElement | null = null;

  const hideTooltip = (): void => {
    if (tipTimer !== undefined) {
      window.clearTimeout(tipTimer);
      tipTimer = undefined;
    }
    tipTarget = null;
    tooltipEl.classList.remove('visible');
    tooltipEl.classList.add('hidden');
  };

  const positionTooltip = (target: HTMLElement): void => {
    const title = target.dataset.tip;
    if (!title) {
      hideTooltip();
      return;
    }
    const sub = target.dataset.tipSub;
    tooltipEl.innerHTML =
      `<div class="atc-tooltip-title">${escapeHtml(title)}</div>` +
      (sub ? `<div class="atc-tooltip-sub">${escapeHtml(sub)}</div>` : '');
    // Reset position before measuring so a previous right-edge anchor cannot compress width.
    tooltipEl.style.left = '0px';
    tooltipEl.style.top = '0px';
    tooltipEl.classList.remove('hidden');

    const rect = target.getBoundingClientRect();
    const tipRect = tooltipEl.getBoundingClientRect();
    const pad = 8;

    let left = rect.left + rect.width / 2 - tipRect.width / 2;
    left = Math.max(pad, Math.min(left, window.innerWidth - tipRect.width - pad));

    const placeBelow = rect.top < tipRect.height + 18;
    let top = placeBelow ? rect.bottom + 6 : rect.top - tipRect.height - 6;
    top = Math.max(pad, Math.min(top, window.innerHeight - tipRect.height - pad));

    tooltipEl.style.left = `${Math.round(left)}px`;
    tooltipEl.style.top = `${Math.round(top)}px`;
    tooltipEl.classList.add('visible');
  };

  document.addEventListener('mouseover', (e) => {
    const target = (e.target as HTMLElement | null)?.closest<HTMLElement>('[data-tip]') ?? null;
    if (target === tipTarget) {
      return;
    }
    hideTooltip();
    if (!target) {
      return;
    }
    tipTarget = target;
    tipTimer = window.setTimeout(() => {
      if (tipTarget === target && document.contains(target)) {
        positionTooltip(target);
      }
    }, 180);
  });

  document.addEventListener('mouseout', (e) => {
    if (!tipTarget) {
      return;
    }
    const next = (e.relatedTarget as HTMLElement | null)?.closest<HTMLElement>('[data-tip]') ?? null;
    if (next !== tipTarget) {
      hideTooltip();
    }
  });

  document.addEventListener('focusin', (e) => {
    const target = (e.target as HTMLElement | null)?.closest<HTMLElement>('[data-tip]') ?? null;
    if (!target || target === tipTarget) {
      return;
    }
    // Only show keyboard-focus tooltips for keyboard navigation (`:focus-visible`), not mouse clicks.
    try {
      if (!target.matches(':focus-visible')) {
        return;
      }
    } catch {
      return;
    }
    hideTooltip();
    tipTarget = target;
    tipTimer = window.setTimeout(() => {
      if (tipTarget === target && document.contains(target)) {
        positionTooltip(target);
      }
    }, 180);
  });

  document.addEventListener('focusout', () => hideTooltip());

  document.addEventListener('mousedown', hideTooltip);
  document.addEventListener('keydown', hideTooltip);
  window.addEventListener('resize', hideTooltip);
  document.addEventListener('scroll', hideTooltip, { capture: true, passive: true });

  return { hideTooltip };
}
