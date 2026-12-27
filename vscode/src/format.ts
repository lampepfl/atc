/** Shared pure formatting helpers used by both the extension host and the webview. */

import type { StateEvent } from './protocol';

/** Display only. The server resolves the project file for every edit. */
export function projectSettingsTarget(state?: StateEvent): string | undefined {
  if (!state) {
    return undefined;
  }
  // Older servers reported the local file and the enclosing project separately.
  const available = state.projectScopeAvailable ?? (state.projectConfigExists || !!state.parentProjectConfig);
  return available ? state.parentProjectConfig || '.atc/config.json' : undefined;
}

export function formatCompactTokens(n: number): string {
  const short = (value: number, unit: string): string => {
    const tenths = Math.round(value * 10);
    return tenths % 10 === 0 ? `${tenths / 10}${unit}` : `${(tenths / 10).toFixed(1)}${unit}`;
  };
  if (n >= 999_950) {
    return short(n / 1_000_000, 'M');
  }
  if (n >= 1_000) {
    return short(n / 1_000, 'k');
  }
  return String(Math.round(n));
}

export function formatGroupedNumber(n: number): string {
  return Math.round(n).toLocaleString('en-US');
}
