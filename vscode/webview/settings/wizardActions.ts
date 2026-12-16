import { ProviderPresetInfo } from '../../src/protocol';
import { CustomProviderApi, ProviderWizardState } from './types';
import { renderWizardModelListHtml } from './wizard';

export function createEmptyWizard(mode: 'onboarding' | 'add', initProject: boolean): ProviderWizardState {
  return {
    mode,
    step: 'choose',
    isCustom: false,
    customName: 'ollama',
    customApi: 'openai',
    url: 'http://localhost:11434/v1',
    apiKey: '',
    probing: false,
    probeError: '',
    probeRequestId: '',
    models: [],
    modelFilter: '',
    selectedModelId: '',
    selectedEffort: 'default',
    initProject,
    saving: false,
  };
}

export function handleWizardInput(
  el: HTMLElement,
  container: HTMLElement,
  getWizard: (mode?: string) => ProviderWizardState | undefined
): boolean {
  const field = el.dataset.wizField;
  const mode = el.dataset.wizMode;
  if (!field || !mode) {
    return false;
  }
  const w = getWizard(mode);
  if (!w) {
    return false;
  }
  const val = (el as HTMLInputElement).value;
  switch (field) {
    case 'customName':
      w.customName = val;
      break;
    case 'url':
      w.url = val;
      break;
    case 'apiKey':
      w.apiKey = val;
      break;
    case 'selectedModelId':
      w.selectedModelId = val;
      break;
    case 'modelFilter': {
      w.modelFilter = val;
      const list = container.querySelector<HTMLElement>('.picker-list');
      if (list) {
        list.innerHTML = renderWizardModelListHtml(w);
      }
      break;
    }
  }
  return true;
}

export function handleWizardChange(
  el: HTMLElement,
  getWizard: (mode?: string) => ProviderWizardState | undefined
): boolean {
  if (el.matches('[data-wiz-field="customApi"]')) {
    const w = getWizard(el.dataset.wizMode);
    if (w) {
      w.customApi = (el as HTMLSelectElement).value as CustomProviderApi;
    }
    return true;
  }
  if (el.matches('[data-wiz-init-project]')) {
    const w = getWizard(el.dataset.wizMode);
    if (w) {
      w.initProject = (el as HTMLInputElement).checked;
    }
    return true;
  }
  return false;
}

export interface WizardClickCallbacks {
  getWizard(mode?: string): ProviderWizardState | undefined;
  getPresets(): ProviderPresetInfo[];
  rerender(): void;
  triggerProbe(w: ProviderWizardState): void;
  finish(w: ProviderWizardState): void;
}

/** Handles click events on provider wizard controls; returns `true` if handled. */
export function handleWizardClick(target: HTMLElement, cb: WizardClickCallbacks): boolean {
  const presetBtn = target.closest<HTMLButtonElement>('[data-wiz-preset]');
  if (presetBtn?.dataset.wizPreset) {
    const w = cb.getWizard(presetBtn.dataset.wizMode);
    const preset = cb.getPresets().find((p) => p.name === presetBtn.dataset.wizPreset);
    if (w && preset) {
      w.isCustom = false;
      w.preset = preset;
      w.apiKey = '';
      w.probeError = '';
      w.step = 'auth';
      cb.rerender();
    }
    return true;
  }

  const customBtn = target.closest<HTMLButtonElement>('[data-wiz-custom]');
  if (customBtn) {
    const w = cb.getWizard(customBtn.dataset.wizMode);
    if (w) {
      w.isCustom = true;
      w.preset = undefined;
      w.apiKey = '';
      w.probeError = '';
      w.step = 'auth';
      cb.rerender();
    }
    return true;
  }

  const quickFill = target.closest<HTMLButtonElement>('[data-wiz-quickfill]');
  if (quickFill?.dataset.wizQuickfill) {
    const w = cb.getWizard(quickFill.dataset.wizMode);
    if (w) {
      w.apiKey = '';
      if (quickFill.dataset.wizQuickfill === 'ollama') {
        w.customName = 'ollama';
        w.customApi = 'openai';
        w.url = 'http://localhost:11434/v1';
      } else if (quickFill.dataset.wizQuickfill === 'lmstudio') {
        w.customName = 'lmstudio';
        w.customApi = 'openai';
        w.url = 'http://localhost:1234/v1';
      } else if (quickFill.dataset.wizQuickfill === 'vllm') {
        w.customName = 'vllm';
        w.customApi = 'openai';
        w.url = 'http://localhost:8000/v1';
      }
      cb.rerender();
    }
    return true;
  }

  const backBtn = target.closest<HTMLButtonElement>('[data-wiz-back]');
  if (backBtn?.dataset.wizBack) {
    const w = cb.getWizard(backBtn.dataset.wizMode);
    if (w) {
      w.step = backBtn.dataset.wizBack as 'choose' | 'auth';
      if (w.step === 'choose') {
        w.apiKey = '';
      }
      w.probeError = '';
      cb.rerender();
    }
    return true;
  }

  const probeBtn = target.closest<HTMLButtonElement>('[data-wiz-probe]');
  if (probeBtn) {
    const w = cb.getWizard(probeBtn.dataset.wizMode);
    if (w) {
      cb.triggerProbe(w);
    }
    return true;
  }

  const skipProbeBtn = target.closest<HTMLButtonElement>('[data-wiz-skip-probe]');
  if (skipProbeBtn) {
    const w = cb.getWizard(skipProbeBtn.dataset.wizMode);
    if (w) {
      w.models = [];
      w.probeError = '';
      w.step = 'model';
      cb.rerender();
    }
    return true;
  }

  const selectModelBtn = target.closest<HTMLButtonElement>('[data-wiz-select-model]');
  if (selectModelBtn?.dataset.wizSelectModel) {
    const w = cb.getWizard(selectModelBtn.dataset.wizMode);
    if (w) {
      w.selectedModelId = selectModelBtn.dataset.wizSelectModel;
      const found = w.models.find((m) => m.modelId === w.selectedModelId);
      w.selectedEffort = found?.reasoning ?? 'default';
      cb.rerender();
    }
    return true;
  }

  const wizEffortBtn = target.closest<HTMLButtonElement>('[data-wiz-effort]');
  if (wizEffortBtn?.dataset.wizEffort) {
    const w = cb.getWizard(wizEffortBtn.dataset.wizMode);
    if (w) {
      w.selectedEffort = wizEffortBtn.dataset.wizEffort;
      cb.rerender();
    }
    return true;
  }

  const finishBtn = target.closest<HTMLButtonElement>('[data-wiz-finish]');
  if (finishBtn) {
    const w = cb.getWizard(finishBtn.dataset.wizMode);
    if (w) {
      cb.finish(w);
    }
    return true;
  }

  return false;
}
