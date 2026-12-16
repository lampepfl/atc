import { ClientMessage } from '../../src/protocol';
import { ChatGptOAuthState, ModelEditState, ProviderDetailState } from './types';

export interface FormDraftTargets {
  oauth: ChatGptOAuthState;
  providerDetail: ProviderDetailState | undefined;
  editingModel: ModelEditState | undefined;
}

/** Sync live `<input>`/`<select>` edits into in-memory draft state so background `state` refreshes never clobber typing. */
export function syncFormFieldToDraft(el: HTMLElement, targets: FormDraftTargets): boolean {
  if (el.id === 'oauth-paste-input') {
    targets.oauth.draftPasteUrl = (el as HTMLInputElement).value;
    return true;
  }
  if (targets.providerDetail) {
    if (el.id === 'prov-detail-key') {
      targets.providerDetail.draftApiKey = (el as HTMLInputElement).value;
      return true;
    }
    if (el.id === 'prov-detail-url') {
      targets.providerDetail.draftUrl = (el as HTMLInputElement).value;
      targets.providerDetail.dirtyUrl = true;
      return true;
    }
  }
  if (targets.editingModel) {
    const m = targets.editingModel;
    switch (el.id) {
      case 'me-alias':
        m.alias = (el as HTMLInputElement).value;
        return true;
      case 'me-modelId':
        m.modelId = (el as HTMLInputElement).value;
        return true;
      case 'me-displayName':
        m.displayName = (el as HTMLInputElement).value;
        return true;
      case 'me-reasoning':
        m.reasoning = (el as HTMLSelectElement).value;
        return true;
      case 'me-contextWindow':
        m.contextWindow = (el as HTMLInputElement).value;
        return true;
      case 'me-webSearch':
        m.webSearch = (el as HTMLSelectElement).value as 'inherit' | 'true' | 'false';
        return true;
      case 'me-enabled':
        m.enabled = (el as HTMLSelectElement).value === 'true';
        return true;
    }
  }
  return false;
}

/** Read and validate the model editor inputs from `container`, mutating `draft` in place and returning the `configure_model` message. */
export function readModelEditorSubmission(
  container: HTMLElement,
  draft: ModelEditState
): Extract<ClientMessage, { type: 'configure_model' }> | undefined {
  const aliasEl = container.querySelector<HTMLInputElement>('#me-alias');
  const modelIdEl = container.querySelector<HTMLInputElement>('#me-modelId');
  const displayEl = container.querySelector<HTMLInputElement>('#me-displayName');
  const reasoningEl = container.querySelector<HTMLSelectElement>('#me-reasoning');
  const ctxEl = container.querySelector<HTMLInputElement>('#me-contextWindow');
  const wsEl = container.querySelector<HTMLSelectElement>('#me-webSearch');
  const enEl = container.querySelector<HTMLSelectElement>('#me-enabled');

  const alias = draft.isNew ? (aliasEl?.value ?? draft.alias).trim() : draft.alias;
  if (!alias) {
    aliasEl?.focus();
    return undefined;
  }
  draft.alias = alias;
  draft.modelId = (modelIdEl?.value ?? draft.modelId).trim();
  draft.displayName = (displayEl?.value ?? draft.displayName).trim();
  draft.reasoning = reasoningEl?.value ?? draft.reasoning;
  draft.contextWindow = (ctxEl?.value ?? draft.contextWindow).trim();
  draft.webSearch = (wsEl?.value ?? draft.webSearch) as 'inherit' | 'true' | 'false';
  draft.enabled = (enEl?.value ?? String(draft.enabled)) === 'true';
  draft.saving = true;
  draft.saveError = undefined;

  return {
    type: 'configure_model',
    provider: draft.provider,
    alias,
    modelId: draft.modelId || alias,
    displayName: draft.displayName,
    reasoning: draft.reasoning,
    contextWindow: draft.contextWindow,
    webSearch: draft.webSearch === 'inherit' ? null : draft.webSearch === 'true',
    enabled: draft.enabled,
  };
}
