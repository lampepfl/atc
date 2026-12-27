import { ServerEvent, StateEvent, WebviewToHostMessage } from '../src/protocol';
import { ComposerController } from './composer';
import { WebviewDom } from './dom';
import { PromptCardsController } from './prompts';
import { SettingsUiController } from './settingsUi';
import { SheetsController } from './sheets';
import { TimelineController } from './timeline';

export interface EventDispatchContext {
  dom: WebviewDom;
  timeline: TimelineController;
  prompts: PromptCardsController;
  composer: ComposerController;
  sheets: SheetsController;
  settingsUi: SettingsUiController;
  applyState(state: StateEvent): void;
  updateBusyUI(busy: boolean): void;
  setLiveStatus(text: string): void;
  postHost(msg: WebviewToHostMessage): void;
  consumeAutoRestartAfterProjectInit(): boolean;
}

/** Exhaustive dispatcher for all server-to-webview protocol events. */
export function dispatchServerEvent(ev: ServerEvent, ctx: EventDispatchContext): void {
  switch (ev.type) {
    case 'ready':
      ctx.settingsUi.setCapabilities({
        settingSpecs: ev.settingSpecs ?? ev.state.settingSpecs,
        reasoningEfforts: ev.reasoningEfforts ?? ev.state.reasoningEfforts,
      });
      ctx.composer.setImageLimits(ev.imageLimits ?? ev.state.imageLimits);
      ctx.applyState(ev.state);
      break;
    case 'setup_required':
      ctx.dom.connectionBanner.classList.add('hidden');
      ctx.dom.setupBanner.classList.add('hidden');
      ctx.settingsUi.setSetupRequired(ev);
      break;
    case 'config_written':
      ctx.settingsUi.handleConfigWritten(ev);
      break;
    case 'provider_models':
      ctx.settingsUi.handleProviderModels(ev);
      break;
    case 'provider_saved':
      ctx.settingsUi.handleProviderSaved(ev);
      break;
    case 'chatgpt_login_started':
      ctx.settingsUi.handleChatGptStarted(ev);
      break;
    case 'chatgpt_login_result':
      ctx.settingsUi.handleChatGptResult(ev);
      break;
    case 'open_panel':
      if (ev.panel === 'providers' || ev.panel === 'models' || ev.panel === 'general') {
        ctx.sheets.openConfigTab(ev.panel);
      } else if (ev.panel === 'cost') {
        ctx.sheets.setActiveSheet('cost');
      } else if (ev.panel === 'permissions') {
        ctx.sheets.setActiveSheet('perms');
      } else if (ev.panel === 'skills') {
        ctx.sheets.setActiveSheet('skills');
      }
      break;
    case 'state':
      ctx.applyState(ev);
      break;
    case 'turn_start':
      ctx.composer.setSuggestion(null);
      ctx.updateBusyUI(true);
      ctx.setLiveStatus(
        ev.source === 'run'
          ? 'Running Scala…'
          : ev.source === 'monitor'
            ? 'Handling monitor update…'
            : 'Thinking…'
      );
      if (ev.source === 'user' || ev.source === 'skill' || ev.source === 'run') {
        ctx.timeline.appendUserMessage(ev.input, ev.source === 'run' ? 'run' : undefined, ev.images);
      }
      break;
    case 'status':
      ctx.setLiveStatus(ev.text);
      break;
    case 'thinking':
      ctx.setLiveStatus('Reasoning…');
      if (ev.tokensPerSecond !== undefined) ctx.composer.setStreamSpeed(ev.tokensPerSecond);
      ctx.timeline.appendThinkingDelta(ev.delta);
      break;
    case 'delta':
      ctx.timeline.finishThinking();
      ctx.setLiveStatus('Responding…');
      if (ev.tokensPerSecond !== undefined) ctx.composer.setStreamSpeed(ev.tokensPerSecond);
      ctx.timeline.appendAssistantDelta(ev.text);
      break;
    case 'note':
      if (ev.text) ctx.composer.setStreamSpeed();
      ctx.timeline.appendNote(ev.text);
      break;
    case 'assistant_end':
      ctx.composer.setStreamSpeed();
      ctx.timeline.finishAssistantStep();
      break;
    case 'tool_start':
      ctx.setLiveStatus(ev.title === 'run_scala' || ev.title === '/run' ? 'Running…' : `Running ${ev.title}…`);
      ctx.timeline.startToolStep(ev.id, ev.title, ev.code, ev.texts);
      break;
    case 'tool_print':
      ctx.timeline.appendToolPrint(ev.text, ev.classified);
      break;
    case 'command_running':
      ctx.setLiveStatus(`Running ${ev.command}`);
      ctx.timeline.appendCommandRunning(ev.command);
      break;
    case 'command_output':
      ctx.timeline.appendCommandOutput(ev.text);
      break;
    case 'file_changed':
      ctx.timeline.appendFileChange(ev.path, ev.summary, ev.preview, ev.hasDiff !== false);
      break;
    case 'tool_end':
      ctx.timeline.finishToolStep(ev.success, ev.millis, ev.output, ev.error, ev.images);
      break;
    case 'input_accepted':
      ctx.timeline.appendUserMessage(ev.text, 'steer', ev.images);
      break;
    case 'input_returned':
      ctx.composer.returnText(ev.text);
      for (const { mediaType, dataUri, label } of ev.images ?? []) {
        ctx.composer.addPendingImage({ mediaType, data: dataUri, label });
      }
      break;
    case 'monitor_message':
      ctx.timeline.appendMonitorMessage(ev.text);
      break;
    case 'process_event':
      ctx.timeline.appendProcessStrip(ev.text);
      break;
    case 'todos':
      ctx.sheets.renderTodos(ev.items);
      break;
    case 'suggestion':
      ctx.composer.setSuggestion(ev.text);
      break;
    case 'turn_end':
      ctx.prompts.expireAllOpenPrompts('Expired', false);
      ctx.updateBusyUI(false);
      ctx.timeline.finishTurn(ev.outcome, ev.label, ev.durationSeconds);
      break;
    case 'prompt_cancelled':
      for (const id of ev.ids) {
        ctx.prompts.expirePromptCard(id, ev.reason === 'closed' ? 'Disconnected' : 'Cancelled');
      }
      break;
    case 'info':
      ctx.timeline.appendNotice('info', ev.message);
      break;
    case 'success':
      if (ev.restartRequired) {
        if (ctx.consumeAutoRestartAfterProjectInit()) {
          ctx.postHost({ type: 'restart_backend' });
          break;
        }
        ctx.dom.initProjectBtn.classList.add('hidden');
        ctx.dom.restartAfterInitBtn.classList.remove('hidden');
      }
      ctx.timeline.appendNotice('success', ev.message);
      break;
    case 'warn':
      ctx.timeline.appendNotice('warn', ev.message);
      break;
    case 'error':
      ctx.settingsUi.handleServerError(ev.message);
      if (!ctx.settingsUi.isOnboardingVisible) {
        ctx.timeline.appendNotice('error', ev.message);
      }
      break;
    case 'output_block':
      ctx.timeline.appendOutputBlock(ev.title, ev.content, ev.language);
      break;
    case 'session_cleared':
      ctx.timeline.clearTimeline();
      ctx.composer.setSuggestion(null);
      ctx.composer.clearPendingImages();
      break;
    case 'history_restored':
      ctx.composer.setSuggestion(null);
      ctx.composer.clearPendingImages();
      ctx.timeline.renderRestoredHistory(ev.messages);
      break;
    case 'permission_request':
      ctx.prompts.renderPermissionCard(ev);
      break;
    case 'ask_request':
      ctx.prompts.renderAskCard(ev);
      break;
    case 'skill_request':
      ctx.prompts.renderSkillCard(ev);
      break;
    case 'continue_request':
      ctx.prompts.renderContinueCard(ev);
      break;
    case 'trust_request':
      ctx.prompts.renderTrustCard(ev);
      break;
    case 'title':
    case 'sessions_list':
    case 'path_policy':
    case 'request_done':
    case 'completions':
    case 'images_loaded':
    case 'menu_request':
    case 'confirm_request':
    case 'input_request':
      break;
    default:
      // Checked at compile time; at runtime a newer server may emit unknown event types, which are ignored.
      ev satisfies never;
  }
}
