import {
  AskRequestEvent,
  ContinueRequestEvent,
  PermissionRequestEvent,
  ServerEvent,
  SkillRequestEvent,
  TrustRequestEvent,
} from './protocol';

export type BlockingPromptEvent =
  | PermissionRequestEvent
  | AskRequestEvent
  | SkillRequestEvent
  | ContinueRequestEvent
  | TrustRequestEvent;

export function isBlockingPromptEvent(event: ServerEvent): event is BlockingPromptEvent {
  return (
    event.type === 'permission_request' ||
    event.type === 'ask_request' ||
    event.type === 'skill_request' ||
    event.type === 'continue_request' ||
    event.type === 'trust_request'
  );
}

const ORPHANABLE_STREAM_TYPES: ReadonlySet<ServerEvent['type']> = new Set([
  'delta',
  'thinking',
  'tool_print',
  'command_output',
  'tool_end',
  'assistant_end',
]);

export const DEFAULT_MAX_PENDING_EVENTS = 200;

/**
 * Compactly buffers pre-mount server events so high-volume streaming chunks never evict
 * an active turn's opening event or leave orphaned stream fragments on webview hydration.
 */
export class PendingEventQueue {
  private readonly events: ServerEvent[] = [];

  constructor(private readonly maxEvents = DEFAULT_MAX_PENDING_EVENTS) {}

  get length(): number {
    return this.events.length;
  }

  clear(): void {
    this.events.length = 0;
  }

  drain(): ServerEvent[] {
    return this.events.splice(0);
  }

  enqueue(event: ServerEvent): void {
    // Latest state and setup state are replayed directly from `AtcClient` on `webview_ready`.
    if (event.type === 'state' || event.type === 'ready' || event.type === 'setup_required') {
      return;
    }
    if (event.type === 'session_cleared' || event.type === 'history_restored') {
      this.events.length = 0;
      this.events.push(event);
      return;
    }

    // Coalesce adjacent stream chunks and supersede volatile status snapshots.
    const last = this.events[this.events.length - 1];
    if (event.type === 'delta' && last?.type === 'delta') {
      this.events[this.events.length - 1] = { ...last, ...event, text: last.text + event.text };
      return;
    }
    if (event.type === 'thinking' && last?.type === 'thinking') {
      this.events[this.events.length - 1] = { ...last, ...event, delta: last.delta + event.delta };
      return;
    }
    if (event.type === 'command_output' && last?.type === 'command_output') {
      this.events[this.events.length - 1] = { type: 'command_output', text: last.text + event.text };
      return;
    }
    if (event.type === 'tool_print' && last?.type === 'tool_print' && last.classified === event.classified) {
      this.events[this.events.length - 1] = {
        type: 'tool_print',
        text: last.text + event.text,
        classified: last.classified,
      };
      return;
    }
    if (event.type === 'status' || event.type === 'todos' || event.type === 'suggestion') {
      const prevIdx = this.events.findIndex((e) => e.type === event.type);
      if (prevIdx >= 0) {
        this.events.splice(prevIdx, 1);
      }
    }

    this.events.push(event);
    this.trimCoherently();
  }

  private trimCoherently(): void {
    while (this.events.length > this.maxEvents) {
      // Locate the start of an active (unfinished) turn, if any.
      let activeTurnStart = -1;
      for (let i = this.events.length - 1; i >= 0; i--) {
        const t = this.events[i]!.type;
        if (t === 'turn_end') {
          break;
        }
        if (t === 'turn_start') {
          activeTurnStart = i;
          break;
        }
      }

      if (activeTurnStart > 0) {
        // Evict the oldest complete turn (or oldest pre-turn event) before the active turn.
        if (this.events[0]!.type === 'turn_start') {
          let endIdx = -1;
          for (let i = 1; i < activeTurnStart; i++) {
            if (this.events[i]!.type === 'turn_end') {
              endIdx = i;
              break;
            }
          }
          if (endIdx > 0) {
            this.events.splice(0, endIdx + 1);
          } else {
            this.events.splice(0, activeTurnStart);
          }
        } else {
          this.events.shift();
          this.dropLeadingOrphanedDeltas(activeTurnStart - 1);
        }
        continue;
      }

      if (activeTurnStart === 0) {
        // Active turn itself exceeds the cap: preserve `events[0]` (`turn_start`) and drop
        // the earliest completed inner block (`tool_start..tool_end` or stream delta) after index 0.
        let removed = false;
        for (let i = 1; i < this.events.length - 1; i++) {
          const item = this.events[i]!;
          if (item.type === 'tool_start') {
            const endIdx = this.events.findIndex((e, idx) => idx > i && e.type === 'tool_end' && e.id === item.id);
            if (endIdx > i) {
              this.events.splice(i, endIdx - i + 1);
              removed = true;
              break;
            }
          } else if (item.type === 'delta' || item.type === 'thinking' || item.type === 'assistant_end') {
            this.events.splice(i, 1);
            removed = true;
            break;
          }
        }
        if (!removed) {
          this.events.splice(1, 1);
        }
        continue;
      }

      // No active turn: drop oldest event and clean up any orphaned stream deltas.
      this.events.shift();
      this.dropLeadingOrphanedDeltas(this.events.length);
    }
  }

  private dropLeadingOrphanedDeltas(limit: number): void {
    let drop = 0;
    while (drop < limit && drop < this.events.length && ORPHANABLE_STREAM_TYPES.has(this.events[drop]!.type)) {
      drop++;
    }
    if (drop > 0) {
      this.events.splice(0, drop);
    }
  }
}
