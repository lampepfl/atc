import type { BlockingPromptEvent, ServerEvent } from './protocol';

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
    if (this.maxEvents < 1) {
      return;
    }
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

  private activeTurnStart(): number {
    for (let i = this.events.length - 1; i >= 0; i--) {
      const type = this.events[i]!.type;
      if (type === 'turn_end') {
        break;
      }
      if (type === 'turn_start') {
        return i;
      }
    }
    return -1;
  }

  private trimCoherently(): void {
    while (this.events.length > this.maxEvents) {
      const active = this.activeTurnStart();
      if (active === 0) {
        this.trimActiveTurn();
      } else if (active > 0 && this.events[0]!.type === 'turn_start') {
        // Drop a whole earlier turn without consuming the start of the active turn.
        const end = this.events.findIndex((e) => e.type === 'turn_end');
        this.events.splice(0, end < 0 ? active : end + 1);
      } else {
        // Leading output chunks have no turn or tool left to attach to.
        let count = 1;
        while (count < this.events.length && ORPHANABLE_STREAM_TYPES.has(this.events[count]!.type)) {
          count++;
        }
        this.events.splice(0, count);
      }
    }
  }

  /** Preserve turn_start and prefer removing a complete tool block or an older stream chunk. */
  private trimActiveTurn(): void {
    for (let i = 1; i < this.events.length - 1; i++) {
      const item = this.events[i]!;
      if (item.type === 'tool_start') {
        const end = this.events.findIndex((e, idx) => idx > i && e.type === 'tool_end' && e.id === item.id);
        if (end > i) {
          this.events.splice(i, end - i + 1);
          return;
        }
      } else if (item.type === 'delta' || item.type === 'thinking' || item.type === 'assistant_end') {
        this.events.splice(i, 1);
        return;
      }
    }
    this.events.splice(1, 1);
  }
}
