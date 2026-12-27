import type { ClientMessage, ServerEvent } from './protocol';

export interface RequestClient {
  readonly isRunning: boolean;
  on(event: 'event', listener: (event: ServerEvent) => void): unknown;
  off(event: 'event', listener: (event: ServerEvent) => void): unknown;
  send(message: ClientMessage): boolean;
}

/** Install the listener before sending. The caller matches the response type and request id. */
export function requestReply<T>(
  client: RequestClient,
  message: ClientMessage,
  timeoutMs: number,
  select: (event: ServerEvent) => T | undefined
): Promise<T | undefined> {
  return new Promise((resolve) => {
    const finish = (value?: T) => {
      clearTimeout(timer);
      client.off('event', onEvent);
      resolve(value);
    };
    const onEvent = (event: ServerEvent) => {
      const value = select(event);
      if (value !== undefined) {
        finish(value);
      }
    };
    const timer = setTimeout(finish, timeoutMs);
    client.on('event', onEvent);
    if (!client.send(message)) {
      finish();
    }
  });
}
