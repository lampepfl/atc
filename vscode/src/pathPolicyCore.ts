import * as path from 'node:path';
import { canonicalizePath, isLikelySensitiveFile, isWithinDirectory, sanitizeUiText } from './hostSecurity';
import { PathPolicyEvent } from './protocol';
import { requestReply, RequestClient } from './serverRequest';

export interface EditorUriLike {
  readonly scheme: string;
  readonly fsPath: string;
}

export type ConfirmAccessCallback = (title: string, detail: string) => Promise<boolean>;

let policyQuerySeq = 0;

export function queryBackendPathPolicy(
  client: RequestClient,
  targetPath: string,
  timeoutMs = 1500
): Promise<PathPolicyEvent | undefined> {
  if (!client.isRunning) {
    return Promise.resolve(undefined);
  }
  const requestId = `pp-${++policyQuerySeq}-${Date.now()}`;
  return requestReply(client, { type: 'check_path_policy', requestId, path: targetPath }, timeoutMs, (event) =>
    event.type === 'path_policy' && event.requestId === requestId ? event : undefined
  );
}

/**
 * Pure policy evaluation & confirmation flow (free of direct `vscode` imports for unit testing).
 */
export async function checkEditorContentAccess(params: {
  client: RequestClient;
  workspaceRoot: string | undefined;
  documentUri: EditorUriLike;
  actionLabel: string;
  confirm: ConfirmAccessCallback;
  timeoutMs?: number;
}): Promise<boolean> {
  const { client, workspaceRoot, documentUri, actionLabel, confirm, timeoutMs } = params;
  if (documentUri.scheme !== 'file' && documentUri.scheme !== 'git') {
    return true;
  }
  const fsPath = documentUri.fsPath;
  const displayPath = workspaceRoot ? path.relative(workspaceRoot, fsPath).replace(/\\/g, '/') : fsPath;

  const wasRunning = client.isRunning;
  const backendPolicy = await queryBackendPathPolicy(client, fsPath, timeoutMs);
  const reasons: string[] = [];

  if (backendPolicy && backendPolicy.path === fsPath) {
    if (backendPolicy.classified) {
      reasons.push('it is marked classified by ATC policy');
    }
    if (backendPolicy.access !== 'read' && backendPolicy.access !== 'write') {
      reasons.push('ATC policy does not grant read access to it');
    }
    if (!backendPolicy.withinWorkspace) {
      reasons.push('it is outside the active ATC workspace');
    }
  } else if (wasRunning) {
    reasons.push('ATC could not verify the file policy');
  } else {
    if (isLikelySensitiveFile(fsPath) || isLikelySensitiveFile(canonicalizePath(fsPath))) {
      reasons.push('its path matches a sensitive or secret file pattern');
    }
    if (workspaceRoot && !isWithinDirectory(fsPath, workspaceRoot)) {
      reasons.push('it is outside the active ATC workspace');
    }
  }

  if (reasons.length === 0) {
    return true;
  }

  const detail =
    `“${sanitizeUiText(displayPath, displayPath.length)}” is protected (${reasons.join('; ')}).\n\n` +
    'Sending this content will expose it to the main agent model and saved conversation history.';
  return confirm(`Confirm ${actionLabel}`, detail);
}
