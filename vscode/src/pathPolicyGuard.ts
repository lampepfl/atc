import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { isLikelySensitiveFile, isWithinDirectory } from './hostSecurity';
import { PathPolicyEvent, ServerEvent } from './protocol';

let policyQuerySeq = 0;

function queryBackendPathPolicy(client: AtcClient, targetPath: string, timeoutMs = 1500): Promise<PathPolicyEvent | undefined> {
  if (!client.isRunning) {
    return Promise.resolve(undefined);
  }
  const requestId = `pp-${++policyQuerySeq}-${Date.now()}`;
  return new Promise<PathPolicyEvent | undefined>((resolve) => {
    const timer = setTimeout(() => {
      client.off('event', onEvent);
      resolve(undefined);
    }, timeoutMs);

    const onEvent = (ev: ServerEvent) => {
      if (ev.type === 'path_policy' && ev.requestId === requestId) {
        clearTimeout(timer);
        client.off('event', onEvent);
        resolve(ev);
      }
    };

    client.on('event', onEvent);
    if (!client.send({ type: 'check_path_policy', requestId, path: targetPath })) {
      clearTimeout(timer);
      client.off('event', onEvent);
      resolve(undefined);
    }
  });
}

/**
 * Check an editor document against ATC's active permission & classified-file policy before
 * copying raw editor text into the chat composer or sending it to the main model.
 */
export async function confirmEditorContentAccess(
  client: AtcClient,
  workspaceRoot: string | undefined,
  documentUri: vscode.Uri,
  actionLabel: string
): Promise<boolean> {
  if (documentUri.scheme !== 'file') {
    return true;
  }
  const fsPath = documentUri.fsPath;
  const displayPath = workspaceRoot ? path.relative(workspaceRoot, fsPath).replace(/\\/g, '/') : fsPath;

  const backendPolicy = await queryBackendPathPolicy(client, fsPath);
  const reasons: string[] = [];

  if (backendPolicy) {
    if (backendPolicy.classified) {
      reasons.push('it is marked classified by ATC policy');
    }
    if (backendPolicy.access === 'none') {
      reasons.push('ATC policy does not grant read access to it');
    }
    if (!backendPolicy.withinWorkspace) {
      reasons.push('it is outside the active ATC workspace');
    }
  } else {
    if (isLikelySensitiveFile(fsPath)) {
      reasons.push('its path matches a sensitive or secret file pattern');
    }
    if (workspaceRoot && !isWithinDirectory(fsPath, workspaceRoot)) {
      reasons.push('it is outside the active ATC workspace');
    }
  }

  if (reasons.length === 0) {
    return true;
  }

  const choice = await vscode.window.showWarningMessage(
    `Confirm ${actionLabel}`,
    {
      modal: true,
      detail:
        `“${displayPath}” is protected (${reasons.join('; ')}).\n\n` +
        'Copying raw text from this editor will expose it to the main agent model and saved conversation history.',
    },
    'Send Anyway'
  );
  return choice === 'Send Anyway';
}
