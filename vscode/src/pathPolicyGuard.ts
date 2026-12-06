import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { checkEditorContentAccess, ConfirmAccessCallback } from './pathPolicyCore';

const defaultConfirm: ConfirmAccessCallback = async (title: string, detail: string): Promise<boolean> => {
  const choice = await vscode.window.showWarningMessage(title, { modal: true, detail }, 'Send Anyway');
  return choice === 'Send Anyway';
};

/**
 * Check an editor document against ATC's active permission & classified-file policy before
 * copying raw editor text into the chat composer or sending it to the main model.
 */
export async function confirmEditorContentAccess(
  client: AtcClient,
  workspaceRoot: string | undefined,
  documentUri: vscode.Uri,
  actionLabel: string,
  confirm: ConfirmAccessCallback = defaultConfirm
): Promise<boolean> {
  return checkEditorContentAccess({
    client,
    workspaceRoot,
    documentUri,
    actionLabel,
    confirm,
  });
}
