// What a sync does with a note, given how it was last synced, its file in
// the vault now, and what the API says of it (see sync.ts, which does it).
import type { ServerNote, SyncedNote } from './types.ts';

export type Step =
  // nothing to do
  | 'nothing'
  // write the note's file as the app has it
  | 'write'
  // send the file's changes to the app
  | 'send'
  // both changed: merge them, and send what's merged (else keep both)
  | 'merge'
  // both changed, and changes aren't sent: keep the file as a copy, and
  // write the app's
  | 'keepBoth'
  // deleted in the app: delete its file (to Obsidian's trash)
  | 'trash'
  // deleted in the app, its file changed since: keep it, as a note not synced
  | 'unlink'
  // deleted in the vault: delete it in the app
  | 'delete'
  // gone from both: forget it
  | 'forget';

export type NoteSides = {
  synced: SyncedNote | undefined,
  // its file's hash now; undefined for none
  fileHash: string | undefined,
  // as the API sends it now; 'deleted'; undefined when it didn't change
  server: ServerNote | 'deleted' | undefined,
  // whether the vault's changes are sent
  sending: boolean,
};

export const stepOf = ({ synced, fileHash, server, sending }: NoteSides): Step => {
  const hasFile       = fileHash !== undefined;
  const fileChanged   = hasFile && synced !== undefined && fileHash !== synced.hash;
  const serverChanged = server !== undefined && server !== 'deleted'
    && (synced === undefined || server.version !== synced.version);

  if (server === 'deleted') {
    return !hasFile ? 'forget' : fileChanged ? 'unlink' : 'trash';
  }
  else if (synced === undefined) {
    // (a file of the note, but not synced here: the plugin's data was lost)
    return server === undefined ? 'nothing' : hasFile ? 'keepBoth' : 'write';
  }
  else if (!hasFile) {
    return serverChanged ? 'write' : sending ? 'delete' : 'nothing';
  }
  else if (serverChanged && fileChanged) {
    return sending ? 'merge' : 'keepBoth';
  }
  else if (serverChanged) {
    return 'write';
  }
  else if (fileChanged) {
    return sending ? 'send' : 'nothing';
  }
  else {
    return 'nothing';
  }
};
