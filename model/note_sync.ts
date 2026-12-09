// What of a reader's notes and folders changed since a sync last asked
// (note_sync_changes; see core/note_sync.ts and migrations/0054_note_sync.ts):
// a page of them, in order, as they are now, those deleted by their ids.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { NoteFolder } from '../core/notes.ts';
import { nextSyncCursor, syncNoteOf, type SyncCursor, type SyncNote } from '../core/note_sync.ts';
import { NoteQueries } from './notes.ts';

export type SyncChanges = {
  cursor: SyncCursor,
  // whether there are more to ask for now
  more: boolean,
  folders: NoteFolder[],
  notes: SyncNote[],
  deletedFolderIds: string[],
  deletedNoteIds: string[],
};

type ChangeRow = { kind: 'note' | 'folder', item_id: string, deleted: boolean, xid: string, seq: string };

// A reader's changes after a cursor, at most so many (see core/note_sync.ts)
const findChanges = async(
  db: Kysely<Database>, userId: string, since: SyncCursor, limit: number,
): Promise<SyncChanges> => db.transaction().setIsolationLevel('repeatable read').execute(async(trx) => {
  // the snapshot the changes are read in, and what may still be saved before it
  const { xmin } = (await sql<{ xmin: string }>`
    select pg_snapshot_xmin(pg_current_snapshot())::text as xmin
  `.execute(trx)).rows[0]!;
  const rows     = (await sql<ChangeRow>`
    select c.kind, c.item_id::text, c.deleted, c.xid::text, c.seq::text from note_sync_changes c
    where c.user_id = ${ userId }
      and (c.xid, c.seq) > (${ String(since.xid) }::xid8, ${ String(since.seq) }::bigint)
    -- (the columns, not the text they're selected as)
    order by c.xid, c.seq
    limit ${ limit + 1 }
  `.execute(trx)).rows;
  const page     = rows.slice(0, limit);
  const last     = page.at(-1);
  const of       = (kind: 'note' | 'folder', deleted: boolean) => (
    page.filter((r) => r.kind === kind && r.deleted === deleted).map((r) => r.item_id)
  );
  const noteIds  = of('note', false);
  const notes    = await NoteQueries.findNotesById(trx, userId, noteIds);
  const markdown = await NoteQueries.findNotesMarkdown(trx, userId, noteIds);
  const changed  = new Set(of('folder', false));

  return {
    cursor:           nextSyncCursor(
      since,
      last === undefined ? undefined : { xid: BigInt(last.xid), seq: BigInt(last.seq) },
      rows.length > limit,
      BigInt(xmin),
    ),
    more:             rows.length > limit,
    folders:          (await NoteQueries.findFolders(trx, userId)).filter((f) => changed.has(f.id)),
    notes:            notes.map((n) => syncNoteOf(n, markdown.get(n.id) ?? null)),
    deletedFolderIds: of('folder', true),
    deletedNoteIds:   of('note', true),
  };
});

export const NoteSyncQueries = { findChanges };
