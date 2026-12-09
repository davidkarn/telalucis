// Syncing a reader's notes with an app of theirs elsewhere (an Obsidian
// vault): what's changed since it last asked (see model/note_sync.ts and
// migrations/0054_note_sync.ts), a page at a time, and where to ask from
// next. Pure functions.
//
// Each note and folder changed is logged with its transaction's id (xid) and
// a number counting up (seq). What changed after a cursor is what's logged
// after it, in that order. A transaction still open when asked (Postgres's
// snapshot: those from its xmin on may be) saves what it changes later, with
// an xid before those seen: so a cursor never moves past the snapshot's xmin,
// and what's at or after it is sent again, to be told apart by its version.
import type { Note } from './notes.ts';
import { htmlMarkdown } from './markdown.ts';

export type SyncCursor = { xid: bigint, seq: bigint };

export const SYNC_START: SyncCursor = { xid: 0n, seq: 0n };

// The most changes sent at once, and by default
export const MAX_SYNC_PAGE = 500;
export const SYNC_PAGE = 200;

// A cursor as given ("<xid>.<seq>"); the start for none; undefined for one
// that isn't one
export const syncCursorOf = (raw: unknown): SyncCursor | undefined => {
  const m = typeof raw === 'string' ? /^(\d{1,20})\.(\d{1,20})$/.exec(raw) : null;

  if (raw === undefined || raw === '') {
    return SYNC_START;
  }
  else if (m === null) {
    return undefined;
  }
  else {
    return { xid: BigInt(m[1]!), seq: BigInt(m[2]!) };
  }
};

export const syncCursorText = (c: SyncCursor): string => `${ c.xid }.${ c.seq }`;

// How many changes are asked for: SYNC_PAGE for none, at most MAX_SYNC_PAGE
export const syncPageOf = (raw: unknown): number => {
  const n = typeof raw === 'string' && /^\d{1,4}$/.test(raw) ? Number(raw) : SYNC_PAGE;
  return Math.min(Math.max(n, 1), MAX_SYNC_PAGE);
};

const compare = (a: SyncCursor, b: SyncCursor): number => (
  a.xid === b.xid ? Number(a.seq - b.seq) : (a.xid < b.xid ? -1 : 1)
);

const earlier = (a: SyncCursor, b: SyncCursor) => (compare(a, b) <= 0 ? a : b);
const later   = (a: SyncCursor, b: SyncCursor) => (compare(a, b) >= 0 ? a : b);

// Where to ask from next, having asked from since: the last change sent (when
// there are more), never past what a transaction open now may still save
// (xmin: the snapshot's) unless that would ask for the same again; with no
// more, all that's visible before xmin has been sent
export const nextSyncCursor = (
  since: SyncCursor, last: SyncCursor | undefined, more: boolean, xmin: bigint,
): SyncCursor => {
  const open = { xid: xmin, seq: 0n };

  if (more && last !== undefined) {
    const next = earlier(last, open);
    return compare(next, since) > 0 ? next : last;
  }
  else {
    return later(since, open);
  }
};

// A note as synced: as listed, with its text as Markdown (as last written
// in the vault, else written from its HTML)
export type SyncNote = Note & { markdown: string };

export const syncNoteOf = (note: Note, bodyMarkdown: string | null): SyncNote => ({
  ...note,
  markdown: bodyMarkdown ?? htmlMarkdown(note.bodyHtml),
});
