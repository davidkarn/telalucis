// The Evernote notes a reader has imported, and their imports
// (evernote_notes, evernote_imports; see migrations/0053_rich_notes.ts and
// api/evernote_import.service.ts).
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { StoredEvernote } from '../core/enex.ts';

// The EvernoteImport schema in api.yaml
export type EvernoteImport = {
  id: string, fileName: string, status: 'running' | 'done' | 'failed', notes: number,
  created: number, updated: number, unchanged: number, deleted: number, skippedFiles: number,
  error: string | null, createdAt: string,
};

export type ImportCounts = Pick<EvernoteImport, 'notes' | 'created' | 'updated' | 'unchanged' | 'deleted' | 'skippedFiles'>;

// A reader's import of a note before, by its key
const findEvernote = async(
  db: Kysely<Database>, userId: string, key: string,
): Promise<StoredEvernote | undefined> => {
  const row = await db.selectFrom('evernote_notes')
    .select(['id', 'version', 'note_id'])
    .where('user_id', '=', userId)
    .where('key', '=', key)
    .executeTakeFirst();

  return row === undefined ? undefined : { id: row.id, version: row.version, noteId: row.note_id };
};

// A note's tags now
const findTagsOfNote = async(db: Kysely<Database>, noteId: string): Promise<string[]> => (
  (await db.selectFrom('notes').select('tags').where('id', '=', noteId).executeTakeFirst())?.tags ?? []
);

export type ImportedNote = {
  title: string, body: string, bodyHtml: string, tags: string[], createdAt: string | null,
};

// Make an imported note's note (its text to come, once its files are kept)
// in a folder (null: none), and keep its import; its note's id
const createEvernoteNote = async(
  db: Kysely<Database>, userId: string, key: string, version: string, folderId: string | null,
  note: ImportedNote,
): Promise<string> => {
  const { id } = await db.insertInto('notes')
    .values({
      user_id:     userId,
      folder_id:   folderId,
      book_id:     null,
      page_number: null,
      quote:       '',
      title:       note.title,
      tags:        note.tags,
      ...(note.createdAt === null ? {} : { created_at: new Date(note.createdAt) }),
    })
    .returning('id')
    .executeTakeFirstOrThrow();

  await db.insertInto('evernote_notes').values({ user_id: userId, key, version, note_id: id }).execute();
  return id;
};

// An imported note's text, title and tags changed
const updateImportedNote = async(
  db: Kysely<Database>, noteId: string, note: Partial<ImportedNote>,
): Promise<void> => {
  await db.updateTable('notes')
    .set({
      ...(note.title === undefined ? {} : { title: note.title }),
      ...(note.body === undefined ? {} : { body: note.body }),
      ...(note.bodyHtml === undefined ? {} : { body_html: note.bodyHtml, body_markdown: null }),
      ...(note.tags === undefined ? {} : { tags: note.tags }),
    })
    .where('id', '=', noteId)
    .execute();
};

// The version of a note imported now
const setVersion = async(db: Kysely<Database>, evernoteId: string, version: string): Promise<void> => {
  await db.updateTable('evernote_notes').set({ version }).where('id', '=', evernoteId).execute();
};

type ImportRow = {
  id: string, file_name: string, status: string, notes: number, created: number, updated: number,
  unchanged: number, deleted: number, skipped_files: number, error: string | null, created_at: Date,
};

const importOf = (r: ImportRow): EvernoteImport => ({
  id:           r.id,
  fileName:     r.file_name,
  status:       r.status as EvernoteImport['status'],
  notes:        r.notes,
  created:      r.created,
  updated:      r.updated,
  unchanged:    r.unchanged,
  deleted:      r.deleted,
  skippedFiles: r.skipped_files,
  error:        r.error,
  createdAt:    r.created_at.toISOString(),
});

const importColumns = [
  'id', 'file_name', 'status', 'notes', 'created', 'updated', 'unchanged', 'deleted',
  'skipped_files', 'error', 'created_at',
] as const;

const createImport = async(
  db: Kysely<Database>, userId: string, folderId: string | null, fileName: string,
): Promise<EvernoteImport> => importOf(await db.insertInto('evernote_imports')
  .values({ user_id: userId, folder_id: folderId, file_name: fileName })
  .returning(importColumns)
  .executeTakeFirstOrThrow());

// One of a reader's imports; undefined for one that isn't theirs
const findImport = async(db: Kysely<Database>, userId: string, id: string): Promise<EvernoteImport | undefined> => {
  const row = await db.selectFrom('evernote_imports').select(importColumns)
    .where('id', '=', id).where('user_id', '=', userId)
    .executeTakeFirst();
  return row === undefined ? undefined : importOf(row);
};

// How an import is going, or how it ended
const updateImport = async(
  db: Kysely<Database>, id: string, counts: ImportCounts,
  status: EvernoteImport['status'] = 'running', error: string | null = null,
): Promise<void> => {
  await db.updateTable('evernote_imports')
    .set({
      status,
      error,
      notes:         counts.notes,
      created:       counts.created,
      updated:       counts.updated,
      unchanged:     counts.unchanged,
      deleted:       counts.deleted,
      skipped_files: counts.skippedFiles,
    })
    .where('id', '=', id)
    .execute();
};

// The imports running when the API stopped, as failed (importing the file
// again finishes them)
const failInterrupted = async(db: Kysely<Database>): Promise<void> => {
  await db.updateTable('evernote_imports')
    .set({ status: 'failed', error: sql<string>`'interrupted: import the file again to finish it'` })
    .where('status', '=', 'running')
    .execute();
};

export const EvernoteQueries = { findEvernote, findTagsOfNote, findImport };

export const EvernoteActions = {
  createEvernoteNote, updateImportedNote, setVersion, createImport, updateImport, failInterrupted,
};
