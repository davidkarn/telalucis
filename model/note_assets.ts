// Notes' images and files (note_assets; see migrations/0053_rich_notes.ts and
// lib/asset_store.ts): keeping one, finding one of a reader's to open, and
// the stored files no note has any more, to delete.
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';

export type NewAsset = {
  userId: string, noteId: string, key: string, contentType: string, size: number, fileName: string,
};

export type StoredAsset = { key: string, contentType: string, fileName: string };

const createAsset = async(db: Kysely<Database>, a: NewAsset): Promise<string> => (
  (await db.insertInto('note_assets')
    .values({
      user_id:      a.userId,
      note_id:      a.noteId,
      storage_key:  a.key,
      content_type: a.contentType,
      size:         a.size,
      file_name:    a.fileName,
    })
    .returning('id')
    .executeTakeFirstOrThrow()).id
);

// One of a reader's files; undefined for one that isn't theirs
const findAsset = async(db: Kysely<Database>, userId: string, id: string): Promise<StoredAsset | undefined> => {
  const row = await db.selectFrom('note_assets')
    .select(['storage_key', 'content_type', 'file_name'])
    .where('id', '=', id)
    .where('user_id', '=', userId)
    .executeTakeFirst();

  return row === undefined
    ? undefined
    : { key: row.storage_key, contentType: row.content_type, fileName: row.file_name };
};

// The stored files of some of a reader's notes
const findKeysOfNotes = async(db: Kysely<Database>, userId: string, noteIds: string[]): Promise<string[]> => (
  noteIds.length === 0 ? [] : (await db.selectFrom('note_assets')
    .select('storage_key')
    .distinct()
    .where('user_id', '=', userId)
    .where('note_id', 'in', noteIds)
    .execute()).map((r) => r.storage_key)
);

// Of these stored files, those no note has any more
const findUnusedKeys = async(db: Kysely<Database>, keys: string[]): Promise<string[]> => {
  const used = keys.length === 0 ? [] : await db.selectFrom('note_assets')
    .select('storage_key')
    .distinct()
    .where('storage_key', 'in', keys)
    .execute();
  const kept = new Set(used.map((r) => r.storage_key));

  return [...new Set(keys)].filter((k) => !kept.has(k));
};

// Forget a note's files (to keep them again, as its note changed)
const deleteAssetsOfNote = async(db: Kysely<Database>, noteId: string): Promise<void> => {
  await db.deleteFrom('note_assets').where('note_id', '=', noteId).execute();
};

export const NoteAssetQueries = { findAsset, findKeysOfNotes, findUnusedKeys };

export const NoteAssetActions = { createAsset, deleteAssetsOfNote };
