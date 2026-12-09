import { Kysely, sql } from 'kysely';

// Readers' note folders in folders (see core/note_folders.ts): parent_id,
// the folder one is in (null: at the top). No two folders in the same one
// (or at the top) have the same name, case aside. A folder deleted has what
// it held moved up into its own (see model/notes.ts: deleteFolder); the
// foreign key's "set null" only keeps one from pointing at none.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table note_folders
    add column parent_id bigint references note_folders (id) on delete set null`.execute(db);

  await sql`create index note_folders_parent_idx on note_folders (parent_id)`.execute(db);

  await sql`create unique index note_folders_name_idx
    on note_folders (user_id, coalesce(parent_id, 0), lower(name))`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop index note_folders_name_idx`.execute(db);
  await sql`alter table note_folders drop column parent_id`.execute(db);
}
