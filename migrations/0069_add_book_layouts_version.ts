import { Kysely, sql } from 'kysely';

// The version of the layout code each book's layout was made by (LAYOUT_VERSION in
// core/book_layout.ts): a layout of an earlier one is made again when its book is opened
// (model/book_layouts.ts). Those stored before are 0, made again.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table book_layouts add column version integer not null default 0`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`alter table book_layouts drop column version`.execute(db);
}
