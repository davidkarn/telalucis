import { Kysely, sql } from 'kysely';

// Each book's reading sections (core/reading_sections.ts), stored with its
// layout. Those stored before have none, and are of LAYOUT_VERSION 3, so are
// made again (with their sections) when their book is opened, or by
// build-book-layouts.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table book_layouts add column sections json not null default '[]'`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`alter table book_layouts drop column sections`.execute(db);
}
