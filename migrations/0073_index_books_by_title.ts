import { Kysely, sql } from 'kysely';

// The library's list of books (GET /books), sorted by title, a page at a
// time: read from an index in that order, stopping at the page's end, not
// every book (or every Latin one, ?language=la) sorted for each page
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create index books_title_idx on books (title, id)`.execute(db);
  await sql`create index books_language_title_idx on books (language, title, id)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop index books_language_title_idx`.execute(db);
  await sql`drop index books_title_idx`.execute(db);
}
