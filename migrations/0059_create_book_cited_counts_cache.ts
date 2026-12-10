import { Kysely, sql } from 'kysely';

// The citations of each cited book counted (GET /books/most-cited, and the
// related books of a book's overview), cached: counting them all takes most
// of a second here and several on a small server. Filled whole when it's
// asked for and empty; emptied with page_cited_counts_cache whenever what's
// counted changes (see model/book_cited_counts_cache.ts). Not tied to books:
// a deleted book's row only joins to nothing until the next clearing.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table book_cited_counts_cache (
    book_id text primary key,
    n integer not null
  )`.execute(db);
  await sql`create index book_cited_counts_cache_n_idx
    on book_cited_counts_cache (n desc)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table book_cited_counts_cache`.execute(db);
}
