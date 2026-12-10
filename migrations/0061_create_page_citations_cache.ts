import { Kysely, sql } from 'kysely';

// What GET /books/{bookId}/pages/{pageId}/citations answers for each page,
// cached whole: the Bible's most cited pages have thousands of citations,
// read from all over citations and citation_groups, which take seconds when
// the server hasn't them in memory. Filled a page at a time as they're asked
// for; cleared with page_cited_counts_cache whenever what's counted changes
// (see model/page_citations_cache.ts); deleted with its book.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table page_citations_cache (
    book_id text not null references books(id) on delete cascade,
    page_number integer not null,
    citations json not null,
    created_at timestamptz not null default now(),
    primary key (book_id, page_number)
  )`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table page_citations_cache`.execute(db);
}
