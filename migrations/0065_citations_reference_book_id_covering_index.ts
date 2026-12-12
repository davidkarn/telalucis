import { Kysely, sql } from 'kysely';

// Faster citations of a page of a book cited little (citingIdsByParts in
// model/citations.ts): the book's citation ids are read from an index
// holding them (an index-only scan, in order), not from the table, a page
// for each citation, scattered. The Sentences commentary's 4,605 citations
// read 2,000 table pages, and each one's groups thousands more: 9s on prod
// for a page. It replaces the index of their books alone
// (migrations/0001_create_book_tables.ts), which it begins with.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create index citations_reference_book_id_id_idx
    on citations (reference_book_id, id)`.execute(db);
  await sql`drop index citations_reference_book_id_idx`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`create index citations_reference_book_id_idx on citations (reference_book_id)`.execute(db);
  await sql`drop index citations_reference_book_id_id_idx`.execute(db);
}
