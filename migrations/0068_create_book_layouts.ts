import { Kysely, sql } from 'kysely';

// How each book is laid out, its volumes and table of contents (core/book_layout.ts), worked
// out when its pages, its book_pages_to_citations rows or its part names change
// (model/book_layouts.ts) rather than each time it's opened. Left empty here: a book opened
// without one gets it worked out then, and build-book-layouts works out every book's.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table book_layouts (
    book_id text primary key references books (id) on delete cascade,
    volumes json not null,
    contents json not null,
    created_at timestamptz not null default now()
  )`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table book_layouts`.execute(db);
}
