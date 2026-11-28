import { Kysely, sql } from 'kysely';

// Texts shown beside a book's own: its original, a translation of it, or
// another version (parallel_texts), in any language, each in blocks on the
// book's pages (parallel_blocks). The book's own text, its page_blocks, is
// the primary one: the pages, footnotes and citations are its. Its language
// is books.language ('en', 'la', 'fr'; null when not known).
//
// A parallel block stands beside the book's blocks from_position to
// to_position on its page (page_blocks.position), so the two can be shown in
// aligned rows; both null when it's only matched to the page as a whole.
// Several of a page's parallel blocks may stand beside the same blocks. A
// book may have several parallel texts, of one language or many (two
// translations, two editions); each is one source's (a book's texts are
// kept apart by source and language, so a source's is replaced when it's
// imported again). license and attribution: what must be shown with it (a
// CC BY-SA text's credit). Deleting a book deletes its parallel texts.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table books add column language text`.execute(db);

  await sql`create table parallel_texts (
    id bigserial primary key,
    book_id text not null references books(id) on delete cascade,
    language text not null,
    relation text not null check (relation in ('original', 'translation', 'version')),
    title text,
    translator text,
    source text not null,
    edition text,
    url text,
    license text,
    attribution text,
    created_at timestamptz not null default now(),
    unique (book_id, source, language)
  )`.execute(db);

  await sql`create table parallel_blocks (
    id bigserial primary key,
    parallel_text_id bigint not null references parallel_texts(id) on delete cascade,
    page_number integer not null,
    position integer not null,
    html text not null,
    from_position integer,
    to_position integer,
    constraint parallel_blocks_range_check check (
      (from_position is null and to_position is null)
      or (from_position is not null and to_position is not null and to_position >= from_position)
    )
  )`.execute(db);

  await sql`create index parallel_blocks_page_idx
    on parallel_blocks (parallel_text_id, page_number, position)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table parallel_blocks`.execute(db);
  await sql`drop table parallel_texts`.execute(db);
  await sql`alter table books drop column language`.execute(db);
}
