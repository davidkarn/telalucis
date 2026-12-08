import { Kysely, sql } from 'kysely';

// Readers' Kindle clippings (highlights and the notes typed on them, from a
// Kindle's "My Clippings.txt"; see core/kindle_clippings.ts), each kept as a
// note: on the page of a book held where its text was found, or on no book
// (book_id and page_number null) for a book not held, or not found yet. Kept
// as they were last read from the file, to tell on syncing it again which are
// new or changed. key: what the clipping is known by (its book as the Kindle
// names it and where it starts there). note_id: its note; null once the reader
// has deleted it, so it isn't made again. matched_by: how its page was found
// ('title': its book's title and its text; 'text': its text alone); null when
// it wasn't. added_at: when it was made, as the Kindle has it (its local time,
// kept as UTC).
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table notes alter column book_id drop not null`.execute(db);
  await sql`alter table notes alter column page_number drop not null`.execute(db);

  await sql`create table kindle_clippings (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    key text not null,
    kindle_title text not null,
    kindle_author text not null default '',
    location_start integer,
    location_end integer,
    kindle_page text,
    quote text not null default '',
    body text not null default '',
    added_at timestamptz,
    note_id bigint references notes (id) on delete set null,
    matched_by text,
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now(),
    unique (user_id, key)
  )`.execute(db);

  await sql`create index kindle_clippings_user_title_idx on kindle_clippings (user_id, kindle_title)`.execute(db);
  await sql`create unique index kindle_clippings_note_idx on kindle_clippings (note_id)`.execute(db);

  await sql`create trigger kindle_clippings_updated_at
    before update on kindle_clippings
    for each row execute function notes_set_updated_at()`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table kindle_clippings`.execute(db);
  await sql`delete from notes where book_id is null or page_number is null`.execute(db);
  await sql`alter table notes alter column page_number set not null`.execute(db);
  await sql`alter table notes alter column book_id set not null`.execute(db);
}
