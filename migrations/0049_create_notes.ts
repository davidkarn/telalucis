import { Kysely, sql } from 'kysely';

// Readers' notes on the books of the library (see core/notes.ts): each a
// signed-in user's, quoting the text they selected on a page, with what they
// wrote of it, and kept in one of their folders or in none. The page is kept
// by its book's id and number, and its printed number as it was, with no
// foreign key to books or pages: a book imported again (its pages deleted and
// made again) mustn't take the reader's notes with it. A folder deleted
// leaves its notes in none. updated_at is kept by a trigger.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create function notes_set_updated_at() returns trigger as $$
    begin
      new.updated_at = now();
      return new;
    end
    $$ language plpgsql`.execute(db);

  await sql`create table note_folders (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    name text not null,
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now()
  )`.execute(db);

  await sql`create index note_folders_user_idx on note_folders (user_id, name)`.execute(db);

  await sql`create trigger note_folders_updated_at
    before update on note_folders
    for each row execute function notes_set_updated_at()`.execute(db);

  await sql`create table notes (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    folder_id bigint references note_folders (id) on delete set null,
    book_id text not null,
    page_number integer not null,
    printed_page_number text not null default '',
    quote text not null,
    body text not null default '',
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now()
  )`.execute(db);

  await sql`create index notes_user_idx on notes (user_id, created_at desc)`.execute(db);
  await sql`create index notes_folder_idx on notes (folder_id)`.execute(db);

  await sql`create trigger notes_updated_at
    before update on notes
    for each row execute function notes_set_updated_at()`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table notes`.execute(db);
  await sql`drop table note_folders`.execute(db);
  await sql`drop function notes_set_updated_at`.execute(db);
}
