import { Kysely, sql } from 'kysely';

// Books readers suggest the library add (POST /book-suggestions; see
// core/book_suggestions.ts): a title, its author and where it may be found
// (url: archive.org, say; '' when not given), with who suggested it (name
// and email, '' when not given; user_id when signed in). status: 'new'
// until it's dealt with ('queued' or 'declined').
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table book_suggestions (
    id bigserial primary key,
    title text not null,
    author text not null default '',
    url text not null default '',
    name text not null default '',
    email text not null default '',
    user_id bigint references users (id) on delete set null,
    status text not null default 'new' check (status in ('new', 'queued', 'declined')),
    created_at timestamptz not null default now()
  )`.execute(db);

  await sql`create index book_suggestions_status_idx on book_suggestions (status, created_at)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table book_suggestions`.execute(db);
}
