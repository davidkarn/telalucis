import { Kysely, sql } from 'kysely';

// The pages of books readers open, for analytics (see core/page_views.ts):
// each view's book, page and time, and an anonymous id of the visitor
// (visitor_id): a hash of their IP address and user agent with the day's
// salt (analytics_salts), a random value kept only for its day (UTC) and
// then deleted, so a visitor can be counted once a day but not followed
// from one day to the next, and the IP address can't be got back. No IP
// address, user agent or user id is kept; signed_in says only whether the
// reader was signed in. A book's views are deleted with it.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table page_views (
    id bigserial primary key,
    book_id text not null references books(id) on delete cascade,
    page_number integer not null,
    visitor_id text not null,
    signed_in boolean not null default false,
    viewed_at timestamptz not null default now()
  )`.execute(db);

  await sql`create index page_views_viewed_at_idx on page_views (viewed_at)`.execute(db);
  await sql`create index page_views_book_idx on page_views (book_id, viewed_at)`.execute(db);

  await sql`create table analytics_salts (
    day text primary key,         -- "2026-11-28", UTC
    salt text not null
  )`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table analytics_salts`.execute(db);
  await sql`drop table page_views`.execute(db);
}
