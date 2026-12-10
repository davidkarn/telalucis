import { Kysely, sql } from 'kysely';

// Faster queries of the library's books (GET /books/most-cited, a book's
// overview, searches):
// - each book's latest copyright check (latestStatusOf and withheldBookIds in
//   model/copyright_status_checks.ts, asked once a book) found from an index
//   in the order it's looked for, which replaces the one on book_id alone
// - the database's JIT compiling turned off: its queries are small enough
//   that compiling them costs more than it saves (a quarter of a second of
//   the most-cited books' count). Set on the database, so it holds for its
//   connections made after; only its owner can, so for another user it's
//   left as it was, with a notice.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create index copyright_status_check_latest_idx
    on copyright_status_check (book_id, created_at desc, id desc)`.execute(db);
  await sql`drop index copyright_status_check_book_id_idx`.execute(db);
  await sql`do $$
    begin
      execute format('alter database %I set jit = off', current_database());
    exception when insufficient_privilege then
      raise notice 'jit left on: only the database''s owner can turn it off';
    end $$`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`do $$
    begin
      execute format('alter database %I reset jit', current_database());
    exception when insufficient_privilege then
      raise notice 'jit left as it was: only the database''s owner can reset it';
    end $$`.execute(db);
  await sql`create index copyright_status_check_book_id_idx
    on copyright_status_check (book_id)`.execute(db);
  await sql`drop index copyright_status_check_latest_idx`.execute(db);
}
