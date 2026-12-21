import { Kysely, sql } from 'kysely';

// When each book and citation was made (created_at) and last changed
// (updated_at): null for those made before this (when isn't known), now() for
// those made after. updated_at is kept by a trigger: set to now() when a row
// changes, but not when the update sets it itself (sync-books copying a row
// keeps its source's times) or changes only the columns given to the trigger
// (citations' source_snippet, a cache filled where they're read). The
// citations' index is sync-books --new's, finding each book's latest change
// of its citations (see model/book_sync.ts).
export async function up(db: Kysely<unknown>): Promise<void> {
  for (const table of ['books', 'citations']) {
    await sql`alter table ${ sql.raw(table) }
      add column created_at timestamptz,
      add column updated_at timestamptz`.execute(db);
    await sql`alter table ${ sql.raw(table) }
      alter column created_at set default now(),
      alter column updated_at set default now()`.execute(db);
  }

  await sql`create function touch_updated_at() returns trigger as $$
    begin
      -- (tg_argv is null for a trigger given no columns)
      if new.updated_at is not distinct from old.updated_at
        and (to_jsonb(new) - coalesce(tg_argv, '{}')) is distinct from (to_jsonb(old) - coalesce(tg_argv, '{}')) then
        new.updated_at = now();
      end if;
      return new;
    end
    $$ language plpgsql`.execute(db);

  await sql`create trigger books_updated_at before update on books
    for each row execute function touch_updated_at()`.execute(db);
  await sql`create trigger citations_updated_at before update on citations
    for each row execute function touch_updated_at('source_snippet')`.execute(db);

  await sql`create index citations_source_book_updated_idx
    on citations (source_book_id, updated_at)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop index citations_source_book_updated_idx`.execute(db);
  await sql`drop trigger citations_updated_at on citations`.execute(db);
  await sql`drop trigger books_updated_at on books`.execute(db);
  await sql`drop function touch_updated_at()`.execute(db);
  for (const table of ['books', 'citations']) {
    await sql`alter table ${ sql.raw(table) } drop column created_at, drop column updated_at`.execute(db);
  }
}
