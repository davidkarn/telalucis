import { Kysely, sql } from 'kysely';

// Collections of works printed in numbered volumes, each work a book of its
// own ("Patrologia Latina"): a book in one points at it
// (books.collection_id), with the volumes it's printed in (its first and
// last, the same for a work in one). A book outlives its collection, losing
// the link. Its pages' columns or pages are cited with their volume (see
// core/patrologia_works.ts). updated_at is kept by a trigger.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table collections (
    id bigserial primary key,
    name text not null unique,
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now()
  )`.execute(db);

  await sql`alter table books
    add column collection_id bigint references collections(id) on delete set null,
    add column collection_first_volume integer,
    add column collection_last_volume integer,
    add constraint books_collection_volumes_check
      check (collection_last_volume >= collection_first_volume)`.execute(db);

  await sql`create index books_collection_id_idx on books (collection_id)`.execute(db);

  await sql`create function collections_set_updated_at() returns trigger as $$
    begin
      new.updated_at = now();
      return new;
    end
    $$ language plpgsql`.execute(db);

  await sql`create trigger collections_updated_at
    before update on collections
    for each row execute function collections_set_updated_at()`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`alter table books
    drop column collection_id, drop column collection_first_volume,
    drop column collection_last_volume`.execute(db);
  await sql`drop table collections`.execute(db);
  await sql`drop function collections_set_updated_at()`.execute(db);
}
