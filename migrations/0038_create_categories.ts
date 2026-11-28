import { Kysely, sql } from 'kysely';

// Categories, in groups (category_groups: "Era", "School of thought",
// "Genre"), and the authors, books and journals in each (author_categories,
// book_categories, journal_categories).
//
// A group says what it applies to (applies_to: of 'author', 'book' and
// 'journal'; genre is a book's, not an author's) and whether one can be in
// several of its categories (many: several schools of thought, but one era).
// A category can be under another of its group (parent_id: "Metaphysics"
// under "Philosophy"); its name is its parent's once, ignoring case. The
// descriptions are shown to the LLM that sorts things into them (see
// core/category_classification.ts).
//
// A membership was made by hand (source 'manual') or by an LLM ('llm'). An
// LLM's sorting of an author, book or journal into a group's categories is
// kept in category_classifications, with the model and why (notes), even when
// it found none fitting, so it isn't asked again; its member_id is the
// author's, book's or journal's id (no foreign key, spanning three tables).
//
// Deleting a group deletes its categories; deleting a category deletes those
// under it and takes everything out of it; deleting an author, book or
// journal takes it out of its categories. updated_at is kept by triggers.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table category_groups (
    id bigserial primary key,
    name text not null,
    description text not null default '',
    applies_to text[] not null,
    many boolean not null default true,
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now(),
    constraint category_groups_applies_to_check
      check (applies_to <@ array['author', 'book', 'journal'] and cardinality(applies_to) > 0)
  )`.execute(db);

  await sql`create unique index category_groups_name_idx on category_groups (lower(name))`
    .execute(db);

  await sql`create table categories (
    id bigserial primary key,
    group_id bigint not null references category_groups(id) on delete cascade,
    parent_id bigint references categories(id) on delete cascade,
    name text not null,
    description text not null default '',
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now(),
    constraint categories_not_own_parent_check check (parent_id <> id)
  )`.execute(db);

  await sql`create unique index categories_group_parent_name_idx
    on categories (group_id, coalesce(parent_id, 0), lower(name))`.execute(db);
  await sql`create index categories_parent_id_idx on categories (parent_id)`.execute(db);

  for (const table of ['category_groups', 'categories']) {
    await sql`create function ${ sql.raw(table) }_set_updated_at() returns trigger as $$
      begin
        new.updated_at = now();
        return new;
      end
      $$ language plpgsql`.execute(db);

    await sql`create trigger ${ sql.raw(table) }_updated_at
      before update on ${ sql.raw(table) }
      for each row execute function ${ sql.raw(table) }_set_updated_at()`.execute(db);
  }

  const memberships = [
    { table: 'author_categories', column: 'author_id', type: 'bigint', references: 'authors' },
    { table: 'book_categories', column: 'book_id', type: 'text', references: 'books' },
    { table: 'journal_categories', column: 'journal_id', type: 'bigint', references: 'journals' },
  ];

  for (const m of memberships) {
    await sql`create table ${ sql.raw(m.table) } (
      ${ sql.raw(m.column) } ${ sql.raw(m.type) } not null
        references ${ sql.raw(m.references) }(id) on delete cascade,
      category_id bigint not null references categories(id) on delete cascade,
      source text not null default 'manual' check (source in ('manual', 'llm')),
      created_at timestamptz not null default now(),
      primary key (${ sql.raw(m.column) }, category_id)
    )`.execute(db);

    await sql`create index ${ sql.raw(m.table) }_category_id_idx
      on ${ sql.raw(m.table) } (category_id)`.execute(db);
  }

  await sql`create table category_classifications (
    member_kind text not null check (member_kind in ('author', 'book', 'journal')),
    member_id text not null,
    group_id bigint not null references category_groups(id) on delete cascade,
    model text not null,
    notes text not null default '',
    created_at timestamptz not null default now(),
    primary key (member_kind, member_id, group_id)
  )`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table category_classifications`.execute(db);
  await sql`drop table journal_categories`.execute(db);
  await sql`drop table book_categories`.execute(db);
  await sql`drop table author_categories`.execute(db);
  await sql`drop table categories`.execute(db);
  await sql`drop table category_groups`.execute(db);
  await sql`drop function categories_set_updated_at()`.execute(db);
  await sql`drop function category_groups_set_updated_at()`.execute(db);
}
