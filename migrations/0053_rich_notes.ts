import { Kysely, sql } from 'kysely';

// Notes with formatted text, titles, tags and images, and Evernote notes
// imported (see core/rich_text.ts, core/enex.ts and api/evernote_import.service.ts).
//
// notes: title ('' for none); body_html, what the reader wrote as HTML,
// cleaned to the tags and attributes allowed (core/rich_text.ts), body kept
// as its plain text (to search); tags, the reader's own. Notes made before
// have their text made HTML: its paragraphs, escaped.
//
// note_assets: the images and files of notes, stored in DigitalOcean Spaces
// (or a folder, without it; see lib/asset_store.ts) by their content's
// SHA-256, so one stored twice is kept once. A note's HTML refers to them as
// /api/notes/assets/<id>, which only their reader can open.
//
// evernote_notes: the Evernote notes a reader has imported, each with its
// note, as kindle_clippings: key, what it's known by (its title and when it
// was made), version (when it was last changed, as Evernote has it), to tell
// on importing again which are new or changed; note_id null once the note was
// deleted, so it isn't made again.
//
// evernote_imports: an .enex file being imported, and how it went.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table notes
    add column title text not null default '',
    add column body_html text not null default '',
    add column tags text[] not null default '{}'`.execute(db);

  // each paragraph's text escaped (& < > "), its lines kept apart
  await sql`update notes set body_html = coalesce((
    select string_agg('<p>' || replace(
      replace(replace(replace(replace(trim(para), '&', '&amp;'), '<', '&lt;'), '>', '&gt;'), '"', '&quot;'),
      chr(10), '<br>') || '</p>', '' order by n)
    from regexp_split_to_table(body, '\\n\\s*\\n') with ordinality as t(para, n)
    where trim(para) <> ''
  ), '') where body <> ''`.execute(db);

  await sql`create index notes_tags_idx on notes using gin (tags)`.execute(db);

  await sql`create table note_assets (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    note_id bigint not null references notes (id) on delete cascade,
    storage_key text not null,
    content_type text not null,
    size integer not null,
    file_name text not null default '',
    created_at timestamptz not null default now()
  )`.execute(db);

  await sql`create index note_assets_note_idx on note_assets (note_id)`.execute(db);
  await sql`create index note_assets_key_idx on note_assets (storage_key)`.execute(db);

  await sql`create table evernote_notes (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    key text not null,
    version text not null,
    note_id bigint references notes (id) on delete set null,
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now(),
    unique (user_id, key)
  )`.execute(db);

  await sql`create unique index evernote_notes_note_idx on evernote_notes (note_id)`.execute(db);

  await sql`create trigger evernote_notes_updated_at
    before update on evernote_notes
    for each row execute function notes_set_updated_at()`.execute(db);

  await sql`create table evernote_imports (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    folder_id bigint references note_folders (id) on delete set null,
    file_name text not null,
    status text not null default 'running',
    notes integer not null default 0,
    created integer not null default 0,
    updated integer not null default 0,
    unchanged integer not null default 0,
    deleted integer not null default 0,
    skipped_files integer not null default 0,
    error text,
    created_at timestamptz not null default now(),
    updated_at timestamptz not null default now()
  )`.execute(db);

  await sql`create trigger evernote_imports_updated_at
    before update on evernote_imports
    for each row execute function notes_set_updated_at()`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table evernote_imports`.execute(db);
  await sql`drop table evernote_notes`.execute(db);
  await sql`drop table note_assets`.execute(db);
  await sql`alter table notes drop column tags, drop column body_html, drop column title`.execute(db);
}
