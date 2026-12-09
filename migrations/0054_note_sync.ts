import { Kysely, sql } from 'kysely';

// Syncing a reader's notes with an app of theirs elsewhere (an Obsidian
// vault; see core/note_sync.ts and api/note_sync.controller.ts).
//
// notes: version, counted up by a trigger on every change, so one changed
// meanwhile isn't overwritten (a change sent with the version it was made
// from is refused when it's another); body_markdown, the Markdown the note's
// text was last written as (in the vault), kept as written, null once it's
// written as HTML here.
//
// note_sync_changes: each note and folder last made, changed or deleted, by
// triggers on notes and note_folders, one row each (the latest): its
// transaction's id (xid), so a sync can ask for what changed since it last
// asked without missing what a transaction still open then saves after (see
// core/note_sync.ts), and seq, to order those of one transaction.
//
// api_tokens: a reader's personal tokens, for an app of theirs to sync their
// notes with (sent as "Authorization: Bearer <token>", see
// api/api_tokens.middleware.ts): kept as their SHA-256, never as made.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table notes
    add column version integer not null default 1,
    add column body_markdown text`.execute(db);

  await sql`create function notes_count_version() returns trigger as $$
    begin
      new.version = old.version + 1;
      return new;
    end
    $$ language plpgsql`.execute(db);

  await sql`create trigger notes_version
    before update on notes
    for each row execute function notes_count_version()`.execute(db);

  await sql`create table note_sync_changes (
    seq bigserial not null,
    user_id bigint not null,
    kind text not null check (kind in ('note', 'folder')),
    item_id bigint not null,
    xid xid8 not null default pg_current_xact_id(),
    deleted boolean not null default false,
    primary key (kind, item_id)
  )`.execute(db);

  await sql`create index note_sync_changes_user_idx on note_sync_changes (user_id, xid, seq)`.execute(db);

  await sql`create function note_sync_log() returns trigger as $$
    declare
      row_kind text := case when tg_table_name = 'notes' then 'note' else 'folder' end;
    begin
      if tg_op = 'DELETE' then
        insert into note_sync_changes (user_id, kind, item_id, deleted)
          values (old.user_id, row_kind, old.id, true)
          on conflict (kind, item_id) do update set
            seq = nextval('note_sync_changes_seq_seq'), xid = pg_current_xact_id(), deleted = true;
        return old;
      else
        insert into note_sync_changes (user_id, kind, item_id, deleted)
          values (new.user_id, row_kind, new.id, false)
          on conflict (kind, item_id) do update set
            seq = nextval('note_sync_changes_seq_seq'), xid = pg_current_xact_id(), deleted = false;
        return new;
      end if;
    end
    $$ language plpgsql`.execute(db);

  for (const table of ['notes', 'note_folders']) {
    await sql`create trigger ${ sql.raw(`${ table }_sync_log`) }
      after insert or update or delete on ${ sql.table(table) }
      for each row execute function note_sync_log()`.execute(db);
  }

  // what's there now, for a first sync
  await sql`insert into note_sync_changes (user_id, kind, item_id)
    select user_id, 'folder', id from note_folders order by id`.execute(db);
  await sql`insert into note_sync_changes (user_id, kind, item_id)
    select user_id, 'note', id from notes order by id`.execute(db);

  await sql`create table api_tokens (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    name text not null,
    token_hash text not null unique,
    created_at timestamptz not null default now(),
    last_used_at timestamptz
  )`.execute(db);

  await sql`create index api_tokens_user_idx on api_tokens (user_id)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table api_tokens`.execute(db);
  await sql`drop trigger note_folders_sync_log on note_folders`.execute(db);
  await sql`drop trigger notes_sync_log on notes`.execute(db);
  await sql`drop function note_sync_log`.execute(db);
  await sql`drop table note_sync_changes`.execute(db);
  await sql`drop trigger notes_version on notes`.execute(db);
  await sql`drop function notes_count_version`.execute(db);
  await sql`alter table notes drop column version, drop column body_markdown`.execute(db);
}
