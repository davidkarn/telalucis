import { Kysely, sql } from 'kysely';

// The Latin dictionaries, for reading a Latin text's words (see
// core/latin_words.ts and cli/commands/import_latin_dictionary.command.ts):
// - latin_words: Wiktionary's Latin words, by their ids ("amo:verb:1"), each
//   with its lookup key, a summary of it (core/latin_words.ts WordSummary)
//   and how common it is (its Lewis & Short entry's citations), for choosing
//   among the words a form may be
// - latin_forms: every form each word takes, by its lookup key, and the
//   parts of the word's paradigm it fills (["ablative", "singular"], several
//   for a form that fills several)
// - latin_entries: each dictionary's entries (Wiktionary's, Lewis & Short's,
//   the Lexicon of St. Thomas's), as JSON, by their headwords' lookup keys
// - latin_form_cells: the paradigms' cells as they're imported, before
//   they're gathered into latin_forms; empty otherwise
// Imported whole, replacing what was there.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table latin_words (
    id text primary key,
    key text not null,
    summary jsonb not null,
    weight real not null default 0
  )`.execute(db);

  await sql`create index latin_words_key_idx on latin_words (key)`.execute(db);

  await sql`create table latin_forms (
    form text not null,
    word_id text not null references latin_words(id) on delete cascade,
    analyses jsonb not null,
    primary key (form, word_id)
  )`.execute(db);

  await sql`create table latin_entries (
    id bigserial primary key,
    key text not null,
    source text not null check (source in ('wiktionary', 'lewis_short', 'lexicon')),
    entry jsonb not null
  )`.execute(db);

  await sql`create index latin_entries_key_idx on latin_entries (key)`.execute(db);

  // a form-of page names its word by its key and part of speech, not its id: word_id is null
  await sql`create unlogged table latin_form_cells (
    form text not null,
    word_id text,
    word_key text not null,
    pos text not null,
    tags jsonb
  )`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table latin_form_cells`.execute(db);
  await sql`drop table latin_entries`.execute(db);
  await sql`drop table latin_forms`.execute(db);
  await sql`drop table latin_words`.execute(db);
}
