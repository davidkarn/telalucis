// The Latin dictionaries (see migrations/0042_create_latin_dictionary.ts):
// replacing them, and reading the words a text's forms may be and a word's
// entries.
import { sql, type Kysely } from 'kysely';
import type { Database, LatinEntrySource } from '../api/database.ts';
import type { FormHit, WordSummary } from '../core/latin_words.ts';

// Rows are inserted this many at a time: the dictionaries have millions
const CHUNK = 2000;

const inChunks = async<T>(rows: T[], insert: (chunk: T[]) => Promise<unknown>): Promise<void> => {
  for (let i = 0; i < rows.length; i += CHUNK) {
    await insert(rows.slice(i, i + CHUNK));
  }
};

// A value as JSON for a jsonb column, without the NUL characters jsonb can't
// hold (the Lexicon's OCR has some)
const jsonText = (value: unknown): string => JSON.stringify(value).replace(/\\u0000/g, '');

// Empties the dictionaries, to import them again
const clearDictionary = async(db: Kysely<Database>): Promise<void> => {
  await sql`truncate latin_form_cells, latin_forms, latin_entries, latin_words`.execute(db);
};

export type LatinWordRow = { id: string, key: string, summary: WordSummary, weight: number };

const insertWords = (db: Kysely<Database>, words: LatinWordRow[]): Promise<void> => (
  inChunks(words, (chunk) => db.insertInto('latin_words')
    .values(chunk.map((w) => ({ id: w.id, key: w.key, summary: jsonText(w.summary), weight: w.weight })))
    .execute())
);

export type LatinEntryRow = { key: string, source: LatinEntrySource, entry: unknown };

const insertEntries = (db: Kysely<Database>, entries: LatinEntryRow[]): Promise<void> => (
  inChunks(entries, (chunk) => db.insertInto('latin_entries')
    .values(chunk.map((e) => ({ key: e.key, source: e.source, entry: jsonText(e.entry) })))
    .execute())
);

// A cell of a word's paradigm: a form, the word it's of (by its id, or for a
// form-of page by its key and part of speech), and the cell's tags
export type LatinFormCell = {
  form: string, wordId: string | null, wordKey: string, pos: string, tags: string[] | null,
};

const insertFormCells = (db: Kysely<Database>, cells: LatinFormCell[]): Promise<void> => (
  inChunks(cells, (chunk) => db.insertInto('latin_form_cells')
    .values(chunk.map((c) => ({
      form:     c.form,
      word_id:  c.wordId,
      word_key: c.wordKey,
      pos:      c.pos,
      tags:     c.tags === null ? null : jsonText(c.tags),
    })))
    .execute())
);

// Gathers the cells imported into latin_forms: each form's words, each with
// the cells it fills. A form-of page's word is the first of its key and part
// of speech; one of no word imported is left out. The forms gathered.
const gatherForms = async(db: Kysely<Database>): Promise<number> => {
  const result = await sql`
    insert into latin_forms (form, word_id, analyses)
    select c.form, coalesce(c.word_id, w.id),
      coalesce(jsonb_agg(distinct c.tags) filter (where c.tags is not null), '[]'::jsonb)
    from latin_form_cells c
    left join lateral (
      select id from latin_words
      where c.word_id is null and key = c.word_key and summary->>'pos' = c.pos
      order by id limit 1
    ) w on true
    where coalesce(c.word_id, w.id) is not null
    group by 1, 2
  `.execute(db);

  await sql`truncate latin_form_cells`.execute(db);
  return Number(result.numAffectedRows ?? 0);
};

export const LatinDictionaryActions = {
  clearDictionary, insertWords, insertEntries, insertFormCells, gatherForms,
};

// The words forms may be (by form), with each word's summary and how common
// it is (see core/latin_words.ts readTokens)
const findFormHits = async(db: Kysely<Database>, forms: string[]): Promise<{
  hits: Map<string, FormHit[]>, summaries: Map<string, WordSummary>, weights: Map<string, number>,
}> => {
  const rows = forms.length === 0 ? [] : await db.selectFrom('latin_forms as f')
    .innerJoin('latin_words as w', 'w.id', 'f.word_id')
    .select(['f.form', 'f.word_id', 'f.analyses', 'w.key', 'w.summary', 'w.weight'])
    .where('f.form', '=', sql<string>`any(${ forms })`)
    .orderBy('f.form')
    .orderBy('f.word_id')
    .execute();
  const hits = new Map<string, FormHit[]>();

  for (const r of rows) {
    hits.set(r.form, [...(hits.get(r.form) ?? []), {
      wordId: r.word_id, lemma: r.key, pos: r.summary.pos, analyses: r.analyses,
    }]);
  }

  return {
    hits,
    summaries: new Map(rows.map((r) => [r.word_id, r.summary])),
    weights:   new Map(rows.map((r) => [r.word_id, r.weight])),
  };
};

// Each dictionary's entries for a lookup key, in the order imported
const findEntries = (
  db: Kysely<Database>, key: string,
): Promise<{ source: LatinEntrySource, entry: unknown }[]> => (
  db.selectFrom('latin_entries')
    .select(['source', 'entry'])
    .where('key', '=', key)
    .orderBy('id')
    .execute()
);

export const LatinDictionaryQueries = { findFormHits, findEntries };
