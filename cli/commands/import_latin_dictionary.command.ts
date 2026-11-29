// Import the Latin dictionaries a Latin text's words are looked up in (see
// migrations/0042_create_latin_dictionary.ts), from learnlatin's converted
// copies of them (learnlatin/resources/dictionaries, made by its
// `npm run data:fetch && npm run data:convert`): Wiktionary's Latin words
// with all their forms (wiktionary/lemmas, and its form-of pages in
// wiktionary/forms_index.json), Lewis & Short (perseus_ls) and the Lexicon of
// St. Thomas (lexicon_of_st_thomas). Each Wiktionary word is summarized with
// the Lewis & Short entry that's it (see core/latin_dictionary.ts). Replaces
// the dictionaries imported before.
//   npm run cli -- import-latin-dictionary [--dir <folder>]
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import {
  lewisShortEntry, lexiconEntry, paradigmCells, printedKey, summarize, wiktionaryEntry, wiktionaryId,
  type RawLewisShort, type RawWiktionary,
} from '../../core/latin_dictionary.ts';
import { lookupKey, type LewisShortEntry, type LexiconEntry } from '../../core/latin_words.ts';
import {
  LatinDictionaryActions, type LatinEntryRow, type LatinFormCell, type LatinWordRow,
} from '../../model/latin_dictionary.ts';

const DEFAULT_DIR = '../../learnlatin/resources/dictionaries';

type Options = { dir?: string };

// A form-of page's words: [headword, part of speech, -1 for a form-of page's
// (others are already among the words' forms), its cells' tags]
type FormOfHit = [string, string, number, string[][]?];

@Command({
  name:        'import-latin-dictionary',
  description: 'Import the Latin dictionaries (Wiktionary, Lewis & Short, the Lexicon of St. Thomas)',
})
export class ImportLatinDictionaryCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dir <folder>', description: `learnlatin's converted dictionaries (${ DEFAULT_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const dir        = options.dir ?? DEFAULT_DIR;
    const lewisShort = new Map<string, LewisShortEntry[]>();
    const lexicon    = new Map<string, LexiconEntry[]>();

    for (const file of await letterFiles(path.join(dir, 'perseus_ls'))) {
      for (const raw of Object.values(await readJson<Record<string, RawLewisShort>>(file))) {
        const entry = lewisShortEntry(raw);
        const key   = printedKey(entry.headword);
        lewisShort.set(key, [...(lewisShort.get(key) ?? []), entry]);
      }
    }
    for (const entries of lewisShort.values()) {
      entries.sort((a, b) => String(a.homograph ?? '').localeCompare(String(b.homograph ?? '')));
    }

    for (const file of await letterFiles(path.join(dir, 'lexicon_of_st_thomas'))) {
      type Raw = Record<string, unknown>;
      for (const raw of Object.values(await readJson<Record<string, Raw | Raw[]>>(file))) {
        for (const e of Array.isArray(raw) ? raw : [raw]) {
          const entry = lexiconEntry(e);
          const key   = printedKey(entry.headword);
          lexicon.set(key, [...(lexicon.get(key) ?? []), entry]);
        }
      }
    }
    console.log(`Lewis & Short: ${ lewisShort.size } headwords; Lexicon of St. Thomas: ${ lexicon.size }`);

    await LatinDictionaryActions.clearDictionary(this.db);
    await LatinDictionaryActions.insertEntries(this.db, [
      ...[...lewisShort].flatMap(([key, entries]) => (
        entries.map((entry): LatinEntryRow => ({ key, source: 'lewis_short', entry }))
      )),
      ...[...lexicon].flatMap(([key, entries]) => (
        entries.map((entry): LatinEntryRow => ({ key, source: 'lexicon', entry }))
      )),
    ]);

    const taken = new Set<string>();
    for (const file of await letterFiles(path.join(dir, 'wiktionary', 'lemmas'))) {
      const words: LatinWordRow[]   = [];
      const entries: LatinEntryRow[] = [];
      const cells: LatinFormCell[]  = [];

      for (const raws of Object.values(await readJson<Record<string, RawWiktionary[]>>(file))) {
        for (const raw of raws) {
          const id                  = wiktionaryId(raw, taken);
          const key                 = lookupKey(raw.word);
          const entry               = wiktionaryEntry(raw, id);
          const { summary, weight } = summarize(entry, key, lewisShort.get(key) ?? []);

          taken.add(id);
          words.push({ id, key, summary, weight });
          entries.push({ key, source: 'wiktionary', entry });
          cells.push(...paradigmCells(entry).map((c) => ({
            form: lookupKey(c.form), wordId: id, wordKey: key, pos: entry.pos, tags: c.tags,
          })));
        }
      }

      await LatinDictionaryActions.insertWords(this.db, words);
      await LatinDictionaryActions.insertEntries(this.db, entries);
      await LatinDictionaryActions.insertFormCells(this.db, cells);
      console.log(`${ path.basename(file) }: ${ words.length } words, ${ cells.length } forms`);
    }

    const formsOf = await readJson<Record<string, FormOfHit[]>>(path.join(dir, 'wiktionary', 'forms_index.json'));
    const formOf  = Object.entries(formsOf).flatMap(([form, hits]) => (
      hits.filter((h) => h[2] === -1).flatMap(([lemma, pos, , tags]) => (
        ((tags ?? []).length > 0 ? tags! : [null]).map((t): LatinFormCell => ({
          form: lookupKey(form), wordId: null, wordKey: lookupKey(lemma), pos, tags: t,
        }))
      ))
    ));
    await LatinDictionaryActions.insertFormCells(this.db, formOf);

    const forms = await LatinDictionaryActions.gatherForms(this.db);
    console.log(`imported ${ taken.size } words, ${ forms } forms of them (${ formOf.length } from form-of pages)`);
  }
}

// A dictionary's files, a letter each ("a.json", "_.json"), in order
const letterFiles = async(folder: string): Promise<string[]> => {
  const names = await fs.readdir(folder).catch(() => {
    throw new Error(`${ folder } not found: run npm run data:fetch && npm run data:convert in learnlatin`);
  });

  return names.filter((n) => /^[a-z_]\.json$/.test(n)).sort().map((n) => path.join(folder, n));
};

const readJson = async<T>(file: string): Promise<T> => JSON.parse(await fs.readFile(file, 'utf8')) as T;
