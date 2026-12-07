// Reading the words OCR corrections go by (see core/ocr_correction.ts): the
// reference's, Latin from the Opera Omnia mirror of Aquinas's works (its
// Latin column: core/aquinas_latin.ts), and the OCR'd books' own, from their
// surya results.
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { latinFilePath, latinRows } from '../core/aquinas_latin.ts';
import { AQUINAS_WORKS } from '../core/aquinas_works.ts';
import { countWords, emptyCounts, type Lexicon, type WordCounts } from '../core/ocr_correction.ts';
import { withoutModelTokens, type SuryaPage } from '../core/book_pages.ts';

export const AQUINAS_DIR = '../AquinasOperaOmnia';

// Latin words in all their forms, from Wiktionary (kaikki.org's extract, CC
// BY-SA), as the learnlatin project converts them: { form: [[lemma, part of
// speech, ...], ...] }, forms without accents, in lower case
export const LATIN_FORMS = path.join(
  os.homedir(), 'Projects/learnlatin/resources/dictionaries/wiktionary/forms_index.json',
);

const textOf = (html: string): string => html.replace(/<[^>]+>/g, ' ');

// The Latin of Aquinas's works in the mirror at `dir`, counted; an error when
// there's none
export const latinReference = async(dir: string): Promise<WordCounts> => {
  const counts = emptyCounts();
  const files  = AQUINAS_WORKS.flatMap((work) => work.files);

  for (const file of files) {
    const html = await fs.readFile(path.join(dir, latinFilePath(file)), 'utf8').catch(() => null);
    if (html !== null) {
      for (const row of latinRows(html)) {
        row.paragraphs.forEach((p) => countWords(counts, textOf(p)));
      }
    }
  }

  if (counts.words.size === 0) {
    throw new Error(`No Latin found in ${ dir } (the Opera Omnia mirror: --reference <folder>)`);
  }
  else {
    return counts;
  }
};

// The Latin forms in a forms index (see LATIN_FORMS), each with "i" for "j"
// too ("objicitur", "obiicitur"), as editions print it either way; a form
// only of names among the names
export const latinForms = async(file: string): Promise<Lexicon> => {
  const index = JSON.parse(await fs.readFile(file, 'utf8')) as Record<string, [string, string][]>;
  const words = new Set<string>();
  const names = new Set<string>();

  for (const [form, entries] of Object.entries(index)) {
    if (/^\p{L}+$/u.test(form)) {
      const kept = entries.every(([, pos]) => pos === 'name') ? names : words;
      kept.add(form);
      kept.add(form.replace(/j/g, 'i'));
    }
  }

  return { words, names };
};

// A surya results file's book: its name and pages (the file has one), the
// model's tokens written out as text taken from its blocks'
export const suryaBook = (json: string): { name: string, pages: SuryaPage[] } => {
  const books = Object.entries(JSON.parse(json) as Record<string, SuryaPage[]>);
  if (books.length !== 1) {
    throw new Error(`Expected one book in the results, found ${ books.length }`);
  }
  else {
    const [name, pages] = books[0]!;
    return {
      name,
      pages: pages.map((p) => ({
        ...p,
        blocks: p.blocks.map((b) => ({ ...b, html: withoutModelTokens(b.html ?? '') })),
      })),
    };
  }
};

// Counts the blocks' words of books' pages into `counts`
export const countPages = (counts: WordCounts, pages: SuryaPage[]): void => {
  for (const page of pages) {
    page.blocks.forEach((b) => countWords(counts, textOf(b.html ?? '')));
  }
};
