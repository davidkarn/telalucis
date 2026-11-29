// The Latin of Aquinas's works in the Aquinas Opera Omnia mirror
// (../AquinasOperaOmnia): its files with the Latin beside the English, a
// table row each, as rows of the Latin paragraphs and the English beside
// them, to be placed beside the English books' blocks (see
// core/parallel_alignment.ts). A work read from its English files
// (english/Physics3.htm) has the Latin in the file of the same name in the
// folder's root (Physics3.htm), its English the same translation, though
// paragraphed otherwise. The Summa Theologiae, imported in English from
// CCEL (see core/summa_thml.ts), not the mirror, has its Latin beside the
// same translation in the mirror's summa/ folder (see summaLatinFiles). Pure
// functions;
// cli/commands/import_aquinas_latin.command.ts reads the files and saves the
// texts.
import type { ParallelRow } from './parallel_alignment.ts';
import { BLOCK_TAGS, inlineHtml, isLatin, textOf, type AquinasFile } from './aquinas_html.ts';

// Where the mirror's Latin text comes from, as it's credited
export const MIRROR_LATIN = {
  language:    'la',
  relation:    'original',
  source:      'dhspriory.org',
  url:         'https://isidore.co/aquinas/',
  attribution: 'Latin text from the collection of Aquinas\'s works compiled by Fr. Joseph Kenny, O.P., '
    + 'for dhspriory.org.',
} as const;

// The file with a file's Latin beside its English: itself, for a file read
// that way, else the file of its name in the folder's root
export const latinFilePath = (file: AquinasFile): string => (
  file.bilingual === true ? file.path : file.path.replace(/^english\//, '')
);

// The Summa's parts in the mirror's summa/ folder, a folder each, in the
// order of the English book's pages (see core/summa_thml.ts): the First
// Part, the First and Second Parts of the Second, the Third, the Supplement
// and its two appendices
export const SUMMA_FOLDERS = ['FP', 'FS', 'SS', 'TP', 'XP', 'X1', 'X2'] as const;

// A Summa file's place in its part: its introduction (FS-PROLOGUE.html,
// XP-NOTE.html, X1OUT.html) first, then its questions by number
// (FP001.html); null for its contents page (index.html). Its files numbered
// past its questions (FP141.html), and its list of mistyped characters
// (FP000.html), have no rows of Latin and English, and so add nothing.
const summaFileOrder = (folder: string, name: string): number | null => {
  const numbered = name.match(new RegExp(`^${ folder }(\\d+)\\.html$`));

  if (numbered !== null) {
    return Number(numbered[1]);
  }
  else if (name.toLowerCase() === 'index.html' || !name.endsWith('.html')) {
    return null;
  }
  else {
    return -1;
  }
};

// The Summa's files with its Latin beside its English, relative to the
// Opera Omnia folder, in the English book's order: each part's (see
// SUMMA_FOLDERS), given the names of the files in its folder
export const summaLatinFiles = (namesIn: (folder: string) => string[]): string[] => (
  SUMMA_FOLDERS.flatMap((folder) => (
    namesIn(folder)
      .flatMap((name) => {
        const order = summaFileOrder(folder, name);
        return order === null ? [] : [{ name, order }];
      })
      .sort((a, b) => a.order - b.order || a.name.localeCompare(b.name))
      .map(({ name }) => `summa/${ folder }/${ name }`)
  ))
);

// A cell's paragraphs, as inline HTML, those with text
const paragraphsOf = (cell: string): string[] => (
  cell.split(BLOCK_TAGS)
    .map((part) => inlineHtml(part))
    .filter((html) => textOf(html).length > 0)
);

// The share of a cell's text in links: a contents list's is nearly all
const linkedShare = (cell: string): number => {
  const text   = textOf(cell).length;
  const linked = [...cell.matchAll(/<a\b[^>]*href=[^>]*>([\s\S]*?)<\/a>/gi)]
    .reduce((n, m) => n + textOf(m[1]!).length, 0);

  return text === 0 ? 1 : linked / text;
};

// Words more common in one language than the other, to tell a short cell's
// language (isLatin wants 8 words at least)
const LATIN_WORDS   = new Set(('et est in non quod ad cum sed enim autem ut quia sicut ex de per '
  + 'vel etiam ergo igitur unde esse sunt dicendum videtur utrum articulus quaestio lectio caput '
  + 'liber prologus').split(' '));
const ENGLISH_WORDS = new Set(('the and of is that to which it as be not for by this are with from '
  + 'whether article question lecture chapter book reply objection').split(' '));

// A cell's text, and whether it's Latin: its words more often Latin than
// English, and few of its letters Greek
const isLatinCell = (cell: string): boolean => {
  const text    = textOf(cell.replace(BLOCK_TAGS, ' '));
  const words   = text.toLowerCase().split(/[^a-z]+/).filter((w) => w.length > 0);
  const latin   = words.filter((w) => LATIN_WORDS.has(w)).length;
  const english = words.filter((w) => ENGLISH_WORDS.has(w)).length;
  const greek   = (text.match(/[\u0370-\u03ff\u1f00-\u1fff]/g) ?? []).length;

  return text.length > 0 && greek < text.length * 0.2
    && (isLatin(text) || (latin > english) || (latin === english && english === 0 && words.length <= 6));
};

// A row's Latin cell: of those before the last (the English), the first whose
// text is Latin; none when there's none (a row of the Greek and the English,
// in the commentaries on Aristotle, which give his text in three columns: the
// Greek, the Latin, the English)
const latinCell = (cells: string[]): string | null => (
  cells.slice(0, -1).find(isLatinCell) ?? null
);

// A file's rows of Latin and English: each table row of two cells or more
// with text in both, its last cell the English and its Latin cell (see
// latinCell) the Latin; contents lists' rows (nearly all links) left out
export const latinRows = (raw: string): ParallelRow[] => {
  const html = raw
    .replace(/<!--[\s\S]*?-->/g, '')
    .replace(/<(script|style|head|title)\b[\s\S]*?<\/\1>/gi, '')
    // the translators' footnotes' links, on the English side
    .replace(/<a\b[^>]*href="javascript:[^"]*"[^>]*>[\s\S]*?<\/a>/gi, '');
  const rows = html.split(/<tr\b[^>]*>/i).slice(1)
    .map((row) => row.split(/<\/table\b/i)[0]!)
    .map((row) => row.split(/<t[dh]\b[^>]*>/i).slice(1));

  return rows.flatMap((cells): ParallelRow[] => {
    const latin   = latinCell(cells) ?? '';
    const english = cells.at(-1) ?? '';
    const shown   = cells.length >= 2 && latin.length > 0 && linkedShare(latin) < 0.6;
    const text    = shown ? textOf(english.replace(BLOCK_TAGS, ' ')) : '';

    return text.length > 0 && paragraphsOf(latin).length > 0
      ? [{ paragraphs: paragraphsOf(latin), primaryText: text }]
      : [];
  });
};
