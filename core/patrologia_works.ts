// The works of the Patrologia Latina, each a book of its own, from its
// volumes' scans (see core/patrologia_columns.ts) and contents (the works
// and their parts, see core/patrologia_contents.ts): a work runs from the
// column it begins at to the column before the next entry's, on the pages
// with those columns (a page shared by two works is in both), and a work
// continued in the next volume goes on there, in the same book. Its pages are
// numbered by their columns ("101-102"; "CLXXXIII, 1-2" in a work printed in
// two volumes), and cited by them with their volume ([volume 183, page 1]:
// citations give a column as a page), and by its parts (books, chapters,
// letters, sermons). Pure functions; cli/commands/import_patrologia.command.ts
// reads the volumes and saves the works.
import type { Page, SuryaPage } from '../types.ts';
import type { PartName } from './book_part_names.ts';
import type { ContentsDivision, ContentsEntry, DivisionKind } from './patrologia_contents.ts';
import type { CitationPart } from './summa_thml.ts';

export const PATROLOGIA_LATINA = 'Patrologia Latina';

// A volume read: its number, its scans and pages (in order, a page a scan),
// its scans' left columns (undefined for none), and its contents
export type PatrologiaVolume = {
  volume: number,
  scans: SuryaPage[],
  pages: Page[],
  columns: (number | undefined)[],
  entries: ContentsEntry[],
  divisions: ContentsDivision[][],
};

export type PatrologiaWork = {
  id: string,
  title: string,
  author: string,
  firstVolume: number,
  lastVolume: number,
  // its pages, numbered from 1, and its scans, numbered as its pages are
  pages: Page[],
  scans: SuryaPage[],
  places: { pageNumber: number, parts: CitationPart[] }[],
  names: PartName[],
};

const ROMAN: [number, string][] = [
  [100, 'C'], [90, 'XC'], [50, 'L'], [40, 'XL'], [10, 'X'], [9, 'IX'], [5, 'V'], [4, 'IV'], [1, 'I'],
];

export const romanNumeral = (n: number): string => {
  const [value, numeral] = ROMAN.find(([v]) => v <= n) ?? [0, ''];
  return value === 0 ? '' : numeral + romanNumeral(n - value);
};

// A work's id: its volume, first column and title ("pl-150-101-commentaria-in-epistolas-s-pauli")
export const workId = (volume: number, column: number | null, title: string): string => {
  const slug = title.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase()
    .replace(/æ/g, 'ae').replace(/œ/g, 'oe')
    .replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '')
    .slice(0, 60).replace(/-$/, '');
  return `pl-${ volume }-${ column ?? 0 }-${ slug }`;
};

// A work's id made unique among those of the works before it (`taken`):
// two works can begin on the same column with the same title ("Notitia
// historica", one for each of two authors), or titles the same in their
// first 60 letters; the second is numbered ("pl-132-1063-notitia-historica-2")
export const uniqueWorkId = (id: string, taken: ReadonlySet<string>): string => {
  const numbered = (n: number): string => (n === 1 ? id : `${ id }-${ n }`);
  let n          = 1;
  while (taken.has(numbered(n))) {
    n += 1;
  }
  return numbered(n);
};

// An author's name as one name: " and " is between names (see core/authors.ts)
const oneName = (author: string) => author.replace(/\s+(?:and|&)\s+/gi, ', ').trim();

// The part types a division is cited by: a letter as Augustine's are (by
// chapter) and as footnotes give it (by position), a sermon or homily by
// sermon and by position
const PART_TYPES: Record<DivisionKind, string[]> = {
  part:        ['part'],
  book:        ['book'],
  chapter:     ['chapter'],
  letter:      ['chapter', 'position'],
  sermon:      ['sermon', 'position'],
  homily:      ['sermon', 'position'],
  question:    ['question'],
  distinction: ['distinction'],
  article:     ['article'],
};

// The ways a division's parts are cited: each part's types, every one with
// every other's ([book 2, letter 3]: [book 2, chapter 3], [book 2, position 3])
const citedAs = (parts: ContentsDivision['parts']): CitationPart[][] => parts.reduce<CitationPart[][]>(
  (all, p) => all.flatMap((before) => PART_TYPES[p.type].map((type) => [...before, { type, value: p.value }])),
  [[]],
);

// A volume's entries' runs of columns: from each's first column to the
// column before the next entry beginning after it (or the volume's last; one
// beginning at the same column as the next has that page only); an
// entry numbered in roman numerals runs over the pages before the first with
// columns, after the Elenchus. Indexes are left out (they end the work before).
export type Run = { entry: ContentsEntry, divisions: ContentsDivision[], scans: number[] };

export const volumeRuns = (v: PatrologiaVolume): Run[] => {
  const lastColumn = Math.max(0, ...v.columns.flatMap((c) => (c === undefined ? [] : [c + 1])));
  const firstScan  = v.columns.findIndex((c) => c !== undefined);
  const romanUsed  = v.entries.findIndex((e) => e.column === null && e.kind !== 'index');

  return v.entries.flatMap((entry, i) => {
    const next  = v.entries.slice(i + 1).map((e) => e.column).find((c): c is number => c !== null);
    const after = v.entries.slice(i + 1).map((e) => e.column)
      .find((c): c is number => c !== null && c > (entry.column ?? 0));
    // (one beginning where the next does is on that page alone)
    const end   = next === entry.column ? next + 1 : (after ?? lastColumn + 1) - 1;
    const begun = entry.column;

    if (entry.kind === 'index') {
      return [];
    }
    else if (begun === null) {
      // the prolegomena numbered in roman numerals: the first such entry's
      const front = v.scans.map((_, k) => k).filter((k) => k > 0 && k < firstScan && v.pages[k]!.blocks.length > 0);
      return i === romanUsed && front.length > 0 ? [{ entry, divisions: [], scans: front }] : [];
    }
    else {
      const read = v.columns
        .map((c, k) => ({ c, k }))
        .filter(({ c }) => c !== undefined && c + 1 >= begun && c <= end)
        .map(({ k }) => k);
      // (a work begun on a page whose columns weren't read, before the first
      // read: the pages before it without columns, as many as it needs)
      const before = read[0] === undefined ? 0 : Math.ceil(Math.max(0, v.columns[read[0]]! - begun) / 2);
      const back   = v.scans.map((_, k) => k)
        .filter((k) => read[0] !== undefined && k < read[0] && k >= read[0] - before && v.columns[k] === undefined);
      const first  = back.length === before ? (back[0] ?? read[0]) : read[0];
      const last   = read.at(-1);
      // the pages between, plates among them, too
      const scans = first === undefined || last === undefined
        ? []
        : v.scans.map((_, k) => k).filter((k) => k >= first && k <= last);
      return scans.length > 0 ? [{ entry, divisions: v.divisions[i] ?? [], scans }] : [];
    }
  });
};

const sameWork = (a: ContentsEntry, b: ContentsEntry) => {
  const key = (e: ContentsEntry) => e.title.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase()
    .replace(/[^a-z]/g, '');
  return a.author === b.author && key(a) === key(b);
};

// A run of a work in a volume
export type WorkPart = { v: PatrologiaVolume, run: Run };

// Whether a volume's run continues the work its volume before ended with
// (the last part given): its first, marked continued or of the same author
// and title
export const continuesWork = (last: WorkPart, v: PatrologiaVolume, runIndex: number): boolean => {
  const run = volumeRuns(v)[runIndex];
  return runIndex === 0 && run !== undefined && last.v.volume === v.volume - 1 && run.entry.kind === 'work'
    && (run.entry.continued || sameWork(last.run.entry, run.entry));
};

// The works of the volumes, in order: each volume's runs, a run continuing
// the work the volume before ended with (see continuesWork) added to it
export const groupRuns = (volumes: PatrologiaVolume[]): WorkPart[][] => {
  const works: WorkPart[][] = [];

  [...volumes].sort((a, b) => a.volume - b.volume).forEach((v) => {
    volumeRuns(v).forEach((run, i) => {
      const last = works.at(-1);
      if (last !== undefined && continuesWork(last.at(-1)!, v, i)) {
        last.push({ v, run });
      }
      else {
        works.push([{ v, run }]);
      }
    });
  });

  return works;
};

// A page's columns' printed number ("101-102"; with its volume's, in a work
// printed in more than one: "CLXXXIII, 101-102"); "" for none
const printedColumns = (column: number | undefined, volume: number, volumes: number) => {
  const columns = column === undefined ? '' : `${ column }-${ column + 1 }`;
  return volumes > 1 && column !== undefined ? `${ romanNumeral(volume) }, ${ columns }` : columns;
};

// A work, from its runs in its volumes, in order
export const patrologiaWork = (parts: WorkPart[]): PatrologiaWork => {
  const first   = parts[0]!;
  const count   = new Set(parts.map((p) => p.v.volume)).size;
  const located = parts.flatMap((p) => p.run.scans.map((k) => ({ v: p.v, k, divisions: p.run.divisions })));

  const pages = located.map(({ v, k }, i) => ({
    ...v.pages[k]!,
    pageNumber:        i + 1,
    printedPageNumber: printedColumns(v.columns[k], v.volume, count),
  }));
  const scans = located.map(({ v, k }, i) => ({ ...v.scans[k]!, page: i + 1 }));

  // each page's columns, and the divisions over them (a division runs to the
  // column before the next one)
  const places = located.flatMap(({ v, k, divisions }, i) => {
    const column = v.columns[k];
    if (column === undefined) {
      return [];
    }
    else {
      const sorted = [...divisions].sort((a, b) => a.column - b.column);
      const over   = sorted.filter((d, n) => {
        const next = sorted.slice(n + 1).find((e) => e.column > d.column)?.column ?? Infinity;
        return d.column <= column + 1 && next > column;
      });
      return [
        ...[column, column + 1].map((c) => [{ type: 'volume', value: v.volume }, { type: 'page', value: c }]),
        ...over.flatMap((d) => citedAs(d.parts)),
      ].map((cited) => ({ pageNumber: i + 1, parts: cited }));
    }
  });

  const names = parts.flatMap((p) => p.run.divisions).map((d) => ({ parts: citedAs(d.parts)[0]!, name: d.name }));

  return {
    id:          workId(first.v.volume, first.run.entry.column, first.run.entry.title),
    title:       first.run.entry.title,
    author:      oneName(first.run.entry.author),
    firstVolume: first.v.volume,
    lastVolume:  parts.at(-1)!.v.volume,
    pages,
    scans,
    places,
    names:       names.filter((n, i) => names.findIndex((m) => sameParts(m.parts, n.parts)) === i),
  };
};

// The works of the volumes, all given
export const patrologiaWorks = (volumes: PatrologiaVolume[]): PatrologiaWork[] => (
  groupRuns(volumes).map(patrologiaWork)
);

const sameParts = (a: CitationPart[], b: CitationPart[]) => (
  a.length === b.length && a.every((p, i) => p.type === b[i]!.type && p.value === b[i]!.value)
);
