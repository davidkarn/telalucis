// St. Bonaventure's works in the Quaracchi edition (Doctoris Seraphici S.
// Bonaventurae Opera Omnia, 1882-1902), OCR'd with surya a volume at a time
// (../latin_pdfs/221_Bonaventura), imported each work a book of its own (see
// cli/commands/import_quaracchi.command.ts): "In Primum Librum Sententiarum"
// rather than "Volume I", its pages numbered as the edition numbers them, so
// that citations of it by volume and page ("I. 643b") find them. A volume's
// prefaces and prolegomena, numbered in Roman numerals apart from its works,
// are a book of their own.
//
// Each work's scans are given by hand (checked against the volumes' running
// heads and title pages): which of a volume's results, from which scan to
// which. A page's number is its scan's plus the number most of the work's
// scans in that results file are numbered past theirs (as the edition's
// numbering reads in their heads: see printed_page_numbers in
// core/book_pages.ts), so a page whose head was misread is numbered all the
// same. Pure functions.
import type { Page, SuryaPage } from '../types.ts';

export const BONAVENTURE = 'Bonaventure, Saint, Cardinal, ca. 1217-1274';

// A volume's surya results folder (and PDF name), in QUARACCHI_DIR's results
export const quaracchiVolume = (volume: string): string => (
  `1221-1274,_Bonaventura,_Doctoris_Seraphici_Opera_Omnia_(Quaracchi)_Vol_${ volume },_LT`
);

// Scans `firstScan` to `lastScan` (surya's page numbers, from 1) of a
// volume's results (quaracchiVolume), and the volume's scans on archive.org
// (Boston College's: its pages are the scans, numbered from 0)
export type QuaracchiScans = { results: string, archive: string, firstScan: number, lastScan: number };

// How a work's pages are cited (see core/quaracchi_sentences.ts): a book of
// the Commentary on the Sentences, or by page only
export type QuaracchiPlaces = { kind: 'sentences', book: number } | { kind: 'pages' };

export type QuaracchiWork = {
  id: string,
  title: string,
  // the volume, as cited ("I. 643b")
  volume: number,
  scans: QuaracchiScans[],
  numbering: 'arabic' | 'roman',
  // its first and last pages, as numbered (Roman numerals' values)
  pages: [number, number],
  places: QuaracchiPlaces,
};

export const QUARACCHI_WORKS: QuaracchiWork[] = [
  {
    id:        'bonaventure-opera-omnia-i-praefatio',
    title:     'Opera Omnia, Tomus I: Praefatio Generalis et Prolegomena in Primum Librum Sententiarum',
    volume:    1,
    scans:     [{ results: quaracchiVolume('01_(1)'), archive: 'doctorisseraphic11bona', firstScan: 15, lastScan: 102 }],
    numbering: 'roman',
    pages:     [1, 88],
    places:    { kind: 'pages' },
  },
  {
    id:        'bonaventure-in-i-sententiarum',
    title:     'In Primum Librum Sententiarum',
    volume:    1,
    scans:     [
      { results: quaracchiVolume('01_(1)'), archive: 'doctorisseraphic11bona', firstScan: 103, lastScan: 518 },
      { results: quaracchiVolume('01_(2)'), archive: 'doctorisseraphic12bona', firstScan: 7, lastScan: 460 },
    ],
    numbering: 'arabic',
    pages:     [1, 870],
    places:    { kind: 'sentences', book: 1 },
  },
];

const ROMAN: [number, string][] = [
  [100, 'C'], [90, 'XC'], [50, 'L'], [40, 'XL'], [10, 'X'], [9, 'IX'], [5, 'V'], [4, 'IV'], [1, 'I'],
];

export const toRoman = (n: number): string => {
  let rest = n;
  return ROMAN.reduce((out, [value, numeral]) => {
    let s = out;
    while (rest >= value) {
      s    += numeral;
      rest -= value;
    }
    return s;
  }, '');
};

const romanValue = (numeral: string): number | null => (
  /^[IVXLC]+$/i.test(numeral)
    ? [...numeral.toUpperCase()].reduce((sum, l, i, all) => {
        const value: Record<string, number> = { I: 1, V: 5, X: 10, L: 50, C: 100 };
        const v                             = value[l]!;
        return sum + (v < (value[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
    : null
);

// How much is added to a scan's number for its page's: the commonest
// difference among the scans whose number was read (in the numbering given)
export const scanOffset = (pages: Page[], numbering: QuaracchiWork['numbering']): number | null => {
  const counts = new Map<number, number>();
  for (const p of pages) {
    const read = numbering === 'arabic'
      ? (/^\d+$/.test(p.printedPageNumber) ? Number(p.printedPageNumber) : null)
      : romanValue(p.printedPageNumber);
    if (read !== null) {
      counts.set(read - p.pageNumber, (counts.get(read - p.pageNumber) ?? 0) + 1);
    }
  }
  return [...counts].sort((a, b) => b[1] - a[1])[0]?.[0] ?? null;
};

// A work's pages, numbered as the edition numbers them (see the top), from
// its volumes' pages (built from their results, by scan: pageNumber the
// scan's); and the scan of each page, by its number. An error when a work's
// scans aren't there or aren't numbered as it says.
export const workPages = (
  work: QuaracchiWork, volumes: Map<string, Page[]>,
): { pages: Page[], scanOf: Map<number, { results: string, scan: number }> } => {
  const pages: Page[] = [];
  const scanOf        = new Map<number, { results: string, scan: number }>();

  for (const part of work.scans) {
    const own    = (volumes.get(part.results) ?? [])
      .filter((p) => p.pageNumber >= part.firstScan && p.pageNumber <= part.lastScan);
    const offset = scanOffset(own, work.numbering);
    if (own.length !== part.lastScan - part.firstScan + 1 || offset === null) {
      throw new Error(`${ work.id }: scans ${ part.firstScan }-${ part.lastScan } of ${ part.results } aren't there or numbered`);
    }

    for (const p of own) {
      const n = p.pageNumber + offset;
      pages.push({ ...p, pageNumber: n, printedPageNumber: work.numbering === 'arabic' ? String(n) : toRoman(n) });
      scanOf.set(n, { results: part.results, scan: p.pageNumber });
    }
  }

  const [first, last] = work.pages;
  if (pages[0]?.pageNumber !== first || pages.at(-1)?.pageNumber !== last || scanOf.size !== pages.length) {
    throw new Error(`${ work.id }: its pages are ${ pages[0]?.pageNumber }-${ pages.at(-1)?.pageNumber } `
      + `(${ pages.length }, ${ scanOf.size } numbers), not ${ first }-${ last }`);
  }
  return { pages, scanOf };
};

// A footnote's first block begins with its number ("<sup>3</sup> Vat. ...")
const NUMBERED = /^\s*(?:<p>)?\s*<sup>\s*\d+\s*<\/sup>/;

// A page with its footnotes labelled Footnote: surya labels many Text. The
// footnotes are those blocks at or below the first in the page's lower half
// either labelled Footnote or beginning with a footnote's number (they're
// under a rule across the page, below both columns' text)
export const withFootnotes = (page: SuryaPage): SuryaPage => {
  const height = page.image_bbox[3];
  const tops   = page.blocks
    .filter((b) => b.bbox[1] > height / 2 && (b.label === 'Footnote' || NUMBERED.test(b.html)))
    .map((b) => b.bbox[1]);
  const top    = tops.length > 0 ? Math.min(...tops) - 3 : Infinity;

  return {
    ...page,
    blocks: page.blocks.map((b) => (
      b.label === 'Text' && b.bbox[1] >= top ? { ...b, label: 'Footnote' } : b
    )),
  };
};

// Where a work is on archive.org: its first page there (from which its other
// pages follow on, see web/src/core/source_link.ts), when its scans are all
// one item's; else a search for its items
export const archiveUrl = (work: QuaracchiWork): string => {
  const items = [...new Set(work.scans.map((s) => s.archive))];
  return items.length === 1
    ? `https://archive.org/details/${ items[0] }/page/n${ work.scans[0]!.firstScan - 1 }`
    : `https://archive.org/search?query=${ items.map((i) => `identifier%3A${ i }`).join('+OR+') }`;
};

// The work a volume's page (as numbered) is in, of these works
export const workAt = (
  works: QuaracchiWork[], volume: number, page: number,
): QuaracchiWork | undefined => works.find((w) => (
  w.volume === volume && w.numbering === 'arabic' && page >= w.pages[0] && page <= w.pages[1]
));

