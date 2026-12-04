// Scripture cited in a Latin text's own lines, in parentheses, as Migne's
// Patrologia prints it: "(Gen. VII)", "(Psal. CXVIII, 105)", "(I Cor. XI,
// 3)", "(III Reg. XVII; Matth. V, 3)": the book abbreviated, a Roman (or
// Arabic) chapter, perhaps a verse. Read as citations of the Bible, as the
// footnotes' are (author "Bible", the book's Douay number, chapter and verse),
// to be linked to the Bible the collection holds. Pure functions.
import type { Citation } from '../types.ts';
import { bookName, printedBookNumber } from './bible.ts';

// Latin abbreviations printedBookNumber doesn't know, as it knows them
const LATIN: Record<string, string> = {
  joan: 'jn', joann: 'jn', jo: 'jn', marc: 'mk', mar: 'mk', judic: 'judg', jud: 'judg', judicum: 'judg',
  reg: 'kings', regum: 'kings', thren: 'lam', jac: 'jas', jacob: 'jas', petr: 'pet', judae: 'jude',
  osee: 'os', ezech: 'ezech', psalm: 'psalm', mich: 'mich', paralip: 'paralip', machab: 'mach',
  apoc: 'apoc', apocal: 'apoc', ecclesiastici: 'eccli', eccles: 'eccles', philipp: 'philipp',
  thessal: 'thess', thes: 'thess', ephes: 'ephes', coloss: 'col', galat: 'gal', hebr: 'hebr',
  deuter: 'deut', levit: 'levit', numer: 'num', exod: 'exod', genes: 'gen', esai: 'isa', isai: 'isa',
  jerem: 'jerem', baruch: 'bar', dan: 'dan', zachar: 'zach', malach: 'mal', soph: 'soph', habac: 'hab',
  agg: 'agg', abd: 'abd', jon: 'jon', nah: 'nah', ruth: 'ruth', job: 'job', esth: 'esth', tob: 'tob',
  judith: 'jdt', sap: 'sap', cant: 'cant', prov: 'prov', eccli: 'eccli', act: 'act', 
  cor: 'cor', tit: 'tit', tim: 'tim', philem: 'philem', joel: 'joel', amos: 'amos', luc: 'luc',
  matth: 'matth', math: 'matth', mat: 'matth', ose: 'os',
  // as OCR misreads them
  psul: 'psal', paal: 'psal', peal: 'psal', pial: 'psal', exech: 'ezech', dent: 'deut', pror: 'prov',
  rom: 'rom', joun: 'jn', mattb: 'matth',
};

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const romanValue = (r: string): number => [...r.toLowerCase()].reduce((n, ch, k, all) => {
  const v = ROMAN[ch]!;
  return n + (v < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -v : v);
}, 0);

const numberOf = (n: string): number => (/^\d+$/.test(n) ? Number(n) : romanValue(n));

// The Douay number of a book as abbreviated ("Joan", "I Cor", "III Reg"), or null
export const latinBookNumber = (ordinal: string | undefined, name: string): number | null => {
  const word   = name.toLowerCase();
  const known  = LATIN[word] ?? word;
  const prefix = ordinal === undefined ? '' : `${ numberOf(ordinal) } `;
  return printedBookNumber(prefix + known);
};

// One reference: a book (its number before it, Roman or Arabic), a chapter,
// a verse or verses
const REFERENCE = /^\s*(?:(?:cf|vid)\w*\.?\s*)?(?:(I{1,3}|IV|[1-4])\s+)?([A-Z][a-z]{1,10})\.?\s+([IVXLC]{1,8}|[ivxlc]{1,8}|\d{1,3})(?:\s*[,.:]\s*(\d{1,3})(?:\s*[-–]\s*(\d{1,3}))?)?[\s.;,]*(?:seqq?\.?|et\s+seq\.?)?\s*$/;

// A parenthesis's references, ";"-separated; [] when a part isn't one
// (another work cited: "(Ethic. II, 1)"), or the book isn't the Bible's
export const scriptureReferences = (inner: string): { book: number, chapter: number, verses: number[], raw: string }[] => {
  const parts = inner.split(/;/).map((part) => {
    const m    = REFERENCE.exec(part);
    const book = m === null ? null : latinBookNumber(m[1], m[2]!);
    if (m === null || book === null) {
      return null;
    }
    else {
      const from   = m[4] === undefined ? undefined : Number(m[4]);
      const to     = m[5] === undefined ? from : Number(m[5]);
      const verses = from === undefined || to === undefined || to < from || to - from > 30
        ? (from === undefined ? [] : [from])
        : Array.from({ length: to - from + 1 }, (_, k) => from + k);
      return { book, chapter: numberOf(m[3]!), verses, raw: part.trim() };
    }
  });

  return parts.every((p) => p !== null) ? parts as NonNullable<typeof parts[number]>[] : [];
};

const text = (html: string) => html.replace(/<[^>]+>/g, ' ').replace(/&nbsp;/g, ' ');

// The Scripture a block of text cites in parentheses, as citations of the
// Bible from the book `bookId`, on the page `page`
export const scriptureCitations = (bookId: string, page: number, html: string): Citation[] => (
  [...text(html).matchAll(/\(([^()]{4,120})\)/g)].flatMap((m) => scriptureReferences(m[1]!).map((r) => ({
    source:          { bookId, footnoteIdentifier: '', footnotePage: page },
    referenceBookId: null,
    author:          'Bible',
    title:           bookName(r.book),
    location:        `${ r.chapter }${ r.verses.length > 0 ? `, ${ r.verses.join(', ') }` : '' }`,
    raw:             r.raw,
    locationsCited:  [[
      { rawLabel: r.raw, type: 'book' as const, values: [r.book] },
      { rawLabel: String(r.chapter), type: 'chapter' as const, values: [r.chapter] },
      ...(r.verses.length > 0 ? [{ rawLabel: r.verses.join(', '), type: 'verse' as const, values: r.verses }] : []),
    ]],
  })))
);
