// The places on the pages of the Salmanticenses' Cursus Theologicus in
// Palmé's edition (see core/salmanticenses_works.ts), read from their
// running heads and headings: the right-hand heads give the disputation and
// its dubium ("DISP. VII, DUB. II.", in the first tome with the treatise:
// "TRACT. II, DISP. III, DUB. II."), or chapter ("DISP. I, CAP. I.", in De
// Gratia and De Eucharistia), or, over St. Thomas's text, its question and
// article ("QUÆST. XC, ART. II."); the left-hand heads only the treatise's
// title; and the headings where each begins ("TRACTATUS DECIMUS TERTIUS",
// "DISPUTATIO I.", "DUBIUM UNICUM.", "CAPUT II.", "QUÆSTIO XXVII"). Each
// disputation's paragraphs are numbered on through its dubia ("257.
// Replicabis..."). A page is placed at each place it holds: where it
// begins (the place the page before ends at, or its heads', those that a
// heading on the page doesn't give), and where each heading on it begins
// another.
//
// Each place is a row at each level of detail citations give ("tr. 13,
// disp. 10, dub. 2, n. 193", "tr. 13. d. 10. n. 193"): [treatise 13,
// disputation 10, dubium 2] (or chapter), and [treatise 13, disputation
// 10], each with each paragraph number on the page ([..., position 193]);
// over St. Thomas's text [treatise 13, question 71]; with the page as Palmé
// numbers it in its tome ([volume 7, page 245], of the edition "Palmé"). A
// head that a misreading makes jump (DUB. L for I) is taken only when the
// next heads say the same. Pure functions.
import type { PartName } from './book_part_names.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page } from '../types.ts';
import { numeral } from './poinsot_pages.ts';
import { PALME } from './salmanticenses_works.ts';

export type Division = 'treatise' | 'question' | 'article' | 'disputation' | 'dubium' | 'chapter';

// A place: the divisions it's in
export type Place = Partial<Record<Division, number>>;

// A division read from a head or heading: its type, value, and the title
// after it ("DE PROCESSIONE DIVINARUM")
type Read = { type: Division, value: number, title: string };

const UNITS: Record<string, number> = {
  PRIM: 1, SECUND: 2, TERTI: 3, QUART: 4, QUINT: 5, SEXT: 6, SEPTIM: 7, OCTAV: 8, NON: 9, UNIC: 1,
};

// A number as the headings write it: a Roman numeral as OCR reads it, an
// Arabic one, or an ordinal, compound ones too ("DECIMUS TERTIUS": 13,
// "VIGESIMUS PRIMUS": 21, "UNICUM": 1); null for none
export const ordinal = (words: string): number | null => {
  const w    = words.toUpperCase().replace(/[.,:;]+/g, ' ').trim();
  const unit = (word: string | undefined) => {
    const stem = Object.keys(UNITS).find((u) => word?.startsWith(u) === true);
    return stem === undefined ? null : UNITS[stem]!;
  };
  const tens = /^(DECIM|VIGESIM|VICESIM)\w*(?:\s+(\w+))?/.exec(w);
  if (tens !== null) {
    const base = tens[1] === 'DECIM' ? 10 : 20;
    return base + (unit(tens[2]) ?? 0);
  }
  else {
    return unit(w.split(' ')[0]) ?? numeral(w.split(' ')[0] ?? '');
  }
};

const text = (html: string): string => html
  .replace(/<[^>]+>/g, ' ').replace(/&amp;/g, '&').replace(/\s+/g, ' ').trim();

// a number after a division's name: a numeral, or ordinal words
const NUM = String.raw`((?:DECIM\w*|VIGESIM\w*|VICESIM\w*)(?:\s+(?:PRIM|SECUND|TERTI|QUART|QUINT|SEXT|SEPTIM|OCTAV|NON)\w*)?|PRIM\w*|SECUND\w*|TERTI\w*|QUART\w*|QUINT\w*|SEXT\w*|SEPTIM\w*|OCTAV\w*|NON\w*|UNIC\w*|[IVXLCHN1]{1,9}\b|\d{1,3}\b)`;

const read = (type: Division, m: RegExpExecArray | null, title = ''): Read[] => {
  const value = m === null ? null : ordinal(m[1]!);
  return value === null || value < 1 ? [] : [{ type, value, title }];
};

// The title after a heading's number: "TRACTATUS XXI. DE INCARNATIONE." ->
// "DE INCARNATIONE"
const after = (words: string, m: RegExpExecArray | null): string => (
  m === null ? '' : words.slice(m.index + m[0].length).replace(/^[\s.,:—–-]+/, '').replace(/\.$/, '').trim()
);

// The divisions a running head gives
export const headReads = (head: string): Read[] => {
  const words = text(head).toUpperCase();
  return [
    ...read('treatise', /\bTRACT(?:ATUS)?\.?\s+([IVXLCHN1]{1,9})\b/.exec(words)),
    ...read('question', /\bQU(?:Æ|AE|E|\.E)?S[TL]?(?:IO)?\.?\s+([IVXLCHN1]{1,9}|\d{1,3})\b/.exec(words)),
    ...read('article', /\bART(?:IC)?\.?,?\s+([IVXLCHN1]{1,9}|\d{1,3})\b/.exec(words)),
    ...read('disputation', /\bDISP?\.?\s+([IVXLCHN1]{1,9}|\d{1,3})\b/.exec(words)),
    ...read('dubium', /\bDUB[.:]?\s+([IVXLCHN1]{1,9}\b|\d{1,3}\b|UNIC\w*)/.exec(words)),
    ...read('chapter', /\bCAP\.?\s+([IVXLCHN1]{1,9}|\d{1,3})\b/.exec(words)),
  ];
};

// The divisions a heading begins, with the title after it
export const headingReads = (heading: string): Read[] => {
  const words = text(heading).toUpperCase();
  const at    = (type: Division, pattern: RegExp) => {
    const m = pattern.exec(words);
    return read(type, m, after(words, m));
  };
  return [
    ...at('treatise', new RegExp(String.raw`^(?:CONTINUATIO\s+)?TRACTATUS\s+${ NUM }\.?`)),
    ...at('question', new RegExp(String.raw`^QU(?:Æ|AE|E)?STIO\s+${ NUM }\.?`)),
    ...at('article', new RegExp(String.raw`^ARTICULUS\s+${ NUM }\.?`)),
    ...at('disputation', new RegExp(String.raw`^DISPUTATIO\s+${ NUM }\.?`)),
    ...at('dubium', new RegExp(String.raw`^DUBIUM\s+${ NUM }\.?`)),
    ...at('chapter', new RegExp(String.raw`^CAPUT\s+${ NUM }\.?`)),
  ];
};

// What setting a division sets back: a new treatise begins every division
// in it again; a question (St. Thomas's text) ends the disputation before;
// a disputation begins its dubia or chapters, and the articles end
const RESETS: Partial<Record<Division, Division[]>> = {
  treatise:    ['question', 'article', 'disputation', 'dubium', 'chapter'],
  question:    ['article', 'disputation', 'dubium', 'chapter'],
  disputation: ['article', 'dubium', 'chapter'],
  dubium:      ['chapter'],
  chapter:     ['dubium'],
};

const set = (place: Place, r: Read): Place => {
  if (place[r.type] === r.value) {
    return place;
  }
  else {
    const cleared = Object.fromEntries(Object.entries(place).filter(([type]) => (
      !(RESETS[r.type] ?? []).includes(type as Division)
    ))) as Place;
    return { ...cleared, [r.type]: r.value };
  }
};

// how many pages on a head's or heading's value must be confirmed (by a
// head saying the same), when it isn't the last one or the next after it
const CONFIRM_WITHIN = 3;

// The divisions whose headings are taken only when they follow on or are
// confirmed (St. Thomas's questions and articles are taken as read)
const CHECKED: Division[] = ['treatise', 'disputation', 'dubium', 'chapter'];

const follows = (place: Place, r: Read): boolean => {
  const now = place[r.type];
  return now === undefined || r.value === now || r.value === now + 1;
};

// A paragraph's number: "257. Replicabis"
const PARAGRAPH = /^(\d{1,4})\.\s+\S/;

// how far on from the last a paragraph number may be (OCR misses some)
const PARAGRAPH_NEAR = 8;

// A page's place rows (see the top), with its paragraph numbers
const rowsOf = (place: Place, numbers: number[]): CitationPart[][] => {
  const parts    = (...types: Division[]) => (
    types.every((t) => place[t] !== undefined)
      ? [types.map((type) => ({ type, value: place[type]! }))]
      : []
  );
  const numbered = (rows: CitationPart[][]) => rows.flatMap((row) => (
    numbers.map((n) => [...row, { type: 'position', value: n }])
  ));
  const full     = place.dubium !== undefined
    ? parts('treatise', 'disputation', 'dubium')
    : parts('treatise', 'disputation', 'chapter');
  const short    = parts('treatise', 'disputation');
  const inText   = place.disputation === undefined ? parts('treatise', 'question') : [];

  return [...full, ...short, ...inText, ...numbered(full), ...numbered(short)];
};

// The divisions named by their headings' titles, and the parts naming each
const NAMED: Partial<Record<Division, Division[]>> = {
  treatise:    ['treatise'],
  disputation: ['treatise', 'disputation'],
  dubium:      ['treatise', 'disputation', 'dubium'],
  chapter:     ['treatise', 'disputation', 'chapter'],
};

// The headings after a treatise's that aren't its title ("IN QUÆST. XII
// PRIMÆ PARTIS", "A QUÆSTIONE LXXI ...", "(PARS ALTERA.)", "PROCEMIUM.")
const NOT_TITLE = /^\(?\s*(?:(?:in|a|super|usque)\s+qu|complectens|pars\b|pro(?:c|o|œ|oe|æ)+mium|pr(?:æ|ae)lo|tam\s+ut|angelici)/i;

// A title in capitals made like the others ("DE INCARNATIONE" -> "De
// incarnatione"); one in small letters kept
const titleCase = (title: string): string => (
  title === title.toUpperCase() && /[A-Z]/.test(title)
    ? title.charAt(0) + title.slice(1).toLowerCase()
    : title
);

const ROMANS = [
  '', 'I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX', 'X', 'XI', 'XII', 'XIII', 'XIV', 'XV', 'XVI',
  'XVII', 'XVIII', 'XIX', 'XX',
];

// A tome's pages read (build_pages's: printed numbers and blocks in reading
// order), and the treatise its text begins in
export type TomePages = { tome: number, treatise: number, pages: Page[] };

export type SalmanticensesPlace = { pageNumber: number, parts: CitationPart[], edition: string | null };

// The book's pages (numbered on from 1, labelled with the tome: "XIII,
// 245"), their places (rows of parts, the Palmé page's of its edition) and
// the divisions' names (from their headings), and the heads not taken
// (read wrong, or jumping without the next heads saying the same)
export const salmanticensesPages = (tomes: TomePages[]): {
  pages: Page[], places: SalmanticensesPlace[], names: PartName[], doubtful: string[],
} => {
  const pages: Page[]                 = [];
  const places: SalmanticensesPlace[] = [];
  const names                         = new Map<string, PartName>();
  const doubtful: string[]            = [];
  // the last paragraph number read in each disputation
  const lastNumber = new Map<string, number>();
  let place: Place = {};
  // the division the last heading began, when it had no title after its
  // number
  let untitled: Division | null = null;
  // the divisions of the place a heading began (the others the heads gave)
  const byHeading = new Set<Division>();
  const setBy     = (now: Place, r: Read, heading: boolean): Place => {
    const next = set(now, r);
    (RESETS[r.type] ?? []).forEach((t) => byHeading.delete(t));
    if (heading) {
      byHeading.add(r.type);
    }
    else if (now[r.type] !== r.value) {
      byHeading.delete(r.type);
    }
    return next;
  };

  for (const tome of tomes) {
    if (place.treatise !== tome.treatise) {
      place = { treatise: tome.treatise };
      byHeading.clear();
    }
    const heads = tome.pages.map((p) => p.blocks
      .filter((b) => b.label === 'PageHeader')
      .flatMap((b) => headReads(b.html)));

    tome.pages.forEach((page, i) => {
      const pageNumber = pages.length + 1;
      const label      = /^\d+$/.test(page.printedPageNumber)
        ? `${ ROMANS[tome.tome] }, ${ page.printedPageNumber }`
        : `${ ROMANS[tome.tome] }, [${ i + 1 }]`;
      const headings   = page.blocks.filter((b) => b.label === 'SectionHeader').map((b) => headingReads(b.html));
      // the lowest value each division a heading on the page begins has
      const begins = new Map<Division, number>();
      for (const r of headings.flat()) {
        begins.set(r.type, Math.min(begins.get(r.type) ?? Infinity, r.value));
      }

      // the heads' divisions the headings don't give, or that come before
      // theirs (where the page begins), those that follow on or that the
      // next heads confirm; a question head without a disputation is St.
      // Thomas's text
      const confirmed = (r: Read, from: number) => heads.slice(from, i + 1 + CONFIRM_WITHIN).some((next) => (
        next.some((n) => n.type === r.type && n.value === r.value)
      ));
      // (a head's dubium or chapter is of its disputation: left out with it
      // where a heading on the page begins that)
      const before   = (h: Read) => h.value < (begins.get(h.type) ?? Infinity);
      const headDisp = heads[i]!.find((h) => h.type === 'disputation');
      const taken    = heads[i]!.filter((h) => before(h) && !(
        (h.type === 'dubium' || h.type === 'chapter') && headDisp !== undefined && !before(headDisp)
      ));
      for (const r of taken) {
        if (r.type === 'question' && taken.some((t) => t.type === 'disputation')) {
          // (a disputation's head naming its question too)
        }
        else if (CHECKED.includes(r.type) && r.value < (place[r.type] ?? 0) && byHeading.has(r.type)) {
          // (a treatise's disputations, and their dubia, go only on: a head
          // going back from where a heading began is misprinted or misread;
          // from where heads alone put it, the heads after may set it right)
          doubtful.push(`${ label }: ${ r.type } ${ r.value } after ${ place[r.type] }`);
        }
        else if (place[r.type] === undefined || place[r.type] === r.value || confirmed(r, i + 1)) {
          // (a head changing it only when the next heads say the same: one
          // misread a number on is otherwise taken, and the right ones after
          // it aren't)
          place = setBy(place, r, false);
        }
        else {
          doubtful.push(`${ label }: ${ r.type } ${ r.value } after ${ place[r.type] }`);
        }
      }

      // the places on the page, each with its paragraphs' numbers
      const onPage: { place: Place, numbers: number[] }[] = [{ place, numbers: [] }];
      const name                                          = (type: Division, title: string) => {
        const types = NAMED[type] ?? [];
        const parts = types.map((t) => ({ type: t, value: place[t] }));
        if (types.length > 0 && parts.every((p) => p.value !== undefined) && title.length > 0) {
          const named = parts as CitationPart[];
          if (!names.has(JSON.stringify(named))) {
            names.set(JSON.stringify(named), { parts: named, name: title });
          }
        }
      };
      for (const block of page.blocks) {
        const begun = block.label === 'SectionHeader' ? headingReads(block.html) : [];
        if (begun.length > 0) {
          for (const r of begun) {
            if (!CHECKED.includes(r.type) || follows(place, r) || confirmed(r, i)) {
              place = setBy(place, r, true);
            }
            else {
              doubtful.push(`${ label }: heading ${ r.type } ${ r.value } after ${ place[r.type] }`);
            }
          }
          const last = begun.at(-1)!;
          name(last.type, titleCase(last.title));
          untitled = last.title.length === 0 && NAMED[last.type] !== undefined ? last.type : null;
          onPage.push({ place, numbers: [] });
        }
        else if (block.label === 'SectionHeader' && /^§/.test(text(block.html))) {
          // a section of a dubium: what follows isn't the dubium's title
          untitled = null;
        }
        else if (block.label === 'SectionHeader' && untitled !== null && NOT_TITLE.test(text(block.html))) {
          // the question of St. Thomas's a treatise is on, its part, or its
          // proem: not its title
        }
        else if (block.label === 'SectionHeader' && untitled !== null) {
          // the heading after one without a title is its title
          name(untitled, titleCase(text(block.html).replace(/\.$/, '')));
          untitled = null;
        }
        else if (block.label === 'Text') {
          untitled  = null;
          const key = JSON.stringify([place.treatise, place.disputation]);
          const m   = place.disputation === undefined ? null : PARAGRAPH.exec(text(block.html));
          const n   = m === null ? null : Number(m[1]);
          const was = lastNumber.get(key) ?? 0;
          if (n !== null && n > was && n <= was + PARAGRAPH_NEAR) {
            onPage.at(-1)!.numbers.push(n);
            lastNumber.set(key, n);
          }
        }
      }

      pages.push({ ...page, pageNumber, printedPageNumber: label });
      const rows = new Map<string, CitationPart[]>();
      for (const { place: p, numbers } of onPage) {
        for (const parts of rowsOf(p, numbers)) {
          rows.set(JSON.stringify(parts), parts);
        }
      }
      places.push(...[...rows.values()].map((parts) => ({ pageNumber, parts, edition: null })));
      if (/^\d+$/.test(page.printedPageNumber)) {
        places.push({
          pageNumber,
          parts:   [{ type: 'volume', value: tome.tome }, { type: 'page', value: Number(page.printedPageNumber) }],
          edition: PALME,
        });
      }
    });
  }

  return { pages, places, names: [...names.values()], doubtful };
};
