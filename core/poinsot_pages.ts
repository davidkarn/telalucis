// The places on the pages of John of St. Thomas's works in Vivès's edition
// (see core/poinsot_works.ts), read from their running heads and headings:
// the Cursus Theologicus's left-hand heads give the question of the Summa
// commented ("QUÆSTIO XXVII. DE PROCESSIONE DIVINARUM, ETC."), its right-hand
// heads Poinsot's disputation and article ("DISPUTATIO XII. ARTICULUS II."),
// and its headings where each begins ("DISPUTATIO XII.", "ARTICULUS III."),
// each article's paragraphs numbered in Roman numerals ("XVI. Correspondent
// istis..."); the Cursus Philosophicus's heads give the part, question and
// article ("LOG. II P. Q. XXIII. DE NOTITIIS, ETC. ART. I", "PHIL. NAT. III
// P. Q. X."), or the Summulae's book and chapter ("LOG. I P. SUM. LIB. II.
// ... CAP. X"). A page is placed at each place it holds: where it begins
// (the place the page before ends at, or its heads', those that a heading
// on the page doesn't give), and where each heading on it begins another.
//
// Each place is a row at each level of detail citations give: the Cursus
// Theologicus's [part 1, question 19, disputation 5, article 6] (the part of
// the Summa: I = 1, I-II = 2, II-II = 3, III = 4), and without the question
// ([part 1, disputation 5, article 6]: "I-II, d. 5, a. 5"; the disputations
// of the Prima Pars are numbered again from I in Poinsot's second tome, so
// the question tells them apart), each with each paragraph number on the
// page ([..., position 67]), and [part 1, question 19]; with the page as
// Vivès numbers it in its tome ([volume 3, page 245], of the edition
// "Vivès"). A head that a misreading makes jump (XXVII read XXVn) is taken
// only when the next head says the same. Pure functions.
import type { PartName } from './book_part_names.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page } from '../types.ts';
import { VIVES, type PoinsotScheme } from './poinsot_works.ts';

export type Division = 'part' | 'question' | 'disputation' | 'article' | 'book' | 'chapter';

// A place: the divisions it's in
export type Place = Partial<Record<Division, number>>;

// A division read from a head or heading: its type, value, and the title
// after it ("DE PROCESSIONE DIVINARUM")
type Read = { type: Division, value: number, title: string };

const ROMAN: Record<string, number> = { I: 1, V: 5, X: 10, L: 50, C: 100 };

const ORDINALS: Record<string, number> = {
  PRIMUS: 1, PRIMA: 1, PRIMUM: 1, SECUNDUS: 2, SECUNDA: 2, TERTIUS: 3, TERTIA: 3, QUARTUS: 4, QUARTA: 4,
  QUINTUS: 5, QUINTA: 5, SEXTUS: 6, SEXTA: 6, SEPTIMUS: 7, SEPTIMA: 7, OCTAVUS: 8, OCTAVA: 8, NONUS: 9,
  NONA: 9, DECIMUS: 10, DECIMA: 10, UNICUS: 1, UNICA: 1,
};

// A Roman numeral's value, as OCR reads it ("XXVn" for XXVII, "H" for II,
// "1V" for IV); an ordinal word's; an Arabic number's; null for none
export const numeral = (word: string): number | null => {
  const w = word.toUpperCase().replace(/[.,:;]+$/, '');
  const r = w.replace(/N/g, 'II').replace(/H/g, 'II').replace(/1/g, 'I').replace(/U/g, 'II');
  if (ORDINALS[w] !== undefined) {
    return ORDINALS[w]!;
  }
  else if (/^\d{1,3}$/.test(w)) {
    return Number(w);
  }
  else if (/^[IVXLC]{1,9}$/.test(r)) {
    return [...r].reduce((n, ch, k, all) => {
      const v = ROMAN[ch]!;
      return n + (v < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -v : v);
    }, 0);
  }
  else {
    return null;
  }
};

const text = (html: string): string => html
  .replace(/<[^>]+>/g, ' ').replace(/&amp;/g, '&').replace(/\s+/g, ' ').trim();

const NUM = String.raw`([IVXLCHN1]{1,9}|\d{1,3}|PRIM\w*|SECUND\w*|TERTI\w*|QUART\w*|QUINT\w*|SEXT\w*|SEPTIM\w*|OCTAV\w*|NON\w*|DECIM\w*|UNIC\w*)`;

const read = (type: Division, m: RegExpExecArray | null, title = ''): Read[] => {
  const value = m === null ? null : numeral(m[1]!);
  return value === null || value < 1 ? [] : [{ type, value, title }];
};

// The title after a heading's number: "QUÆSTIO XII. DE COGNITIONE DEI" ->
// "DE COGNITIONE DEI"
const after = (words: string, m: RegExpExecArray | null): string => (
  m === null ? '' : words.slice(m.index + m[0].length).replace(/^[\s.,:—–-]+/, '').replace(/,?\s*ETC\.?$/i, '').trim()
);

// The divisions a running head gives
export const headReads = (head: string, scheme: PoinsotScheme): Read[] => {
  const words = text(head).toUpperCase();
  if (scheme === 'theology') {
    return [
      ...read('question', /QU(?:Æ|AE)?ST(?:IO(?:NE)?)?\.?\s+([IVXLCHN1]{1,9})\b/.exec(words)),
      ...read('disputation', new RegExp(String.raw`DISP(?:UTATIO)?\.?\s+${ NUM }`).exec(words)),
      ...read('article', new RegExp(String.raw`ART(?:ICULUS)?\.?\s+${ NUM }`).exec(words)),
    ];
  }
  else {
    return [
      ...read('part', /(?:LOG|PH(?:I|Y)?L\.?\s*NAT)\.?\s*([IVXH1]{1,4})\.?\s*P\b/.exec(words)),
      ...read('question', /\bQ(?:U(?:Æ|AE|E)?ST(?:IO)?)?\.?\s+([IVXLCHN1]{1,9})\b/.exec(words)),
      ...read('article', /\bART\.?\s+([IVXLCHN1]{1,9})\b/.exec(words)),
      ...read('book', /\bLIB\.?\s+([IVXLCHN1]{1,9})\b/.exec(words)),
      ...read('chapter', /\bCAP\.?\s+([IVXLCHN1]{1,9})\b/.exec(words)),
    ];
  }
};

// The divisions a heading begins, with the title after it
export const headingReads = (heading: string, scheme: PoinsotScheme): Read[] => {
  const words = text(heading).toUpperCase();
  const at    = (type: Division, pattern: RegExp) => {
    const m = pattern.exec(words);
    return read(type, m, after(words, m));
  };
  return scheme === 'theology'
    ? [
      ...at('question', /^QU(?:Æ|AE)?STIO\s+([IVXLCHN1]{1,9})\b\.?/),
      ...at('disputation', new RegExp(String.raw`^DISPUTATIO\s+${ NUM }\.?`)),
      ...at('article', new RegExp(String.raw`^ARTICULUS\s+${ NUM }\.?`)),
    ]
    : [
      ...at('question', /^QU(?:Æ|AE)?STIO\s+([IVXLCHN1]{1,9})\b\.?/),
      ...at('article', new RegExp(String.raw`^ARTICULUS\s+${ NUM }\.?`)),
      ...at('chapter', new RegExp(String.raw`^CAPUT\s+${ NUM }\.?`)),
      ...at('book', new RegExp(String.raw`^LIBER\s+${ NUM }\.?`)),
    ];
};

// What setting a division sets back: a new part begins every division in
// it again, a new disputation or question (in the Cursus Philosophicus) its
// articles, a new book its chapters; and in the Cursus Philosophicus a
// question ends the Summulae's books, and a book the questions
const RESETS: Record<PoinsotScheme, Partial<Record<Division, Division[]>>> = {
  theology:   { disputation: ['article'] },
  philosophy: {
    part:     ['question', 'article', 'book', 'chapter'],
    question: ['article', 'book', 'chapter'],
    book:     ['chapter', 'question', 'article'],
  },
};

const set = (place: Place, r: Read, scheme: PoinsotScheme): Place => {
  if (place[r.type] === r.value) {
    return place;
  }
  else {
    const cleared = Object.fromEntries(Object.entries(place).filter(([type]) => (
      !(RESETS[scheme][r.type] ?? []).includes(type as Division)
    ))) as Place;
    return { ...cleared, [r.type]: r.value };
  }
};

// how many pages on a head's value must be confirmed, when it isn't the last
// one or the next after it
const CONFIRM_WITHIN = 3;

// A paragraph's Roman number: "XVI. Correspondent istis locis"
const PARAGRAPH = /^([IVXLC]{1,9})\.\s+\S/;

// how far on from the last a paragraph number may be
const PARAGRAPH_NEAR = 3;

const placeKey = (p: Place) => JSON.stringify([p.part, p.question, p.disputation, p.article, p.book, p.chapter]);

// A page's place rows (see the top), with its paragraph numbers
const rowsOf = (place: Place, numbers: number[], scheme: PoinsotScheme): CitationPart[][] => {
  const parts = (...types: Division[]) => (
    types.every((t) => place[t] !== undefined)
      ? [types.map((type) => ({ type, value: place[type]! }))]
      : []
  );
  const numbered = (rows: CitationPart[][]) => rows.flatMap((row) => numbers.map((n) => [...row, { type: 'position', value: n }]));

  if (scheme === 'theology') {
    const full  = parts('part', 'question', 'disputation', 'article');
    const short = parts('part', 'disputation', 'article');
    return [...full, ...short, ...parts('part', 'question'), ...numbered(full), ...numbered(short)];
  }
  else {
    return [
      ...parts('part', 'question', 'article'), ...parts('part', 'question'),
      ...parts('part', 'book', 'chapter'), ...parts('part', 'book'),
    ];
  }
};

// A tome's pages read (build_pages's: printed numbers and blocks in reading
// order), the place before them, and how the book is divided
export type TomePages = { tome: number, pages: Page[], part?: number };

// The book's pages (numbered on from 1, labelled with the tome: "VII, 744"),
// their places (rows of parts, the Vivès page's of its edition) and the
// divisions' names (from their headings), and the heads not taken (read
// wrong, or jumping without the next head saying the same)
export const poinsotPages = (tomes: TomePages[], scheme: PoinsotScheme): {
  pages: Page[], places: { pageNumber: number, parts: CitationPart[], edition: string | null }[],
  names: PartName[], doubtful: string[],
} => {
  const pages: Page[]                                                                  = [];
  const places: { pageNumber: number, parts: CitationPart[], edition: string | null }[] = [];
  const names                                                                          = new Map<string, PartName>();
  const doubtful: string[]                                                             = [];
  // the last paragraph number read in each place
  const lastNumber                                                                     = new Map<string, number>();
  let place: Place = {};
  // whether the last heading read had no title after its number
  let untitled = false;

  for (const tome of tomes) {
    place = tome.part === undefined ? place : { part: tome.part };
    const heads = tome.pages.map((p) => p.blocks
      .filter((b) => b.label === 'PageHeader')
      .flatMap((b) => headReads(b.html, scheme)));

    tome.pages.forEach((page, i) => {
      const pageNumber = pages.length + 1;
      const label      = /^\d+$/.test(page.printedPageNumber)
        ? `${ ROMANS[tome.tome] }, ${ page.printedPageNumber }`
        : `${ ROMANS[tome.tome] }, [${ i + 1 }]`;
      const headings   = page.blocks.filter((b) => b.label === 'SectionHeader').map((b) => headingReads(b.html, scheme));
      // the lowest value each division a heading on the page begins has
      const begins     = new Map<Division, number>();
      for (const r of headings.flat()) {
        begins.set(r.type, Math.min(begins.get(r.type) ?? Infinity, r.value));
      }

      // the heads' divisions the headings don't give, or that come before
      // theirs (where the page begins), those that follow on or that the
      // next heads confirm
      const taken = heads[i]!.filter((h) => (
        !(scheme === 'theology' && h.type === 'part') && h.value < (begins.get(h.type) ?? Infinity)
      ));
      for (const r of taken) {
        const now       = place[r.type];
        const follows   = now === undefined || r.value === now || r.value === now + 1;
        const confirmed = heads.slice(i + 1, i + 1 + CONFIRM_WITHIN).some((next) => (
          next.some((n) => n.type === r.type && (n.value === r.value || n.value === r.value + 1))
        ));
        if (follows || confirmed) {
          place = set(place, r, scheme);
        }
        else {
          doubtful.push(`${ label }: ${ r.type } ${ r.value } after ${ now }`);
        }
      }

      // the places on the page, each with its paragraphs' numbers
      const onPage: { place: Place, numbers: number[] }[] = [{ place, numbers: [] }];
      for (const block of page.blocks) {
        const begun = block.label === 'SectionHeader' ? headingReads(block.html, scheme) : [];
        const name  = (title: string) => {
          const parts = rowsOf(place, [], scheme)[0];
          if (parts !== undefined && !names.has(JSON.stringify(parts))) {
            names.set(JSON.stringify(parts), { parts, name: title });
          }
        };
        if (begun.length > 0) {
          for (const r of begun) {
            place = set(place, r, scheme);
            if (r.title.length > 0) {
              name(r.title);
            }
          }
          untitled = begun.at(-1)!.title.length === 0;
          onPage.push({ place, numbers: [] });
        }
        else if (block.label === 'SectionHeader' && untitled) {
          // the heading after one without a title is its title
          name(text(block.html).replace(/\.$/, ''));
          untitled = false;
        }
        else if (block.label === 'Text' && scheme === 'theology') {
          untitled = false;
          const current = onPage.at(-1)!;
          const m       = PARAGRAPH.exec(text(block.html));
          const value   = m === null ? null : numeral(m[1]!);
          const last    = lastNumber.get(placeKey(place)) ?? 0;
          if (value !== null && value > last && value <= last + PARAGRAPH_NEAR) {
            current.numbers.push(value);
            lastNumber.set(placeKey(place), value);
          }
        }
      }

      pages.push({ ...page, pageNumber, printedPageNumber: label });
      const rows = new Map<string, CitationPart[]>();
      for (const { place: p, numbers } of onPage) {
        for (const parts of rowsOf(p, numbers, scheme)) {
          rows.set(JSON.stringify(parts), parts);
        }
      }
      places.push(...[...rows.values()].map((parts) => ({ pageNumber, parts, edition: null })));
      if (/^\d+$/.test(page.printedPageNumber)) {
        places.push({
          pageNumber,
          parts:   [{ type: 'volume', value: tome.tome }, { type: 'page', value: Number(page.printedPageNumber) }],
          edition: VIVES,
        });
      }
    });
  }

  return { pages, places, names: [...names.values()].filter((n) => n.parts.length <= 4), doubtful };
};

const ROMANS = ['', 'I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX', 'X'];
