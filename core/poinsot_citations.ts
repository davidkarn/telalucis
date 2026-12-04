// Linking citations of John of St. Thomas to his works as held (see
// core/poinsot_works.ts), in Vivès's edition, by the places their pages are
// given (see core/poinsot_pages.ts). The Cursus Theologicus is cited by the
// part of the Summa, question, disputation, article and paragraph ("in I, q.
// 19, disp. 5, a. 6, n. 67", "I-II, d. 5, a. 5", "Joannes a S. Thoma 1. 2. q.
// 18. disp. II. art. 2", "De Sacro Trinitatis Mysterio, Disp. XII, a. 4"),
// or by Vivès's tome and page ("ed. Vivès, T. VII, disp. 21, a. 1, p. 744b",
// "ed. Vivès, I-II, d. 5, a. 5; 5, 513"); the Cursus Philosophicus by part,
// question and article ("Logica, II, q. 27, a. 1", "Phil. Nat. P. IV, q. 6,
// a. 4"), or the Summulae by book and chapter. Reiser's and Solesmes's pages
// aren't Vivès's: a citation of them is placed by its structure only. Pure
// functions; core/citation_relinking.ts links them.
import type { CitationPart } from './summa_thml.ts';

// John of St. Thomas ("John of St. Thomas", "Joannes a S. Thoma", "Joanne a
// S. Thom.", "Poinsot", "Jean de Saint-Thomas")
export const POINSOT_AUTHOR = /john\s+of\s+s(?:ain)?t\.?\s+th(?:omas|o[ms]\b)|jo?ann\w*\s+a\s+s(?:anct)?\w*\.?\s+thom|ioann\w*\s+a\s+s\w*\.?\s+thom|poinsot|jean\s+de\s+saint[- ]thomas/i;

type Cited = { author: string, title: string, location: string, raw: string };

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const value = (n: string): number | undefined => {
  const w = n.toLowerCase().replace(/\.$/, '');
  if (/^\d+$/.test(w)) {
    return Number(w);
  }
  else if (/^[ivxlc]+$/.test(w)) {
    return [...w].reduce((sum, ch, k, all) => {
      const v = ROMAN[ch]!;
      return sum + (v < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -v : v);
    }, 0);
  }
  else {
    return undefined;
  }
};

const N = String.raw`([ivxlc]{1,9}|\d{1,3})`;

// The treatises of the Cursus Theologicus cited by their titles, and the
// part of the Summa they're on
const TREATISES: { pattern: RegExp, part: number }[] = [
  { pattern: /de\s+(?:sacro\s+)?trinita|de\s+angelis|de\s+deo|de\s+scientia\s+dei|de\s+visione|de\s+opere\s+sex/i, part: 1 },
  { pattern: /de\s+(?:ultimo\s+fine|beatitudine|actibus\s+humanis|passionibus|habitibus|virtutibus|donis|gratia|justificatione)/i, part: 2 },
  { pattern: /de\s+(?:fide|spe|caritate|charitate|religione|homicidio|auct\w*\s+sum\w*\s+pont)/i, part: 3 },
  { pattern: /de\s+(?:incarnatione|sacramentis|eucharistia|poenitentia|pœnitentia)/i, part: 4 },
];

// The work cited (its book's id, when held): the Cursus Theologicus, the Ars
// Logica or the Naturalis Philosophia; undefined for another's citation, or
// one whose work can't be told
export const poinsotWork = (c: Cited, held: Set<string>): string | undefined => {
  const text = `${ c.title } ${ c.raw }`;
  const work = /phil\w*\.?\s*nat|naturalis\s+phil|\bphys/i.test(text)
    ? 'poinsot-naturalis-philosophia'
    : /\blog(?:ic|ica|\.)|\bars\s+log|summul/i.test(text)
      ? 'poinsot-ars-logica'
      : /curs\w*\.?\s*theol|\btheol\w*\b|\bdisp\b|disp\.|\bi\s*-\s*ii|\bii\s*-\s*ii|\bia\b|in\s+[1-3i]+[am]?\b/i.test(text)
        || TREATISES.some((t) => t.pattern.test(text))
        ? 'poinsot-cursus-theologicus'
        : undefined;

  return POINSOT_AUTHOR.test(`${ c.author } ${ c.raw }`) && work !== undefined && held.has(work) ? work : undefined;
};

// The part of the Summa a citation of the Cursus Theologicus names: "I-II",
// "ii-ii", "1. 2.", "in 1m 2ae", "Ia", "III", "Prima Pars", or a treatise
const summaPart = (all: string): number | undefined => {
  // (before its question or disputation: not "a. 1, 16")
  const cut  = all.search(/\b(?:q|qu|quaest|quæst|d|disp)\b\.?\s*[ivxlc\d]/i);
  const text = cut < 0 ? all : all.slice(0, cut);
  const m = /\b(?:in\s+)?(i|1)\s*[-–.]\s*(ii|2)(?:ae|æ|m)?\b|\b(ii|2)\s*[-–.]\s*(ii|2)(?:ae|æ)?\b|\bin\s+1m\s+2ae\b/i.exec(text);
  const treatise = TREATISES.find((t) => t.pattern.test(all))?.part;
  if (treatise !== undefined) {
    return treatise;
  }
  else if (m !== null) {
    return m[3] !== undefined ? 3 : 2;
  }
  else if (/\b(?:in\s+)?(?:iii|3)(?:a|am)?\b(?:\s*,|\s+p\b|\s+pars|\s+partem)|tertia(?:m)?\s+part/i.test(text)) {
    return 4;
  }
  else if (/\b(?:in\s+)?(?:i|1)(?:a|am)?\b(?:\s*,|\s+p\b|\s*\.?\s*p\.|\s+pars|\s+partem)|\bia\b|prima(?:e|m)?\s+part/i.test(text)) {
    return 1;
  }
  else {
    return undefined;
  }
};

const find = (pattern: RegExp, text: string): number | undefined => {
  const m = pattern.exec(text);
  return m === null ? undefined : value(m[1]!);
};

// The Cursus Theologicus's tomes in Vivès's edition, and the part of the
// Summa each is on
const TOME_PARTS = [0, 1, 1, 1, 1, 2, 2, 3, 4, 4];

// The places a citation of his work cites (see the top), as groups of parts
// in the order its pages' places are; [] for none read. A citation that
// doesn't say which part ("Cursus Theologicus, q. 62, d. 17, a. 4",
// "Logica, q. 27, a. 1") is given a group for each part, of which the one
// on a page of the work is taken (see core/citation_relinking.ts: none when
// more than one is).
export const poinsotPlaces = (c: Cited, workId: string): CitationPart[][] => {
  const clean    = (t: string) => t.replace(/\(\s*reiser[^)]*\)|reiser\s*,?\s*[ivx]+\s*,?\s*(?:p\.\s*)?\d+\w*/gi, ' ');
  // (the raw text first: a location may begin with its question)
  const text     = clean(`${ c.raw } ${ c.location }`);
  const question = find(new RegExp(String.raw`\b(?:q|qu|quaest|quæst|question)\w*\.?\s*${ N }\b`, 'i'), text);
  const article  = find(new RegExp(String.raw`\b(?:a|ar|art|article|articulus)\.?\s*${ N }\b`, 'i'), text);
  const number   = find(new RegExp(String.raw`\b(?:n|no|nn|num)\.?\s*${ N }\b`, 'i'), text);
  const tome     = find(/\b(?:t|tom|tome|vol)\.?\s*([ivx]{1,4}|\d)\b/i, text);
  const tomePage = /\bvi?v[eè]s\b/i.test(text)
    ? /\b(?:t|tom|vol|tome)\.?\s*([ivx]{1,4}|\d)\b[^;]*?\bp+\.?\s*(\d{1,4})|(?:;|vi?v[eè]s\s*,)\s*(\d)\s*,\s*(\d{1,4})\b/i.exec(text)
    : null;
  const vives    = tomePage === null
    ? []
    : [[{ type: 'volume', value: value(tomePage[1] ?? tomePage[3]!)! }, { type: 'page', value: Number(tomePage[2] ?? tomePage[4]) }]];
  const anyPart  = (part: number | undefined, parts: number[]) => (part === undefined ? parts : [part]);

  if (workId === 'poinsot-cursus-theologicus') {
    const part        = summaPart(clean(c.raw)) ?? summaPart(text)
      ?? (tome !== undefined && /\b(?:t|tom|tome|vol)\b/i.test(text) ? TOME_PARTS[tome] : undefined);
    const disputation = find(new RegExp(String.raw`\b(?:d|disp|disput\w*)\.?\s*${ N }\b`, 'i'), text);
    const where       = disputation === undefined || article === undefined
      ? []
      : anyPart(part, [1, 2, 3, 4]).map((p) => [
        { type: 'part', value: p },
        ...(question === undefined ? [] : [{ type: 'question', value: question }]),
        { type: 'disputation', value: disputation },
        { type: 'article', value: article },
        ...(number === undefined ? [] : [{ type: 'position', value: number }]),
      ]);
    const inQuestion = where.length === 0 && part !== undefined && question !== undefined
      ? [[{ type: 'part', value: part }, { type: 'question', value: question }]]
      : [];
    return [...where, ...inQuestion, ...vives];
  }
  else {
    // (OCR's "11" for II)
    const part    = find(/\b(?:p|pt|pars|part|log(?:ica)?|nat)\.?\s*,?\s*(?:p\.\s*)?([ivx]{1,3}|[1-4])\b/i, text.replace(/\b111\b/g, 'III').replace(/\b11\b/g, 'II'))
      ?? find(/\b([ivx]{1,3}|[1-4])\s*,?\s*p(?:ars|art|t)?\.?\s*,?\s*[qo]\b/i, text);
    const book    = find(new RegExp(String.raw`\b(?:lib|liber|bk|book)\.?\s*${ N }\b`, 'i'), text);
    const chapter = find(new RegExp(String.raw`\b(?:c|cap|ch|chap|caput)\.?\s*${ N }\b`, 'i'), text);
    const parts   = workId === 'poinsot-ars-logica' ? [1, 2] : [1, 2, 3, 4];
    return [
      ...(question === undefined ? [] : anyPart(part, parts).map((p) => [
        { type: 'part', value: p }, { type: 'question', value: question },
        ...(article === undefined ? [] : [{ type: 'article', value: article }]),
      ])),
      ...(book !== undefined && chapter !== undefined
        ? [[{ type: 'part', value: 1 }, { type: 'book', value: book }, { type: 'chapter', value: chapter }]]
        : []),
      ...vives,
    ];
  }
};
