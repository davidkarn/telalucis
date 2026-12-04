// Linking citations of St. Alphonsus Liguori to his works as held (see
// core/liguori_works.ts), stored by section, each placed by its paragraph
// numbers (see core/liguori_sections.ts). The Theologia Moralis is cited by
// book and number, whichever edition: "S. Alph. Theol. Mor. l. 6, n. 432",
// "St. Alphonsus, Theol. Mor. 3, n. 484", "Lig. lib. III, n. 120" (the
// extraction gives the book as a volume or a book, the number as a position);
// the Praxis Confessarii and the others by number ("Praxis Conf. n. 12").
// A citation naming another of his works (Homo Apostolicus, the Glories of
// Mary...) isn't his Theologia Moralis. Pure functions;
// core/citation_relinking.ts links them.
import type { CitationPart } from './summa_thml.ts';

// St. Alphonsus ("S. Alphonsus", "S. Alph.", "Liguori", "Ligorio", "Lig.")
// (not another Alphonsus: "Alphonse Vonderahe")
export const LIGUORI_AUTHOR = /\bligu?ori|\blig\.|\bligorio|\b(?:s|st|saint|sanct\w*)\.?\s+alph/i;

type Cited = { author: string, title: string, location: string, raw: string };

// The works' titles as cited (after "liguori-"), the Theologia Moralis's
// last: an untitled citation, by book and number, is of it
const TITLES: { pattern: RegExp, work: string }[] = [
  { pattern: /\bprax/i, work: 'praxis-confessarii' },
  { pattern: /\bexam\w*\.?\s*ord/i, work: 'examen-ordinandorum' },
  { pattern: /\bprivileg/i, work: 'de-privilegiis' },
  { pattern: /\bprohib\w*\s*(?:et\s+abol\w*\s*)?libr/i, work: 'dissertatio-de-prohibitione-librorum' },
  { pattern: /\btheol(?:ogia)?\.?\s*mor|\bth\.\s*m\b|\bmoral/i, work: 'theologia-moralis' },
];

const ROMAN: Record<string, number> = { i: 1, ii: 2, iii: 3, iv: 4, v: 5, vi: 6, vii: 7 };

const bookValue = (b: string): number | undefined => (
  /^\d$/.test(b) ? Number(b) : ROMAN[b.toLowerCase()]
);

// The Theologia Moralis's treatises, as cited by their titles ("de
// Poenitentia, n. 459"), and the books they're in
const TREATISES: { pattern: RegExp, book: number }[] = [
  { pattern: /\bde\s+conscientia|\bde\s+legibus/i, book: 1 },
  { pattern: /\bde\s+(?:fide|spe|caritate|charitate)\b/i, book: 2 },
  { pattern: /\bde\s+(?:praeceptis\s+decalogi|juramento|voto|restitutione|justitia|contractibus|septimo\s+praecepto)/i, book: 3 },
  { pattern: /\bde\s+(?:statu\s+(?:religioso|clericorum)|horis\s+canonicis|beneficiis)/i, book: 4 },
  { pattern: /\bde\s+(?:peccatis|actibus\s+humanis)/i, book: 5 },
  { pattern: /\bde\s+(?:sacramentis|baptismo|confirmatione|eucharistia|missa|p(?:o|oe|œ|ae|æ)n\w{0,2}tentia|extrema\s+unctione|ordine|matrimonio|sponsalibus)/i, book: 6 },
  { pattern: /\bde\s+(?:censuris|excommunicatione|suspensione|interdicto|irregularitate)/i, book: 7 },
];

// A book and number as cited ("lib. VI, n. 490", "Vol. VI, No. 325", "IV,
// n. 18", "Lib. vi, 514"), by its treatise's title when it names one
const bookAndNumber = (text: string): { book?: number, number?: number } => {
  const number = /\b(?:n(?:um)?|no)\.?\s*(\d{1,4})\b/i.exec(text)
    ?? /\b(?:l(?:ib)?\.?|book|vol\.?)\s*[IVX]{1,3}\s*,\s*(\d{1,4})\b/i.exec(text);
  const book   = /\b(?:l(?:ib)?\.?|book|vol(?:ume)?\.?)\s*([IVX]{1,3}|\d)\b/i.exec(text)
    ?? /(?:mor\w*\.?|^)\s*,?\s*([IVX]{1,3}|[1-7])\s*,\s*n(?:um)?\.?\s*\d/i.exec(text);
  const value  = book === null ? TREATISES.find((t) => t.pattern.test(text))?.book : bookValue(book[1]!);
  return {
    ...(value === undefined ? {} : { book: value }),
    ...(number === null ? {} : { number: Number(number[1]) }),
  };
};

// The work a citation of St. Alphonsus cites (its book's id), when held:
// by its title (a treatise of the Theologia Moralis's by its own), the
// Theologia Moralis when it has none but a book and number; undefined for
// another work of his, or another's citation
export const liguoriWork = (c: Cited, held: Set<string>): string | undefined => {
  const text     = `${ c.title } ${ c.raw }`;
  const titled   = TITLES.find((t) => t.pattern.test(text))?.work
    ?? (TREATISES.some((t) => t.pattern.test(c.title)) ? 'theologia-moralis' : undefined);
  const untitled = c.title.trim().length === 0 || /^(?:s\.|st\.|saint)?\s*alph/i.test(c.title.trim());
  const cited    = bookAndNumber(`${ c.location } ${ c.raw }`);
  const work     = titled ?? (untitled && cited.number !== undefined ? 'theologia-moralis' : undefined);
  const id       = work === undefined ? undefined : `liguori-${ work }`;

  return LIGUORI_AUTHOR.test(`${ c.author } ${ c.raw }`) && id !== undefined && held.has(id) ? id : undefined;
};

// The places a citation of his work cites: the Theologia Moralis's by book
// and number ([book 6, position 432]), or by book alone; the others' by
// number. [] for none read.
export const liguoriPlaces = (c: Cited, workId: string): CitationPart[][] => {
  const { book, number } = bookAndNumber(c.location.trim().length > 0 ? `${ c.location } ${ c.raw }` : c.raw);

  if (workId !== 'liguori-theologia-moralis') {
    return number === undefined ? [] : [[{ type: 'position', value: number }]];
  }
  else if (book !== undefined && number !== undefined) {
    return [[{ type: 'book', value: book }, { type: 'position', value: number }]];
  }
  else if (book !== undefined) {
    return [[{ type: 'book', value: book }]];
  }
  else {
    return [];
  }
};
