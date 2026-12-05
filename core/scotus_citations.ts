// Linking citations of John Duns Scotus to his works in the Vivès edition
// (see core/scotus_works.ts): by its volume and page ("Vivès IX, 88", "Op.
// Ox., I, d. 3, q. 3, n. 24; IX, 148b", "t. 23, p. 436", "(XXIII, 25 ff.)"),
// pointed at the work on that page, whatever its title; or by its place: the
// Opus Oxoniense's and the Reportata's by book, distinction and question
// ("Op. Ox. II, d. 25, q. un, n. 2", "Scotus in II, dist. xxvii", "I Op. Ox.,
// 3, 1, 5": book, distinction, question, paragraph; "Ox., Prol., qu. I"),
// pointed at the volume with that distinction, at its place as far as a
// page has it (its paragraph left out: the pages aren't divided by
// paragraph); the Quodlibeta by question ("Quodl. q. 13"), and the
// Quaestiones on the Metaphysics by book and question ("Met. VI, 1, n. 8").
// Not John Scotus Eriugena ("Scot Erigène"). Pure functions;
// core/citation_relinking.ts links them.
import { workAt, type QuaracchiWork } from './quaracchi_works.ts';
import type { CitationPart } from './summa_thml.ts';

// Scotus ("Duns Scotus", "Scotus", "Scot.", "Joannes Duns Scotus"), as the
// extraction names him; not Eriugena, nor Michael Scot
export const SCOTUS_AUTHOR = /(?:^|[^a-z])(?:duns|scot(?:us|i|o|um)?)\.?(?:[^a-z]|$)/i;
const NOT_SCOTUS           = /eri[uv]?g[eèé]n|michael|scotland|scottish|walter scott|prescott/i;

export const isScotus = (author: string): boolean => SCOTUS_AUTHOR.test(author) && !NOT_SCOTUS.test(author);

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const numberOf = (numeral: string): number => (
  /^\d+$/.test(numeral)
    ? Number(numeral)
    : [...numeral.toLowerCase()].reduce((sum, l, i, all) => {
        const v = ROMAN[l] ?? 0;
        return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
);

// The edition's volumes
const VOLUMES = 26;

// A volume and page of the Vivès edition: after "Vivès" or "Wadding" ("ed.
// Vivès t. 2, pp. 5", "Wadding-Vivès, VII, p. 111", "Vives IX, 88"), as a
// tome and page ("t. 23, p. 436"), or a volume's Roman numeral and page after
// the place ("...; IX, 148b", "(XXIII, 25 ff.)", "XXII: 43 a")
export const vivesPlace = (text: string): { volume: number, page: number } | undefined => {
  const named = text.match(/(?:viv[eè]s|wadding)[^;\d]{0,25}?(?:t\.\s*)?([IVXL]{1,6}|\d{1,2})\s*[,:.]?\s*(?:pp?\.\s*)?(\d{1,4})/i)
    ?? text.match(/\bt\.\s*([IVXL]{1,6}|\d{1,2})\s*,?\s*pp?\.\s*(\d{1,4})/);
  // (a bare Roman numeral after a separator: ";" or "(", or ". " before a
  // page of two figures or more, not a book and chapter "Met. VI, 1")
  const bare  = named === null
    ? text.match(/(?:[;(]|\.\s)\s*([IVXL]{1,6})\s*[,:]\s*(\d{2,4})\s*[ab]?\b/)
    : null;
  const m      = named ?? bare;
  const volume = m === null ? 0 : numberOf(m[1]!);
  return m === null || volume < 1 || volume > VOLUMES ? undefined : { volume, page: Number(m[2]) };
};

// What a citation of Scotus cites, by its title (and where it has none, its
// text): the Reportata, the Quodlibeta, the Quaestiones on the Metaphysics,
// or (by default, a place by distinction) the Opus Oxoniense
type Work = 'oxoniense' | 'reportata' | 'quodlibeta' | 'metaphysics' | 'other';

export const scotusWork = (title: string, text: string): Work => {
  const named = `${ title } ${ text }`;
  if (/rep(?:ort)?\w*\.?\s*(?:par|$|\W)|reportat/i.test(named)) {
    return 'reportata';
  }
  else if (/quodl/i.test(named)) {
    return 'quodlibeta';
  }
  else if (/meta(?:ph|f)/i.test(named) && !/\bsent/i.test(named)) {
    return 'metaphysics';
  }
  else if (/ox(?:on)?\b|ox\.|oxoni|ordinat|\bord\.|\bsent|commentar|\bdist\.?|\bd\.\s*\d/i.test(named)) {
    return 'oxoniense';
  }
  else {
    return 'other';
  }
};

// The labelled numbers of a place ("II, d. 25, q. un, n. 2"; "I Op. Ox., 3,
// 1, 5"; "in II, dist. xxvii"; "Prol., qu. I"), the volume and page after
// its ";" left out: the book (the first numeral unlabelled, up to `books`:
// the Sentences' four, the Metaphysics' twelve),
// prologue, distinction, question ("un", "u.", "unica": 1) and paragraph,
// numbers unlabelled after the book taken in that order
export type ScotusPlace = {
  book?: number, prologue?: boolean, distinction?: number, question?: number, paragraph?: number,
};

export const scotusPlaceOf = (text: string, books: number = 4): ScotusPlace => {
  const place: ScotusPlace = {};
  const own                = text.split(/;|\(\s*[IVXL]+\s*[,:]/)[0]!;
  if (/\bprol/i.test(own)) {
    place.prologue = true;
  }
  const tokens = own.matchAll(
    /(?:\b(d|dist\w*|distinct\w*|q|qq|qu|qu(?:ae|æ)st\w*|quest\w*|n|nn|num\w*|nos?|art|a|lib|liber|in)\.?\s*)?\b(\d{1,3}|[ivxl]{1,7}|un(?:ica|ic)?\.?|u\.)(?![a-z])/gi,
  );
  const order: (keyof ScotusPlace)[] = ['distinction', 'question', 'paragraph'];

  for (const t of tokens) {
    const label = (t[1] ?? '').toLowerCase();
    const raw   = t[2]!.replace(/\.$/, '');
    const value = /^u/i.test(raw) ? 1 : numberOf(raw);
    const type: keyof ScotusPlace | undefined = /^(?:d|dist|distinct)/.test(label) ? 'distinction'
      : /^(?:q|qq|qu|quaest|quæst|quest)/.test(label) ? 'question'
        : /^(?:n|nn|num|no|nos)$/.test(label) || /^num/.test(label) ? 'paragraph'
          : /^(?:art|a)$/.test(label) ? undefined
            : undefined;

    if (label === 'a' || label === 'art') {
      continue;
    }
    else if (type !== undefined) {
      if (place[type] === undefined) {
        place[type] = value as never;
      }
    }
    else if (place.book === undefined && place.distinction === undefined && !place.prologue && value >= 1
      && value <= books && /^(?:[ivx]+|\d{1,2})$/i.test(raw)) {
      place.book = value;
    }
    else {
      // unlabelled after the book: distinction, question, paragraph in turn
      const next = order.find((k) => place[k] === undefined && !(k === 'distinction' && place.prologue));
      if (next !== undefined) {
        place[next] = value as never;
      }
    }
  }
  return place;
};

export type ScotusCitation = { author: string, title: string, location: string, raw: string };

type Found = { bookId: string, places: CitationPart[][] };

const onPage = (rows: { parts: CitationPart[] }[], place: CitationPart[], n: number): boolean => rows.some((row) => (
  place.slice(0, n).every((p, i) => row.parts[i]?.type === p.type && row.parts[i]?.value === p.value)
));

// Of these works, the one whose pages have the place's first `atLeast` parts;
// the place as far as a page has it
const placed = (
  works: QuaracchiWork[], place: CitationPart[], atLeast: number,
  pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): Found | undefined => {
  const found = works.find((w) => onPage(pagesOf(w.id), place, atLeast));
  if (found === undefined) {
    return undefined;
  }
  else {
    const rows = pagesOf(found.id);
    let n      = place.length;
    while (n > atLeast && !onPage(rows, place, n)) {
      n--;
    }
    return { bookId: found.id, places: [place.slice(0, n)] };
  }
};

// The work and places a citation of Scotus cites, of these works (those
// held); undefined when it's not his, or no work held has its page or place.
// pagesOf: a work's pages' places
export const scotusPlace = (
  c: ScotusCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): Found | undefined => {
  if (!isScotus(c.author) && !(c.author.trim().length === 0 && /\b(?:op\.?\s*ox|oxon|reportata|rep\.\s*par)/i.test(c.title))) {
    return undefined;
  }

  const text   = c.location.trim().length > 0 ? `${ c.location } ${ c.raw }` : c.raw;
  const vives  = vivesPlace(text);
  const atPage = vives === undefined ? undefined : workAt(works, vives.volume, vives.page);
  const kind   = scotusWork(c.title, c.location.trim().length > 0 ? c.location : c.raw);
  const own    = c.location.trim().length > 0
    ? c.location
    : c.raw.replace(/^.*?(?:ox\w*|rep\w*|sent\w*|ord\w*|met\w*|quodl\w*)\.?,?/i, '');
  const place  = scotusPlaceOf(own, kind === 'metaphysics' ? 12 : 4);

  if (atPage !== undefined && vives !== undefined) {
    return { bookId: atPage.id, places: [[{ type: 'page', value: vives.page }]] };
  }
  else if ((kind === 'oxoniense' || kind === 'reportata') && (place.distinction !== undefined || place.prologue)) {
    const prefix = kind === 'oxoniense' ? 'scotus-opus-oxoniense-' : 'scotus-reportata-parisiensia-';
    const book   = place.book ?? 1;
    const where  = place.prologue && place.distinction === undefined
      ? [{ type: 'prologue', value: 1 }]
      : [{ type: 'distinction', value: place.distinction! }];
    const parts: CitationPart[] = [
      { type: 'book', value: book }, ...where,
      ...(place.question === undefined ? [] : [{ type: 'question', value: place.question }]),
    ];
    return placed(works.filter((w) => w.id.startsWith(prefix)), parts, 2, pagesOf);
  }
  else if (kind === 'quodlibeta' && place.question !== undefined) {
    return placed(works.filter((w) => w.id.startsWith('scotus-quodlibeta-')), [{ type: 'question', value: place.question }], 1, pagesOf);
  }
  else if (kind === 'metaphysics' && place.book !== undefined) {
    // (its book unlabelled first, a numeral past IV too: "Met. VI, 1")
    const parts: CitationPart[] = [
      { type: 'book', value: place.book },
      ...(place.question ?? place.distinction) === undefined ? [] : [{ type: 'question', value: (place.question ?? place.distinction)! }],
    ];
    return placed(works.filter((w) => w.id === 'scotus-quaestiones-in-metaphysicam'), parts, 1, pagesOf);
  }
  else {
    return undefined;
  }
};
