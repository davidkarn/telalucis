// Linking citations of St. Robert Bellarmine to his works in the Naples
// edition (see core/bellarmine_works.ts): by its volume and page, when the
// citation says it's that edition's ("Opera Omnia [Neapoli, 1856], II,
// 75"), pointed at the work on that page; or by the work its title names and
// the book and chapter ("De Iustificatione, V, 7", "De Missa l. 2, c. 27").
// Many cite a book of a Controversy by its own title: "De Missa" its fifth
// and sixth books (of De Eucharistia; numbered on from them or from one),
// "De Laicis" the third of De membris Ecclesiae, "De Confirmatione" the
// second of De Baptismo; a work in a single book ("LIBER UNICUS") is cited by
// chapter, its book's numeral before it or not ("De Matrimonio, I, 23").
// Pure functions; core/citation_relinking.ts links them.
import { workAt, type QuaracchiWork } from './quaracchi_works.ts';
import type { CitationPart } from './summa_thml.ts';

// Bellarmine ("Bellarmine", "Card. Bellarmin", "S. Robertus Bellarminus",
// "Bellarm.", and OCR's "Bellarmtnus")
export const BELLARMINE_AUTHOR = /\bbellarm/i;

// A volume and page of the Naples edition, when the citation names it
// ("Opera Omnia [Neapoli, 1856], II, 75", "Ed. of Naples, 1858), IV, pp.
// 132-133"); not Vivès's (Paris, 1870-1874), whose volumes are others
export const naplesPlace = (text: string): { volume: number, page: number } | undefined => {
  // (after the edition's name: not the book and chapter before it)
  const named  = text.search(/opera\s+omnia|neapol|naples|napoli/i);
  const m      = /neapol|naples|napoli/i.test(text) && !/paris|viv[eè]s/i.test(text)
    ? text.slice(named).match(/\b([IVX]{1,3}|[1-6])\s*,\s*(?:pp?\.\s*)?(\d{1,4})\b/i)
    : null;
  const volume = m === null ? 0 : /^\d$/.test(m[1]!) ? Number(m[1]) : ['I', 'II', 'III', 'IV', 'V', 'VI']
    .indexOf(m[1]!.toUpperCase()) + 1;
  return m === null || volume < 1 ? undefined : { volume, page: Number(m[2]) };
};

// A work's title as cited: the work (after "bellarmine-"), and, for a book
// of it cited by its own title, that book; De Missa's books numbered on
// from De Eucharistia's fourth or from one (shift: added to those from one)
type Title = { pattern: RegExp, work: string, book?: number, shift?: number };

// (particular before general: "De Missa" before "De Eucharistia", "De
// Sacramento Ordinis" before "De Sacramentis")
const TITLES: Title[] = [
  { pattern: /\bmiss/, work: 'de-eucharistia', shift: 4 },
  { pattern: /euch/, work: 'de-eucharistia' },
  { pattern: /\bord(?:in|\b|\.)/, work: 'de-ordine' },
  { pattern: /matrim/, work: 'de-matrimonio' },
  { pattern: /extr\w*\.?\s*unct/, work: 'de-extrema-unctione' },
  { pattern: /confirm/, work: 'de-baptismo-et-confirmatione', book: 2 },
  { pattern: /bapt/, work: 'de-baptismo-et-confirmatione', book: 1 },
  { pattern: /effectu\s+sacr/, work: 'de-sacramentis-in-genere', book: 2 },
  { pattern: /sacram/, work: 'de-sacramentis-in-genere' },
  { pattern: /p(?:oe|œ|e)nit/, work: 'de-poenitentia' },
  { pattern: /prim\w*\.?\s*hom/, work: 'de-gratia-primi-hominis' },
  { pattern: /amiss/, work: 'de-amissione-gratiae' },
  { pattern: /grat\w*\.?\s*(?:et\s*)?(?:de\s+)?lib/, work: 'de-gratia-et-libero-arbitrio' },
  { pattern: /[ij]ustif/, work: 'de-justificatione' },
  { pattern: /orat(?:ione|\.)/, work: 'de-bonis-operibus', book: 1 },
  { pattern: /[ij]e[ij]un/, work: 'de-bonis-operibus', book: 2 },
  { pattern: /eleemos/, work: 'de-bonis-operibus', book: 3 },
  { pattern: /bonis\s+oper/, work: 'de-bonis-operibus' },
  { pattern: /purg/, work: 'de-purgatorio' },
  { pattern: /beatitud|beatif|beat\.|canon\w*\.?\s*sanct/, work: 'de-ecclesia-triumphante', book: 1 },
  { pattern: /reliq|imag/, work: 'de-ecclesia-triumphante', book: 2 },
  { pattern: /cultu\s+sanct/, work: 'de-ecclesia-triumphante', book: 3 },
  { pattern: /eccl\w*\.?\s*triumph/, work: 'de-ecclesia-triumphante' },
  { pattern: /cleric/, work: 'de-membris-ecclesiae', book: 1 },
  { pattern: /monach/, work: 'de-membris-ecclesiae', book: 2 },
  { pattern: /laic/, work: 'de-membris-ecclesiae', book: 3 },
  { pattern: /membris\s+eccl/, work: 'de-membris-ecclesiae' },
  { pattern: /notis\s+eccl/, work: 'de-conciliis-et-ecclesia', book: 4 },
  { pattern: /eccl\w*\.?\s*milit/, work: 'de-conciliis-et-ecclesia', book: 3 },
  { pattern: /concilior\w*\.?\s*auct/, work: 'de-conciliis-et-ecclesia', book: 2 },
  { pattern: /\bconc(?:il|\.)/, work: 'de-conciliis-et-ecclesia' },
  { pattern: /pontif/, work: 'de-summo-pontifice' },
  { pattern: /\bde\s+christo\b|incarnat|christi\s+anima|christo\s+mediat/, work: 'de-christo' },
  { pattern: /verb\w*\.?\s*dei/, work: 'de-verbo-dei' },
  { pattern: /felicit/, work: 'de-aeterna-felicitate' },
  { pattern: /gemitu/, work: 'de-gemitu-columbae' },
  { pattern: /septem\s+verb/, work: 'de-septem-verbis' },
  { pattern: /bene\s+mor/, work: 'de-arte-bene-moriendi' },
  { pattern: /offic\w*\.?\s*princ/, work: 'de-officio-principis' },
];

export type BellarmineCitation = { author: string, title: string, location: string, raw: string };

// His sermons and commentary on the Psalms, not among the works ("Concio
// XLIII, De Nativitate Beatae Mariae Virginis", "conc. 40", "In Psalmos")
const OTHERS = /^\s*conc(?:io|iones)?\b|\bconcio\b|psalm|\bps\./i;

// The title a citation names, from its title, else its place or raw text
// ("Controversiae", "tom. 4, De gratia primi homin. l. un.")
const titleOf = (c: BellarmineCitation): Title | undefined => (
  OTHERS.test(c.title)
    ? undefined
    : [c.title, c.location, c.raw]
      .map((text) => TITLES.find((t) => t.pattern.test(text.toLowerCase())))
      .find((t) => t !== undefined)
);

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50 };

const numberOf = (numeral: string): number => (
  /^\d+$/.test(numeral)
    ? Number(numeral)
    : [...numeral.toLowerCase()].reduce((sum, l, i, all) => {
        const v = ROMAN[l]!;
        return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
);

// A place's numerals, labelled ("lib.", "Bk.", "c.", "ch.") or not
const NUMERALS = /\b(?:(lib|liber|l|bk|b|capp|caput|cap|cc|chap|ch|c)\.?\s*)?(\d+|[ivxl]+)\b/gi;

// The book and chapter a place reads, as labelled, else the numerals not
// labelled in order ("V, 7", "lib. iv., cap 20", "c. 2", "1, i, c. 4": book
// 1, chapter 4)
export const bookAndChapter = (location: string): { book?: number, chapter?: number } => {
  const matches   = [...location.matchAll(NUMERALS)];
  const labelled  = (kind: 'book' | 'chapter') => matches
    .find((m) => m[1] !== undefined && (/^(?:lib|liber|l|bk|b)$/i.test(m[1]) ? 'book' : 'chapter') === kind);
  const unlabelled = matches.filter((m) => m[1] === undefined).map((m) => numberOf(m[2]!));
  const book       = labelled('book') === undefined ? unlabelled.shift() : numberOf(labelled('book')![2]!);
  const chapter    = labelled('chapter') === undefined ? unlabelled[0] : numberOf(labelled('chapter')![2]!);
  return { ...(book === undefined ? {} : { book }), ...(chapter === undefined ? {} : { chapter }) };
};

// A citation's book and chapter in a work by books, its book given by the
// title it's cited by (its chapter the last numeral: "De Laicis, ch. 5",
// "De Imag. II, 22") or shifted ("De Missa l. 2" its sixth); or its chapter,
// in a work by chapters (after its book's numeral: "I, 23")
const placeOf = (
  title: Title, levels: QuaracchiWork['places'], c: BellarmineCitation,
): CitationPart[] => {
  // (not the volume and page of an edition: "(Opera Omnia, II, 75)",
  // "Vol. IV, cols. 501-2", "opp. tom. iv. p. 709"; nor "l. un.", its
  // single book; OCR's "1." for "l." before the book: "1. 2, c. 27")
  const location = (c.location.trim().length > 0 ? c.location : c.raw)
    .replace(/\(.*$/, '')
    .replace(/\b(?:opp?|vol|cols?|ed|edit)\.?\s.*$|\bopera\b.*$/i, '')
    .replace(/\btom\.\s*(?:[ivx]+|\d+)\.?/gi, '')
    .replace(/\bpp?\.\s*\d.*$/i, '')
    .replace(/\bl\.\s*un\w*\.?/i, '')
    .replace(/^\s*1\.\s+(?=\d|[ivx]+\b)/i, 'l. ');
  const { book, chapter } = bookAndChapter(location);

  if (levels.kind !== 'divisions') {
    return [];
  }
  else if (levels.levels.length === 1) {
    // a single book's chapter, after its book's numeral or not
    const only = chapter ?? book;
    return only === undefined ? [] : [{ type: 'chapter', value: only }];
  }
  else if (title.book !== undefined) {
    const only = chapter ?? book;
    return only === undefined
      ? [{ type: 'book', value: title.book }]
      : [{ type: 'book', value: title.book }, { type: 'chapter', value: only }];
  }
  else if (book === undefined) {
    return [];
  }
  else {
    const shifted = title.shift !== undefined && book <= 2 ? book + title.shift : book;
    return [{ type: 'book', value: shifted }, ...(chapter === undefined ? [] : [{ type: 'chapter', value: chapter }])];
  }
};

// The work a citation of Bellarmine names by its title, of these works,
// whether it gives a place in it or not ("Controversiarum de membris
// ecclesiae", "De gratia primi hominis c. 30": past its last chapter)
export const bellarmineWorkNamed = (c: BellarmineCitation, works: QuaracchiWork[]): string | undefined => {
  const title = BELLARMINE_AUTHOR.test(c.author) ? titleOf(c) : undefined;
  return title === undefined ? undefined : works.find((w) => w.id === `bellarmine-${ title.work }`)?.id;
};

// The work and places a citation of Bellarmine cites, of these works (those
// held); undefined when it's not his, or names none of them nor a page of
// the Naples edition. pagesOf: a work's pages' places, the place cut to as
// much of it as they have.
export const bellarminePlace = (
  c: BellarmineCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const naples = BELLARMINE_AUTHOR.test(c.author) ? naplesPlace(`${ c.location } ${ c.raw }`) : undefined;
  const atPage = naples === undefined ? undefined : workAt(works, naples.volume, naples.page);
  const title  = BELLARMINE_AUTHOR.test(c.author) ? titleOf(c) : undefined;
  const work   = title === undefined ? undefined : works.find((w) => w.id === `bellarmine-${ title.work }`);
  const place  = title === undefined || work === undefined ? [] : placeOf(title, work.places, c);
  const rows   = work === undefined ? [] : pagesOf(work.id);
  const onPage = (n: number) => rows.some((row) => (
    place.slice(0, n).every((p, i) => row.parts[i]?.type === p.type && row.parts[i]?.value === p.value)
  ));
  const n      = [2, 1].find((k) => k <= place.length && onPage(k)) ?? 0;

  if (atPage !== undefined && naples !== undefined) {
    return { bookId: atPage.id, places: [[{ type: 'page', value: naples.page }]] };
  }
  else if (work !== undefined && n > 0) {
    return { bookId: work.id, places: [place.slice(0, n)] };
  }
  else {
    return undefined;
  }
};
