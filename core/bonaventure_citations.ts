// Linking citations of St. Bonaventure to his works in the Quaracchi edition
// (see core/quaracchi_works.ts), which are cited by its volume and page more
// often than any other way: "I Sent. 37. 1. 2. 1. ad 4 (I. 643b)", "Brevil.
// 5. 1 (V. 253a)", "In Hexaemeron, coll. I, n. 17, Op. Om. V, 332". A
// citation giving a volume and page is pointed at the work on that page,
// whatever its title, and at that page. One of the Commentary on the
// Sentences without them ("I Sent., d. 3, p. 1, a. un., q. 2", "II Sent. 23.
// 2. 3") is pointed at its book's place: its numbers labelled (d., p., a.,
// q., dub.), or else in order, as distinction, part, article and question or
// distinction, article and question, whichever is on a page of it. Pure
// functions; core/citation_relinking.ts links them.
import type { CitationPart } from './summa_thml.ts';
import { workAt, type QuaracchiWork } from './quaracchi_works.ts';

// Bonaventure ("St. Bonaventure", "S. Bonaventura", "Bonav."), as the
// extraction or the collection names him; not others named Bonaventure
export const BONAVENTURE_AUTHOR = (
  /^(?:st\.?\s+|s\.\s+|saint\s+|san\s+)?bonav(?:entur(?:e|a|ae))?\.?(?:,\s*saint\b.*)?(?:\s+of\s+bagnoregio)?$/i
);

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10 };

// "IV" -> 4 (I, V and X only: the volumes are 1 to 10)
const romanValue = (numeral: string): number => (
  [...numeral.toLowerCase()].reduce((sum, l, i, all) => {
    const v = ROMAN[l]!;
    return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
  }, 0)
);

// A volume and page of the edition in a citation: in brackets ("(I. 643b)",
// "(II. 544b—545a)"), with a column ("I: 301 b"), or after "Op. Om.",
// "Opera Omnia", "Quaracchi" or "t." ("Op. Om., V, 199"); the first given
export const quaracchiPlace = (text: string): { volume: number, page: number } | undefined => {
  const patterns = [
    /\(\s*([IVX]{1,4})\s*[.,:]\s*(\d{1,4})\s*[ab]?\s*(?:[—–-]|\)|,|;)/,
    /\b([IVX]{1,4})\s*[.,:]\s*(\d{1,4})\s*[abAB]\b/,
    /(?:op(?:era)?\.?\s*om(?:nia)?\.?|quaracchi|\bt\.|\btom\.)[^\d]{0,40}?\b([IVX]{1,4}|\d{1,2})\s*[.,:]+\s*(?:p\.\s*)?(\d{1,4})\b/i,
  ];
  const found    = patterns.map((p) => text.match(p)).find((m) => m !== null);

  if (found === undefined || found === null) {
    return undefined;
  }
  else {
    const volume = /^\d+$/.test(found[1]!) ? Number(found[1]) : romanValue(found[1]!);
    return volume >= 1 && volume <= 10 ? { volume, page: Number(found[2]) } : undefined;
  }
};

// The book of the Sentences a citation names: "I Sent.", "In II Sententiarum",
// "Sent. III", "Lib. IV" (in its title or raw text)
export const sentencesBook = (title: string, raw: string): number | undefined => {
  const named = `${ title } ${ raw }`;
  const m     = named.match(/\b(?:in\s+)?(IV|I{1,3}|[1-4])\.?\s*(?:lib(?:rum)?\.?\s*)?sent/i)
    ?? named.match(/\bsent\w*\.?,?\s*(?:lib\.?\s*)?(IV|I{1,3}|[1-4])\b/i)
    ?? (/\bsent/i.test(named) ? named.match(/\blib\.?\s*(IV|I{1,3}|[1-4])\b/i) : null);

  if (m === null) {
    return undefined;
  }
  else {
    return /^\d$/.test(m[1]!) ? Number(m[1]) : romanValue(m[1]!);
  }
};

// A number as written in a place: "3", "iii", "un." (unicus) -> 1
const numberOf = (s: string): number | undefined => {
  if (/^\d+$/.test(s)) {
    return Number(s);
  }
  else if (/^u(?:n|$)/i.test(s)) {
    return 1;
  }
  else if (/^[ivx]+$/i.test(s)) {
    return romanValue(s);
  }
  else {
    return undefined;
  }
};

// Labels whose numbers aren't divisions: paragraphs, objections, arguments,
// columns, notes
const IGNORED = /^(?:n|nn|ad|arg|fund|obi|obj|col|not|schol|c|concl|resp)$/i;

const ORDER = ['distinction', 'part', 'article', 'question', 'quaestiuncula', 'dubium'];

const LABELS: [RegExp, string][] = [
  [/^d(?:ist)?$/i, 'distinction'],
  [/^p(?:ars|art)?$/i, 'part'],
  [/^a(?:rt)?$/i, 'article'],
  [/^q(?:u|uaest)?$/i, 'question'],
  [/^dub$/i, 'dubium'],
  // Albert's ("quaestiunc. 1", "qc. 2", "qla. 1": see core/albert_citations.ts)
  [/^(?:qc|qla|quaestiunc\w*|quaestiune?|quaestinne?)$/i, 'quaestiuncula'],
];

// Its places on a page of the book of the Commentary (rows: its pages'
// places, see core/quaracchi_sentences.ts): labelled, or in order (see the
// top); [] when none is on a page
export const sentencesPlace = (
  book: number, location: string, rows: { parts: CitationPart[] }[],
): CitationPart[][] => {
  // up to the volume and page, or the reply to an objection ("ad 4")
  const place                    = location.replace(/\(.*$|\bad\s+\d.*$/i, '');
  const tokens                   = [...place.matchAll(/([a-z]+)\.?\s*(\d+|\b[ivx]+\b|un\w*|u\b)|(\d+|\b[ivx]+\b)/gi)];
  const labelled: CitationPart[] = [];
  const numbers: number[]        = [];
  for (const t of tokens) {
    const label = t[1];
    const value = numberOf(t[2] ?? t[3] ?? '');
    const type  = label === undefined ? undefined : LABELS.find(([p]) => p.test(label))?.[1];

    if (label !== undefined && type === undefined && /^[ivx]+$/i.test(label)) {
      // a Roman numeral before a number ("37. i. 2"): both numbers
      numbers.push(romanValue(label), ...(value === undefined ? [] : [value]));
    }
    else if (value === undefined || label !== undefined && IGNORED.test(label)) {
      // not a division: a paragraph, an objection, a column
    }
    else if (type !== undefined) {
      labelled.push({ type, value });
    }
    else {
      numbers.push(value);
    }
  }
  // labelled parts in the order of the divisions, with the article a
  // question is in when it's left out (the only one: "a. un.")
  const ordered  = ORDER.flatMap((type) => labelled.filter((p) => p.type === type).slice(0, 1));
  const complete = ordered.some((p) => p.type === 'question') && !ordered.some((p) => p.type === 'article')
    ? ORDER.flatMap((type) => (type === 'article' ? [{ type, value: 1 }] : ordered.filter((p) => p.type === type)))
    : ordered;
  const readings = labelled.length > 0
    ? [complete]
    : [
        ['distinction', 'part', 'article', 'question'], ['distinction', 'article', 'question'],
      ].map((types) => numbers.slice(0, types.length).map((value, i) => ({ type: types[i]!, value })));

  // the reading with the most parts on a page (a page's place beginning with
  // them), as far as it is on one
  const onPage = (parts: CitationPart[]) => rows.some((row) => parts.every((p, i) => (
    row.parts[i + 1]?.type === p.type && row.parts[i + 1]?.value === p.value
  )));
  const placed = readings
    .map((parts) => {
      let n = parts.length;
      while (n > 0 && !onPage(parts.slice(0, n))) {
        n--;
      }
      return parts.slice(0, n);
    })
    .filter((parts) => parts.length > 0)
    .sort((a, b) => b.length - a.length);

  return placed.length === 0 ? [] : [[{ type: 'book', value: book }, ...placed[0]!]];
};

export type BonaventureCitation = { author: string, title: string, location: string, raw: string };

// The work and places a citation of Bonaventure cites, of these works (those
// held); undefined when it's not his, or names none of them. pagesOf: a
// work's pages' places.
export const bonaventurePlace = (
  c: BonaventureCitation, works: QuaracchiWork[],
  pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const text   = `${ c.location } ${ c.raw }`;
  const quoted = BONAVENTURE_AUTHOR.test(c.author.trim()) ? quaracchiPlace(text) : undefined;
  const atPage = quoted === undefined ? undefined : workAt(works, quoted.volume, quoted.page);
  const book   = BONAVENTURE_AUTHOR.test(c.author.trim()) ? sentencesBook(c.title, c.raw) : undefined;
  const work   = book === undefined ? undefined : works.find((w) => (
    w.places.kind === 'sentences' && w.places.book === book
  ));

  if (atPage !== undefined && quoted !== undefined) {
    return { bookId: atPage.id, places: [[{ type: 'page', value: quoted.page }]] };
  }
  else if (work !== undefined && book !== undefined && quoted === undefined) {
    const after  = c.raw.replace(/^.*?\bsent\w*\.?/i, '');
    const places = sentencesPlace(book, c.location.trim().length > 0 ? c.location : after, pagesOf(work.id));
    return places.length === 0 ? undefined : { bookId: work.id, places };
  }
  else {
    return undefined;
  }
};
