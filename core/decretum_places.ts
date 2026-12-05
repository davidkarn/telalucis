// The places on the pages of Gratian's Decretum as the Patrologia Latina
// prints it (PL 187, imported as a work of the collection: see
// core/patrologia_works.ts), read from its running heads and headings, as
// it's cited: its first part by distinction ("DECRETI PARS PRIMA. DIST. V.":
// [part 1, distinction 5]); its second by cause and question ("DECRETI PARS
// SECUNDA. CAUSA XI. QUÆST. I.": [part 2, cause 11, question 1]), the
// treatise on penance in it (cause 33, question 3) by distinction ("DE
// POENIT. DIST. I.": [part 2, cause 33, question 3, distinction 1]); its
// third, De consecratione, by distinction ("DECRETI PARS TERTIA. DE CONSECR.
// DIST. IV.": [part 3, distinction 4]); and each with the canons begun on
// the page, by their headings ("C. XXVI. Inter clericos..."): [..., chapter
// 26]. A head misread so that it jumps ("CAUſA H." for II) is taken only
// when the next heads say the same. Pure functions.
import type { CitationPart } from './summa_thml.ts';
import { numeral } from './poinsot_pages.ts';

export type DecretumPlace = {
  part?: number, distinction?: number, cause?: number, question?: number, penance?: boolean,
};

// A block of a page: its label and text
type Block = { label: string, html: string };

const text = (html: string): string => html
  .replace(/<[^>]+>/g, ' ').replace(/&amp;/g, '&').replace(/ſ/g, 's').replace(/\s+/g, ' ').trim().toUpperCase();

const NUM = String.raw`([IVXLCHN1]{1,9}|\d{1,3})`;

// A Roman numeral written as Roman numerals are ("LVI"; not OCR's "LVL")
const ROMAN = /^C{0,3}(?:XC|XL|L?X{0,3})(?:IX|IV|V?I{0,3})$/;

const valueOf = (pattern: RegExp, words: string): number | undefined => {
  const m       = pattern.exec(words);
  const written = m === null ? '' : m[1]!.replace(/N/g, 'II').replace(/H/g, 'II').replace(/1/g, 'I');
  const v       = m === null || (!/^\d+$/.test(written) && !ROMAN.test(written)) ? null : numeral(m[1]!);
  return v === null || v < 1 ? undefined : v;
};

// What a running head says: the part (PRIMA, SECUNDA, TERTIA, as OCR reads
// them: "SIGUNDA", "TENTIA"), the treatise on penance, and the distinction,
// cause and question
export const headPlace = (head: string): DecretumPlace => {
  const words   = text(head);
  const part    = /PARS\W+PRI/.test(words) ? 1 : /PARS\W+S[EÉI]\w*D/.test(words) ? 2 : /PARS\W+T[EÉ]\w*T/.test(words) ? 3 : undefined;
  const penance = /\bDE\W+P(?:OE|Œ|Æ|E)N/.test(words);
  const place: DecretumPlace = {
    ...(part === undefined ? {} : { part }),
    ...(penance ? { part: 2, cause: 33, question: 3, penance: true } : {}),
  };
  // ("DIST.", OCR's "ÜST.": not the "ST." of "QUÆST.", whose "Æ" a \b doesn't see)
  const distinction = valueOf(new RegExp(String.raw`(?:^|[\s.:,])(?:DIST|D[IÜ1]ST|ÜST)\w*\.?\s+${ NUM }\b`), words);
  const cause       = valueOf(new RegExp(String.raw`\bCAUSA\.?\s+${ NUM }\b`), words);
  const question    = valueOf(new RegExp(String.raw`\bQU(?:Æ|AE|E)?ST\w*\.?\s+${ NUM }\b`), words);
  return {
    ...place,
    ...(distinction === undefined ? {} : { distinction }),
    ...(cause === undefined || penance ? {} : { cause }),
    ...(question === undefined || penance ? {} : { question }),
  };
};

// What a heading begins: a distinction, cause or question ("DISTINCTIO V.",
// "CAUSA XXIX.", "QUÆSTIO I."), or a canon ("C. XXVI. Inter clericos...")
export const headingBegins = (heading: string): { type: 'distinction' | 'cause' | 'question' | 'canon', value: number } | undefined => {
  const words = text(heading);
  const read  = (type: 'distinction' | 'cause' | 'question' | 'canon', pattern: RegExp) => {
    const value = valueOf(pattern, words);
    return value === undefined ? undefined : { type, value };
  };
  return read('distinction', new RegExp(String.raw`^DISTINCTIO\s+${ NUM }\b`))
    ?? read('cause', new RegExp(String.raw`^CAUSA\s+${ NUM }\b`))
    ?? read('question', new RegExp(String.raw`^QU(?:Æ|AE|E)STIO\s+${ NUM }\b`))
    ?? read('canon', new RegExp(String.raw`^C(?:AP|AN)?\.\s*${ NUM }\.`));
};

// A place's rows (see the top), with the canons begun in it
const rowsOf = (place: DecretumPlace, canons: number[]): CitationPart[][] => {
  const where: CitationPart[] | undefined = place.penance === true && place.distinction !== undefined
    ? [{ type: 'part', value: 2 }, { type: 'cause', value: 33 }, { type: 'question', value: 3 }, { type: 'distinction', value: place.distinction }]
    : place.part === 2 && place.cause !== undefined && place.question !== undefined
      ? [{ type: 'part', value: 2 }, { type: 'cause', value: place.cause }, { type: 'question', value: place.question }]
      : place.part === 2 && place.cause !== undefined
        ? [{ type: 'part', value: 2 }, { type: 'cause', value: place.cause }]
      : (place.part === 1 || place.part === 3) && place.distinction !== undefined
        ? [{ type: 'part', value: place.part }, { type: 'distinction', value: place.distinction }]
        : undefined;
  // (and in the second part, its cause alone: "Causa 23")
  const cause: CitationPart[][] = place.part === 2 && place.cause !== undefined && where !== undefined && where.length > 2
    ? [[{ type: 'part', value: 2 }, { type: 'cause', value: place.cause }]]
    : [];
  return where === undefined ? [] : [where, ...cause, ...canons.map((n) => [...where, { type: 'chapter', value: n }])];
};

// The place a head says the page is at, from the last: a new part or cause
// begins it afresh; in the treatise on penance, a head of its cause and
// question ("CAUSA XXXIII. QUÆST. III.", every other page) keeps it there
export const nextPlace = (now: DecretumPlace, head: DecretumPlace): DecretumPlace => {
  // (or of only a distinction: "DE ICENT. DIST. I.", misread)
  const inPenance = now.penance === true && head.penance !== true
    && ((head.cause === 33 && head.question === 3) || (head.part === undefined && head.cause === undefined));
  if (inPenance && head.distinction !== undefined && head.cause === undefined) {
    return { ...now, distinction: head.distinction };
  }
  if (inPenance) {
    return now;
  }
  else if ((head.part !== undefined && head.part !== now.part) || (head.cause !== undefined && head.cause !== now.cause)) {
    return { ...head, penance: head.penance === true };
  }
  else {
    return { ...now, ...head, penance: head.penance === true };
  }
};

const keyOf = (p: DecretumPlace) => JSON.stringify([p.part, p.distinction, p.cause, p.question, p.penance === true]);

// how many pages on a head's place must be confirmed, when it isn't the
// last place or one after it; how far on a canon's number may be
const CONFIRM_WITHIN = 3;
const CANON_NEAR     = 5;
// how many distinctions or questions on a head may be
const SKIPPED        = 3;

// Whether a head's place follows on from the last: the same, or one on in
// its last division (a distinction, cause or question), or a new part
const followsOn = (now: DecretumPlace, next: DecretumPlace): boolean => {
  const same = (k: keyof DecretumPlace) => next[k] === undefined || next[k] === now[k];
  // (one on, or a few: a short question or distinction a page passes over)
  const step = (k: 'distinction' | 'cause' | 'question') => (
    next[k] !== undefined && now[k] !== undefined && next[k]! > now[k]! && next[k]! <= now[k]! + SKIPPED
  );
  return (same('part') && same('distinction') && same('cause') && same('question'))
    || (same('part') && (step('distinction') || step('cause') || (same('cause') && step('question'))))
    || (next.cause !== undefined && next.cause === (now.cause ?? 0) + 1 && next.question === 1)
    || (next.part !== undefined && next.part === (now.part ?? 0) + 1)
    || (next.penance === true && now.penance !== true && now.cause === 33);
};

// The rows of the Decretum's pages (pages in order, each its number and
// blocks), and the heads not taken
export const decretumPlaces = (pages: { pageNumber: number, blocks: Block[] }[]): {
  places: { pageNumber: number, parts: CitationPart[] }[], doubtful: string[],
} => {
  const heads   = pages.map((p) => p.blocks
    .filter((b) => b.label === 'PageHeader' && /PARS|DIST|CAUSA|QU|POENIT/i.test(b.html))
    .map((b) => headPlace(b.html))
    .find((h) => Object.keys(h).length > 0));
  const places: { pageNumber: number, parts: CitationPart[] }[] = [];
  const doubtful: string[] = [];
  let place: DecretumPlace = {};
  let lastCanon = 0;

  pages.forEach((page, i) => {
    const head = heads[i];
    if (head !== undefined) {
      // (the divisions it changes said again by the next heads, two of them)
      const changed   = (Object.keys(head) as (keyof DecretumPlace)[]).filter((k) => head[k] !== place[k]);
      const agrees    = (h: DecretumPlace | undefined) => h !== undefined && changed.every((k) => h[k] === head[k]);
      const confirmed = heads.slice(i + 1, i + 1 + CONFIRM_WITHIN).filter(agrees).length >= 2;
      const next      = nextPlace(place, head);
      if (keyOf(next) !== keyOf(place) && (followsOn(place, head) || confirmed)) {
        place     = next;
        lastCanon = 0;
      }
      else if (keyOf(next) !== keyOf(place)) {
        doubtful.push(`page ${ page.pageNumber }: ${ JSON.stringify(head) } after ${ JSON.stringify(place) }`);
      }
    }

    const onPage: { place: DecretumPlace, canons: number[] }[] = [{ place, canons: [] }];
    for (const block of page.blocks.filter((b) => b.label === 'SectionHeader')) {
      const begun = headingBegins(block.html);
      if (begun === undefined) {
        continue;
      }
      else if (begun.type === 'canon') {
        if (begun.value > lastCanon && begun.value <= lastCanon + CANON_NEAR) {
          onPage.at(-1)!.canons.push(begun.value);
          lastCanon = begun.value;
        }
      }
      else if (!followsOn(place, { [begun.type]: begun.value })
        && !heads.slice(i, i + 1 + CONFIRM_WITHIN).some((h) => h?.[begun.type as 'distinction' | 'cause' | 'question'] === begun.value)) {
        // a heading misread ("DISTINCTIO L" in the treatise on penance)
        doubtful.push(`page ${ page.pageNumber }: heading ${ begun.type } ${ begun.value } after ${ JSON.stringify(place) }`);
      }
      else {
        const next: DecretumPlace = begun.type === 'cause'
          ? { part: 2, cause: begun.value }
          : begun.type === 'question'
            ? { ...place, question: begun.value, penance: false }
            : { ...place, distinction: begun.value };
        if (keyOf(next) !== keyOf(place)) {
          place     = next;
          lastCanon = 0;
          onPage.push({ place, canons: [] });
        }
      }
    }

    const rows = new Map<string, CitationPart[]>();
    for (const { place: p, canons } of onPage) {
      for (const parts of rowsOf(p, canons)) {
        rows.set(JSON.stringify(parts), parts);
      }
    }
    places.push(...[...rows.values()].map((parts) => ({ pageNumber: page.pageNumber, parts })));
  });

  return { places, doubtful };
};
