// Citations of the Patrologia Latina by volume and column ("PL 151, 307",
// "Migne, P. L., t. CLXXXVI, 975"; the extraction gives the collection and
// its volume as the citation's collection and issue, the column as its
// location): pointed at the work there, held as a book of the collection
// (see core/patrologia_works.ts), at the page with the column. Pure
// functions; core/citation_relinking.ts links citations by them.
import { issueNumbers } from './collection_links.ts';
import { PATROLOGIA_LATINA } from './patrologia_works.ts';
import type { CitationPart } from './summa_thml.ts';

export type PatrologiaCitation = {
  raw: string,
  location: string,
  collection?: string | null,
  issue?: string | null,
};

// A book of the collection, and the volumes it's in
export type CollectedWork = { id: string, collection: string, firstVolume: number, lastVolume: number };

const NAMED   = /^\s*(?:patrolog\w*\s+(?:cursus\s+completus\W+)?(?:series\s+)?lat\w*|[pm]\.?\s*l\.?|migne\W*(?:[pm]\.?\s*l\.?)?)\s*$/i;
// "PL 42, 418", "P. L., t. CLXXXVI, 975", "Migne, Pat. Lat., Vol. 151, pp. 307",
// "ML 42, 418", "M 164, 364" (Migne, with no series: the Latin)
const IN_RAW  = new RegExp(String.raw`(?:\b[PM]\.?\s*L\.?|\bPat(?:rol)?\w*\.?\s*Lat\w*\.?|\bMigne\b|\bM\b)`
  + String.raw`[\s,.]*(?:t\.|tom\.|tomus|vol\.|v\.)?\s*([CLXVI]{1,8}|\d{1,3})\s*[,.:]\s*(?:col[s]?\.?\s*|pp?\.\s*)?(\d{1,4})`, 'i');

// The volume and column a citation of the Patrologia Latina cites: from its
// raw text when it names the collection with them, else from its collection,
// issue and location (the column the first number of a location that's
// only columns, "1050-1051", else its last: "XXII, 17, 418" is 418);
// undefined for another's citation, or one without them
export const patrologiaColumn = (c: PatrologiaCitation): { volume: number, column: number } | undefined => {
  const inRaw = IN_RAW.exec(c.raw);
  const named = c.collection !== undefined && c.collection !== null && NAMED.test(c.collection);
  const greek = /graec|\bp\.?\s*g\b|\bm\.?\s*g\b/i.test(`${ c.collection ?? '' } ${ inRaw?.[0] ?? '' }`);

  if (greek) {
    return undefined;
  }
  else if (inRaw !== null && (named || /[PM]\.?\s*L|Pat|Migne/i.test(inRaw[0]))) {
    const volume = issueNumbers(inRaw[1]!).volume;
    return volume === null ? undefined : { volume, column: Number(inRaw[2]) };
  }
  else if (named && c.issue) {
    const volume  = issueNumbers(c.issue).volume;
    const numbers = [...c.location.matchAll(/\d{1,4}/g)].map((m) => Number(m[0]));
    const columns = /^[\s\d,;.\-–—abcd]*$/i.test(c.location) ? numbers[0] : numbers.at(-1);
    return volume === null || columns === undefined ? undefined : { volume, column: columns };
  }
  else {
    return undefined;
  }
};

// The work of the collection a citation cites, and the place on its page
// with the column cited ([volume 151, page 307]); undefined for none held
export const patrologiaPlace = (
  c: PatrologiaCitation, works: CollectedWork[],
  pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const cited = patrologiaColumn(c);
  const place = cited === undefined
    ? []
    : [{ type: 'volume', value: cited.volume }, { type: 'page', value: cited.column }];
  const found = cited === undefined ? undefined : works
    .filter((w) => w.collection === PATROLOGIA_LATINA)
    .filter((w) => w.firstVolume <= cited.volume && cited.volume <= w.lastVolume)
    .find((w) => pagesOf(w.id).some((p) => (
      p.parts.length === 2 && p.parts.every((part, i) => part.type === place[i]!.type && part.value === place[i]!.value)
    )));

  return found === undefined ? undefined : { bookId: found.id, places: [place] };
};
