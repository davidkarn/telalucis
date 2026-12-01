// Linking citations of St. Albert the Great to his works in Borgnet's edition
// (see core/albert_works.ts): by its volume and page ("Op. omnia [ed.
// Borgnet] 28. 46b", "Borgnet edition: XXVII, 408"), pointed at the work on
// that page, whatever its title; or, of the Commentary on the Sentences, by
// its book, distinction, article and quaestiuncula ("III. Sent. d. 3. a.
// 14", "In 3 Sent. d. 26, a. 2, ad 8", "III Sent. 3. 4."), pointed at the
// volume with that distinction (the first and fourth books are in two), at
// its place as far as a page has it. A commentary's footnotes cite the
// distinction they're on as "hic" ("B. Albert., hic a. 4"): its book and
// distinction are the page's (commented). Pure functions;
// core/citation_relinking.ts links them.
import { sentencesBook, sentencesPlace } from './bonaventure_citations.ts';
import { workAt, type QuaracchiWork } from './quaracchi_works.ts';
import type { CitationPart } from './summa_thml.ts';

// Albert ("B. Albert.", "St. Albert the Great", "Albertus Magnus", "S.
// Alberti M."), as the extraction names him; not Albert of Saxony, nor
// another Albert
export const ALBERT_AUTHOR = (
  /^(?:(?:b|bl|s|st|saint|blessed)\.?\s+)?albert(?:us|i|o)?\.?(?:\s+(?:magnus|magni|m\.|the\s+great|le\s+grand))?\.?$/i
);

// The Commentary on the Sentences, by its title: "III Sent.", "In
// Sententias", "Commentum super Sententias", "Sentences commentary"
const SENTENCES = /\bsent/i;

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50 };

const numberOf = (numeral: string): number => (
  /^\d+$/.test(numeral)
    ? Number(numeral)
    : [...numeral.toLowerCase()].reduce((sum, l, i, all) => {
        const v = ROMAN[l]!;
        return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
);

// A volume and page of Borgnet's edition: after "Borgnet" ("[ed. Borgnet]
// 28. 46b", "Borgnet edition: XXVII, 408", "ed. Borgnet, t. 26, p. 120")
export const borgnetPlace = (text: string): { volume: number, page: number } | undefined => {
  // (its volume's numeral in capitals)
  const m = text.match(/[Bb]orgnet\]?.{0,30}?(?<![A-Za-z])([IVXL]{1,6}|\d{1,2})\s*[.,:]\s*(?:p\.\s*)?(\d{1,4})/);
  const volume = m === null ? 0 : numberOf(m[1]!);
  return m === null || volume < 1 || volume > 38 ? undefined : { volume, page: Number(m[2]) };
};

export type AlbertCitation = { author: string, title: string, location: string, raw: string };

// The work and places a citation of Albert cites, of these works (those
// held); undefined when it's not his, or names none of them. pagesOf: a
// work's pages' places; commented: the book and distinction of the page of
// a commentary on the Sentences the citation is on.
export const albertPlace = (
  c: AlbertCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
  commented?: CitationPart[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const his    = ALBERT_AUTHOR.test(c.author.trim());
  const quoted = his ? borgnetPlace(`${ c.location } ${ c.raw }`) : undefined;
  const atPage = quoted === undefined ? undefined : workAt(works, quoted.volume, quoted.page);
  const text   = c.location.trim().length > 0 ? c.location : c.raw.replace(/^.*?\bsent\w*\.?/i, '');
  // "hic": the distinction commented on, where the citation is
  const here   = /\bhic\b/i.test(`${ c.location } ${ c.raw }`) ? commented : undefined;
  const book   = !his ? undefined : sentencesBook(c.title, c.raw) ?? here?.[0]?.value;
  const named  = his && (SENTENCES.test(`${ c.title } ${ c.raw }`) || here !== undefined);
  const where  = here !== undefined && !/\bd(?:ist)?\.?\s*\d|\bd(?:ist)?\.?\s*[ivxl]+\b/i.test(text)
    ? `d. ${ here[1]!.value } ${ text.replace(/\bhic\b/i, '') }`
    : text;

  if (atPage !== undefined && quoted !== undefined) {
    return { bookId: atPage.id, places: [[{ type: 'page', value: quoted.page }]] };
  }
  else if (named && book !== undefined) {
    // the volume of the book whose pages have the place
    const found = works
      .filter((w) => w.places.kind === 'borgnet-sentences' && w.places.book === book)
      .map((w) => ({ id: w.id, places: sentencesPlace(book, where, pagesOf(w.id)) }))
      .filter((w) => w.places.some((parts) => parts.some((p) => p.type === 'distinction')))[0];
    return found === undefined ? undefined : { bookId: found.id, places: found.places };
  }
  else {
    return undefined;
  }
};
