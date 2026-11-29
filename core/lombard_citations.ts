// Citations of Peter Lombard's Sentences, read as its places are cited: by
// book, distinction and chapter ("I Sent. d. 3. c. 2", "Dist. 26. c. 2"). In
// a commentary on the Sentences, the Master's text is cited without a place
// (", ut dicit Magister", "Vide hic lit. Magistri, c. 2"), or without its
// book ("infra d. XXIV."): the place is then that of the distinction the
// commentary is commenting on where the footnote is, from its pages' places
// (book_pages_to_citations). Pure functions; core/citation_relinking.ts saves
// the places read.
import { sentencesBook } from './bonaventure_citations.ts';
import type { CitationPart } from './summa_thml.ts';

// "Peter Lombard", "Petrus Lombardus", "P. Lomb.", "Lombard"
export const LOMBARD = /^(?:(?:peter|petrus|petr\.?|p\.)\s*)?lomb(?:ard(?:us|i)?|\.)?\.?$/i;

// The commentaries on the Sentences in the collection whose pages are cited
// by their books and distinctions (with the Quaracchi edition's Bonaventure:
// see core/quaracchi_works.ts)
export const SENTENCES_COMMENTARIES = ['aquinas-commentary-on-the-sentences'];

// Whether a citation is of the Sentences: Lombard's, under its title or none
export const isSentencesCitation = (c: { author: string, title: string }): boolean => (
  LOMBARD.test(c.author.trim()) && /^(?:|.*\bsent\w*\.?.*|liber)$/i.test(c.title.trim())
);

// The book and distinction a commentary's page is commenting on: the first
// of its places (rows, the commentary's pages') with them; undefined for a
// page with none (a prologue, an index)
export const commentedPlace = (
  rows: { pageId: number, parts: CitationPart[] }[], page: number,
): CitationPart[] | undefined => {
  const row = rows.find((r) => (
    r.pageId === page && r.parts[0]?.type === 'book' && r.parts[1]?.type === 'distinction'
  ));
  return row?.parts.slice(0, 2);
};

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50 };

const numberOf = (s: string): number => (
  /^\d+$/.test(s)
    ? Number(s)
    : [...s.toLowerCase()].reduce((sum, l, i, all) => {
        const v = ROMAN[l]!;
        return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
);

// The place in the Sentences a citation cites: its book (from its title or
// raw text, "I Sent."), distinction ("d.", "dist.") and chapter ("c.",
// "cap."), labelled; what it leaves out, where commented (see
// commentedPlace) is given, from that (or the distinction before or after
// it: "dist. praeced.", "dist. seq."). [] when it cites no place and none is
// commented, numbers it doesn't label (not to guess what they are), or a
// commentary's part, article or question ("d. 27. p. 1. q. 3").
export const sentencesCitationPlace = (
  c: { title: string, location: string, raw: string }, commented: CitationPart[] | undefined,
): CitationPart[] => {
  // up to the next work it cites ("et hic c. 1-3, ubi etiam verba Hilarii")
  const location = (c.location.trim().length > 0 ? c.location : c.raw).replace(/\(.*$/, '');
  const labelled = [...location.matchAll(/\b(lib|l|d|dist|distinct\w*|c|cap|capit\w*)\.?\s*(\d+|[ivxl]+\b)/gi)];
  const of       = (label: RegExp) => {
    const m = labelled.find((t) => label.test(t[1]!));
    return m === undefined ? undefined : numberOf(m[2]!);
  };
  const book = sentencesBook(c.title, c.raw) ?? of(/^l(?:ib)?$/i) ?? commented?.[0]?.value;
  // the distinction commented on only in its book
  // "dist. praeced.", "dist. seq.": the one before or after it
  const nearby      = location.match(/\bd(?:ist\w*)?\.?\s*(praec|ante|seq|sequ|subs)/i);
  const step        = nearby === null ? 0 : /^(?:praec|ante)/i.test(nearby[1]!) ? -1 : 1;
  const commentedD  = book === commented?.[0]?.value ? commented?.[1]?.value : undefined;
  const distinction = of(/^d/i) ?? (commentedD === undefined ? undefined : commentedD + step);
  const chapter     = of(/^c/i);
  const unlabelled  = /\d/.test(location.replace(/\b(?:lib|l|d|dist|distinct\w*|c|cap|capit\w*)\.?\s*(?:\d+|[ivxl]+\b)/gi, ''))
    && labelled.length === 0;
  // a part, article or question is a commentary's, not the Sentences'
  const commentary = /\b(?:p|pars|a|art|q|qu|quaest)\.\s*(?:\d+|[ivxl]+\b|un)/i.test(location);

  if (book === undefined || distinction === undefined || unlabelled || commentary) {
    return [];
  }
  else {
    return [
      { type: 'book', value: book }, { type: 'distinction', value: distinction },
      ...(chapter === undefined ? [] : [{ type: 'chapter', value: chapter }]),
    ];
  }
};
