// Citations of the Bible that the footnote extraction found (author "Bible",
// the book as their title: "Matthew", "1 Corinthians", "Isaias"), pointed at
// the Bible the collection holds (BIBLE_BOOK_ID, an alternate id of the
// Douay-Rheims) with their places read again as the collection cites the
// Bible: the book's number in the Douay canon, the chapter, a verse (see
// core/bible.ts), read from the citation as printed (see
// extractedBiblePlaces): the extraction may number the books otherwise.
// Pure functions; core/citation_relinking.ts links them.
import type { PlaceGroup } from './citation_groups.ts';
import { printedBookNumber } from './bible.ts';
import { biblePlaces, type BiblePlace } from './inline_bible_citations.ts';
import type { CitationPart } from './summa_thml.ts';

// "Bible", "Holy Scripture", "Vulgate", as the extraction names the author
export const BIBLE_AUTHOR = /^(?:the\s+)?(?:holy\s+)?(?:bible|scripture|vulgat[ae])$/i;

export const isBibleCitation = (author: string): boolean => BIBLE_AUTHOR.test(author.trim());

// Names the Douay canon gives otherwise ("Revelation" is its Apocalypse;
// 1 and 2 Samuel its 1 and 2 Kings), as a title gives them
const OTHER_NAMES: [RegExp, string][] = [
  [/^(?:the\s+)?(?:revelation|apocalypse)(?:\s+of\s+(?:st\.?\s+)?john)?$/, 'apocalypse'],
  [/^(?:canticle\s+of\s+canticles|song\s+of\s+(?:songs|solomon)|canticles?)$/, 'canticles'],
  [/^([1-4])\s+maccabees$/, '$1 machabees'],
  [/^([12])\s+chronicles$/, '$1 paralipomenon'],
  [/^([12])\s+samuel$/, '$1 kings'],
  [/^ezra$/, '1 esdras'],
  [/^nehemiah$/, '2 esdras'],
  [/^(?:hosea|osee)$/, 'osee'],
  [/^(?:sirach|ben\s+sira)$/, 'ecclesiasticus'],
  [/^tobit$/, 'tobias'],
  [/^jonah$/, 'jonas'],
  [/^ezekiel$/, 'ezechiel'],
  [/^(?:wisdom\s+of\s+solomon|book\s+of\s+wisdom)$/, 'wisdom'],
];

const ORDINALS: Record<string, string> = {
  first: '1', second: '2', third: '3', fourth: '4', i: '1', ii: '2', iii: '3', iv: '4',
};

// The book a title names ("1 Corinthians", "Isaiah", "Ps.", "Revelation"):
// its number in the Douay canon, or null. A "First" or Roman numeral before
// it is its number ("I John", "First Kings").
export const titleBook = (title: string): number | null => {
  const named = title.trim().toLowerCase()
    .replace(/^(?:the\s+)?(?:book|epistle|gospel|prophecy)\s+(?:of\s+|according\s+to\s+)?(?:st\.?\s+)?/, '')
    .replace(/^(first|second|third|fourth|iv|i{1,3})\.?\s+/, (_, n: string) => `${ ORDINALS[n] } `)
    .replace(/\s+/g, ' ');
  const other = OTHER_NAMES.find(([pattern]) => pattern.test(named));
  const name  = other === undefined ? named : named.replace(other[0], other[1]);
  const m     = name.match(/^(?:([1-4])\.?\s*)?(?:st\.?\s+)?([a-z]+)\.?$/);

  return m === null ? null : printedBookNumber(`${ m[1] ?? '' } ${ m[2] }`.trim());
};

// Whether a title is the Bible's, or a book of it: a citation of the Bible
// whose place can't be read is pointed at the Bible all the same (not one
// the extraction gave the Bible's name but cites another work: "Chartul.")
export const namesBible = (title: string): boolean => (
  titleBook(title) !== null
    || /^(?:|the\s+)(?:(?:holy\s+)?(?:bible|scriptures?)|(?:old|new)\s+testament|vulgat[ae]|gospels?)?$/i
      .test(title.trim())
);

// A place as printed, in the form biblePlaces reads: "6: 25" as "6, 25",
// "4—26" as "4-26", "13, 1 et 3" as "13, 1 and 3", without "sqq." or "ff."
// after it or "chapter" and "verse" in it; a range across chapters ("iii,
// 7-iv, 1") from where it begins
const normalized = (place: string): string => place
  .replace(/<[^>]+>/g, '')
  .replace(/(\d)\s*:\s*(?=\d)/g, '$1, ')
  .replace(/\s*[—–]\s*/g, '-')
  .replace(/\bet\b/g, 'and')
  .replace(/\b(?:chapter|chap|cap|verses?|vv?)\b\.?\s*/gi, '')
  .replace(/(\d)\s*-\s*[ivxlc]+\s*,\s*\d+/gi, '$1')
  .replace(/,?\s*\b(?:sqq|seqq?|ff|f|etc)\b\.?/gi, '')
  .replace(/^\s*(?:cf|see|vide)\.?\s+/i, '')
  .replace(/[.,\s]+$/, '')
  .trim();

// Places as the collection cites the Bible: each verse a place of its own
// ([book, chapter, verse]), a chapter without verses one ([book, chapter])
const asParts = (places: BiblePlace[]): CitationPart[][] => places.flatMap((p) => {
  const at = [{ type: 'book', value: p.book }, { type: 'chapter', value: p.chapter }];
  return p.verses.length === 0 ? [at] : p.verses.map((v) => [...at, { type: 'verse', value: v }]);
});

// The extraction's chapters and verses, in the book its title names (the
// extraction may number the books otherwise than the Douay canon does)
const inBook = (book: number, groups: CitationPart[][]): CitationPart[][] => groups
  .map((parts) => parts.filter((p) => p.type === 'chapter' || p.type === 'verse'))
  .filter((parts) => parts[0]?.type === 'chapter')
  .map((parts) => [{ type: 'book', value: book }, ...parts.slice(0, 2)]);

// The extraction's places in the collection's form: those beginning with a
// book of the canon and its chapter
const douayPlaces = (groups: CitationPart[][]): CitationPart[][] => groups.filter((parts) => (
  parts[0]?.type === 'book' && parts[0].value >= 1 && parts[0].value <= 73 && parts[1]?.type === 'chapter'
));

// The places a citation of the Bible cites in the Douay-Rheims, as rows
// (its pages' places, by book and chapter) have them: read from its raw text
// (the book as printed: "Matth. 6: 25"); else from the book its title names
// and its location ("xi. 21, 22"), or that book and the extraction's
// chapters and verses; else the extraction's places (groups), when its title
// names no book. [] when none is a chapter there.
export const extractedBiblePlaces = (
  c: { title: string, location: string, raw: string, groups: CitationPart[][] },
  rows: { parts: CitationPart[] }[],
): PlaceGroup[] => {
  const chapters = new Set(rows.map((r) => `${ r.parts[0]?.value }:${ r.parts[1]?.value }`));
  const onPage   = (places: CitationPart[][]) => places.filter((parts) => (
    chapters.has(`${ parts[0]!.value }:${ parts[1]!.value }`)
  ));
  const book     = titleBook(c.title);
  const readings = [
    () => asParts(biblePlaces(normalized(c.raw))),
    () => (book === null ? [] : asParts(biblePlaces(`Gen. ${ normalized(c.location) }`))
      .map((parts) => [{ type: 'book', value: book }, ...parts.slice(1)])),
    () => (book === null ? [] : inBook(book, c.groups)),
    () => (book === null ? douayPlaces(c.groups) : []),
  ];
  const raw      = c.location || c.raw;

  for (const reading of readings) {
    const places = onPage(reading());
    if (places.length > 0) {
      return places.map((parts) => ({ raw, parts }));
    }
  }
  return [];
};
