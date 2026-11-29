// The places on the pages of a book of St. Bonaventure's Commentary on the
// Sentences in the Quaracchi edition (see core/quaracchi_works.ts), as
// book_pages_to_citations has them: book 1, distinction 19, part 1, article 1,
// question 2 ("I Sent. d. 19, p. 1, a. un., q. 2"); a distinction's doubts
// about the Master's text (book 1, distinction 1, dubium 3); the Master's own
// text, by chapter (book 1, distinction 3, part 1, chapter 1); the
// Commentary's proem (prologue 1, its questions) and the Master's prologue
// with the Commentary on it (prologue 2, its doubts).
//
// The places are read from the headings, in order ("DISTINCTIO IX.",
// "COMMENTARIUS IN DISTINCTIONEM IX.", "PARS I.", "ARTICULUS UNICUS.",
// "QUAESTIO II.", "DUBIA CIRCA LITTERAM MAGISTRI.", "DUB. III."), each
// division numbered by counting (the one after the last, from 1 after its
// enclosing division begins, "UNICUS" and "UNICA" 1), not by the numerals
// OCR reads ("LXVII" for "XLVII"). A page is at each place it has text of:
// the one it begins in, when its text runs on there, and each one begun on
// it. The running heads of right-hand pages ("DIST. XIX. P. I. ART. UNICUS
// QUAEST. II.") are read too, only to check the places against
// (disagreements). Pure functions.
import type { PartName } from './book_part_names.ts';
import { strip_tags, squash } from './book_pages.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page } from '../types.ts';
import { toRoman } from './quaracchi_works.ts';

// Where the reading is: in front matter (no places), the list of the
// Master's chapters (no places, its headings passed over), the proem, the Master's prologue, his text, the Commentary on
// a distinction, its doubts, or past the end (the index)
type Section = 'none' | 'capitula' | 'proem' | 'prologue' | 'text' | 'commentary' | 'dubia' | 'end';

type State = {
  section: Section,
  distinction: number | null,
  part: number | null,
  chapter: number | null,
  article: number | null,
  question: number | null,
  dubium: number | null,
};

const START: State = {
  section:     'none',
  distinction: null,
  part:        null,
  chapter:     null,
  article:     null,
  question:    null,
  dubium:      null,
};

// A heading of the Commentary; for a division, whether it's the only one
// ("UNICUS") and the numeral read (perhaps misread)
type Heading =
  | { kind: 'proem' | 'prologue' | 'capitula' | 'explicit' | 'book' | 'commentary' | 'divisio' | 'dubia' | 'index' }
  | {
    kind: 'distinction' | 'part' | 'chapter' | 'article' | 'question' | 'dubium',
    only: boolean, read: number | null,
  };

// The headings, as OCR reads them: "PROCEMIUM", "QUESTIO", "ARTICLEUS",
// "DISTINCTO", "DCB. III."
const HEADINGS: [RegExp, Heading['kind']][] = [
  [/^INDEX\b/, 'index'],
  // run together with what follows ("PROOEMIUMIN QUARTUM LIBRUM")
  [/^PRO[OCEŒÆ]{1,3}M[IL]?UM(?:IN)?\b/, 'proem'],
  [/^(?:PROLOGUS MAGISTRI|COMMENTARIUS IN PROLOGUM)/, 'prologue'],
  [/^(?:INCIPIUNT )?CAPITULA\b/, 'capitula'],
  [/^EXPLICIUNT CAPITULA\b/, 'explicit'],
  [/^LIBER (?:PRIMUS|SECUNDUS|TERTIUS|QUARTUS) SENTENTIARUM/, 'book'],
  [/^COMMENTARIUS IN DIST/, 'commentary'],
  [/^DIVISIO TEXTUS/, 'divisio'],
  [/^DUBI(?:A|UM) (?:CIRCA|ULTIMAE)/, 'dubia'],
  [/^DIST[IN]*CT[IO]+\.?\s+[IVXLC1]+\b/, 'distinction'],
  [/^PARS\.?\s+[IVXL1]+\.?$/, 'part'],
  [/^CAP(?:UT|ITULUM)?\.?\s*(?:[IVXL1]+|UNICUM|UNCUM)\b/, 'chapter'],
  [/^ARTI?C\w*\.?\s+(?:[IVXL1H]+|UN\w*)\.?$/, 'article'],
  [/^QU[AE]{0,2}[SE]?STIO\.?\s+(?:[IVXL1]+|UN\w*)\.?$/, 'question'],
  [/^(?:DUB|DCB|DBU|DBC|DEB|DRA|DUE|DUBIUM)\.?\s*[IVXL1]+\.?$/, 'dubium'],
];

// The longest a block read as a heading is (a heading and its subject run
// longer: "QUAESTIO II. Utrum ...": those are SectionHeader blocks, read up
// to the subject)
const HEADING_LENGTH = 60;

// A block's heading, if it is one: a SectionHeader block's, or a short block
// that reads as one
export const headingOf = (block: { label: string, html: string }): Heading | undefined => {
  const text    = squash(strip_tags(block.html)).toUpperCase().replace(/Æ/g, 'AE').replace(/Œ/g, 'OE');
  const heading = block.label === 'SectionHeader' ? text : text.length <= HEADING_LENGTH ? text : '';
  const found   = HEADINGS.find(([pattern]) => pattern.test(heading));

  if (found === undefined) {
    return undefined;
  }
  else {
    const [, kind] = found;
    const counted  = ['distinction', 'part', 'chapter', 'article', 'question', 'dubium'];
    const numeral  = heading.match(/\s([IVXLC]+)\.?$/);
    return counted.includes(kind)
      ? { kind, only: /\bUN\w*\b/.test(heading), read: numeral === null ? null : romanValue(numeral[1]!) } as Heading
      : { kind } as Heading;
  }
};

const next = (n: number | null): number => (n ?? 0) + 1;

// The most parts a distinction has
const MOST_PARTS = 4;

// An article or question in the Master's text begins the Commentary (its
// heading misread)
const inCommentary = (state: State): State => (
  state.section === 'text' ? { ...state, section: 'commentary', chapter: null } : state
);

// The state after a heading: the same past the end, in the list of the
// Master's chapters until what follows it (its end, "EXPLICIUNT CAPITULA",
// or a book, proem or prologue heading; or else the first distinction again,
// after the list has gone past it: the distinction the list was at is kept,
// as distinction, to tell), and for a heading repeated
const after = (state: State, heading: Heading): State => {
  if (state.section === 'capitula' && heading.kind === 'distinction') {
    const listed = state.distinction ?? 0;
    return heading.read === 1 && listed > 1
      ? { ...START, section: 'text', distinction: 1 }
      : { ...state, distinction: Math.max(listed, heading.read ?? listed) };
  }

  // the next number, or the numeral read when it's a little past it (a
  // heading between them missed)
  const numbered = (n: number | null) => {
    const read = 'read' in heading ? heading.read : null;
    if ('only' in heading && heading.only) {
      return 1;
    }
    else if (read !== null && read > next(n) && read <= next(n) + 2) {
      return read;
    }
    else {
      return next(n);
    }
  };
  const passed = state.section === 'end'
    || state.section === 'capitula' && !['proem', 'prologue', 'book', 'index', 'explicit'].includes(heading.kind);

  // a heading printed again (the Master's text's and the Commentary's
  // "DISTINCTIO VI."), its numeral read as the division's being read
  const current  = 'read' in heading ? state[heading.kind] : null;
  const repeated = 'read' in heading && heading.read !== null && heading.read === current;

  if (passed || repeated) {
    return state;
  }

  switch (heading.kind) {
  case 'index':
    return { ...START, section: 'end' };
  case 'proem':
    return { ...START, section: 'proem' };
  case 'prologue':
    return { ...START, section: 'prologue' };
  case 'capitula':
    return { ...START, section: 'capitula' };
  case 'book':
  case 'explicit':
    return { ...START, section: 'none' };
  case 'commentary':
    return { ...state, section: 'commentary', part: null, chapter: null, article: null, question: null, dubium: null };
  case 'divisio':
      // it begins the Commentary on a distinction (or its part), even when
      // "COMMENTARIUS IN DISTINCTIONEM" was misread
    return state.section === 'text'
      ? { ...state, section: 'commentary', part: null, chapter: null, article: null, question: null, dubium: null }
      : { ...state, article: null, question: null, dubium: null };
  case 'dubia':
    return state.section === 'prologue'
      ? { ...state, question: null }
      : { ...state, section: 'dubia', article: null, question: null, dubium: null };
  case 'distinction':
    return {
      ...START, section: 'text', distinction: next(state.distinction),
    };
  case 'part':
      // as printed, when read (the Commentary on a distinction's second part
      // may follow its first's doubts: "COMMENTARIUS IN DISTINCTIONEM VIII.
      // PARS II.")
    return {
      ...state,
      part:     heading.read !== null && heading.read <= MOST_PARTS ? heading.read : numbered(state.part),
      article:  null,
      question: null,
      dubium:   null,
    };
  case 'chapter':
    return state.section === 'text' ? { ...state, chapter: numbered(state.chapter) } : state;
  case 'article':
    return { ...inCommentary(state), article: numbered(state.article), question: null, dubium: null };
  case 'question':
      // under the only article, when its heading was misread; a first
      // question after others begins the next article (its heading missed)
    return heading.read === 1 && state.question !== null && !heading.only
      ? { ...inCommentary(state), article: next(state.article), question: 1, dubium: null }
      : {
          ...inCommentary(state), article: state.article ?? 1, question: numbered(state.question), dubium: null,
        };
  case 'dubium':
    return { ...state, dubium: numbered(state.dubium) };
  }
};

// A state's place, in book `book`; none outside the Commentary's places
const placeOf = (book: number, s: State): CitationPart[] => {
  const of = (type: string, value: number | null): CitationPart[] => (
    value === null ? [] : [{ type, value }]
  );

  if (s.section === 'proem') {
    return [{ type: 'book', value: book }, { type: 'prologue', value: 1 }, ...of('question', s.question)];
  }
  else if (s.section === 'prologue') {
    return [{ type: 'book', value: book }, { type: 'prologue', value: 2 }, ...of('dubium', s.dubium)];
  }
  else if (s.distinction !== null && ['text', 'commentary', 'dubia'].includes(s.section)) {
    return [
      { type: 'book', value: book }, { type: 'distinction', value: s.distinction }, ...of('part', s.part),
      ...(s.section === 'text' ? of('chapter', s.chapter) : []),
      ...(s.section === 'commentary' ? [...of('article', s.article), ...of('question', s.question)] : []),
      ...(s.section === 'dubia' ? of('dubium', s.dubium) : []),
    ];
  }
  else {
    return [];
  }
};

// The text a page's place is read from: not its running heads, footers,
// footnotes, nor notes in its margins (narrow blocks)
const isText = (block: Page['blocks'][number], width: number): boolean => (
  (block.label === 'Text' || block.label === 'SectionHeader')
  && block.bbox[2] - block.bbox[0] > width * 0.15
);

// A running head's place, as printed: "DIST. XIX. P. I. ART. UNICUS QUAEST.
// II." -> distinction 19, part 1, article 1, question 2 (numerals as OCR
// read them, so perhaps wrong)
export const romanValue = (numeral: string): number | null => {
  const values: Record<string, number> = { I: 1, V: 5, X: 10, L: 50, C: 100 };
  const letters                        = numeral.toUpperCase().replace(/[^IVXLC]/g, '').split('');

  if (letters.length === 0) {
    return null;
  }
  else {
    return letters.reduce((sum, l, i) => {
      const v     = values[l]!;
      const later = values[letters[i + 1] ?? ''] ?? 0;
      return sum + (v < later ? -v : v);
    }, 0);
  }
};

// A running head's distinction and question, as their numerals read
export const headPlace = (head: string): { distinction: string, question?: string } | undefined => {
  const text   = squash(head).toUpperCase();
  const dist   = text.match(/^DIST\w*\.?\s+([IVXLC.\s]+?)\.?(?:\s|$)/);
  const quaest = text.match(/QU\w*\.?\s+([IVXLC]+|UNICA)\b/);

  if (dist === null) {
    return undefined;
  }
  else {
    return {
      distinction: dist[1]!.replace(/[^IVXLC]/g, ''),
      ...(quaest === null ? {} : { question: quaest[1] === 'UNICA' ? 'I' : quaest[1]! }),
    };
  }
};

// Whether a numeral read may be the number's: it, or a letter off it
// (misread "VII" for "VIII", "L" for "I")
const mayRead = (numeral: string, n: number): boolean => {
  const roman = toRoman(n);
  return numeral === roman || editDistance(numeral, roman) <= 1;
};

const editDistance = (a: string, b: string): number => {
  let row = Array.from({ length: b.length + 1 }, (_, j) => j);
  for (let i = 1; i <= a.length; i++) {
    const nextRow = [i];
    for (let j = 1; j <= b.length; j++) {
      nextRow[j] = Math.min(row[j]! + 1, nextRow[j - 1]! + 1, row[j - 1]! + (a[i - 1] === b[j - 1] ? 0 : 1));
    }
    row = nextRow;
  }
  return row[b.length]!;
};

export type SentencesPlaces = {
  // each page's places (book_pages_to_citations rows), in page order
  rows: { pageNumber: number, parts: CitationPart[] }[],
  // the names of the prologues
  names: PartName[],
  // pages whose running head names a distinction or question the page isn't at
  disagreements: { pageNumber: number, head: string, places: string }[],
};

const key = (parts: CitationPart[]) => parts.map((p) => `${ p.type } ${ p.value }`).join(', ');

// A block's heading: not a footer's or footnote's, nor a running head's but a
// question's, article's or doubt's labelled one ("QUESTIO III." under the
// running head)
const headingIn = (block: Page['blocks'][number]): Heading | undefined => {
  const heading = block.label === 'PageFooter' || block.label === 'Footnote' ? undefined : headingOf(block);
  return block.label === 'PageHeader' && !['question', 'article', 'dubium'].includes(heading?.kind ?? '')
    ? undefined
    : heading;
};

// The places on the pages of book `book` of the Commentary (pages in order)
export const sentencesPlaces = (book: number, pages: Page[]): SentencesPlaces => {
  const rows: SentencesPlaces['rows']                   = [];
  const disagreements: SentencesPlaces['disagreements'] = [];
  let state                                             = START;

  for (const page of pages) {
    const width = Math.max(...page.blocks.map((b) => b.bbox[2]), 1);
    const here  = new Map<string, CitationPart[]>();
    // the place of the text being read, kept once text of it is read; the
    // Master's text's at its distinction (or part) too, which it begins, so
    // that the contents go there for it (see contentsOf in core/contents.ts)
    const read = (s: State) => {
      const places = s.section === 'text' ? [placeOf(book, { ...s, chapter: null }), placeOf(book, s)] : [placeOf(book, s)];
      places.filter((place) => place.length > 0).forEach((place) => here.set(key(place), place));
    };

    for (const block of page.blocks) {
      const heading = headingIn(block);

      if (heading !== undefined) {
        state = after(state, heading);
      }
      else if (isText(block, width)) {
        read(state);
      }
    }
    // a page whose last heading has no text after it on the page is at it
    // too (its text begins on the next page)
    read(state);

    const places = [...here.values()];
    places.forEach((parts) => rows.push({ pageNumber: page.pageNumber, parts }));

    for (const head of page.blocks.filter((b) => b.label === 'PageHeader')) {
      const printed = headPlace(strip_tags(head.html));
      const agrees  = printed === undefined || places.some((parts) => (
        parts.some((p) => p.type === 'distinction' && mayRead(printed.distinction, p.value))
        && (printed.question === undefined
          || parts.some((p) => p.type === 'question' && mayRead(printed.question!, p.value)))
      ));
      if (!agrees) {
        disagreements.push({
          pageNumber: page.pageNumber, head: squash(strip_tags(head.html)), places: places.map(key).join('; '),
        });
      }
    }
  }

  return {
    rows,
    names: [
      { parts: [{ type: 'book', value: book }, { type: 'prologue', value: 1 }], name: 'Prooemium' },
      { parts: [{ type: 'book', value: book }, { type: 'prologue', value: 2 }], name: 'Prologus Magistri' },
    ],
    disagreements,
  };
};
