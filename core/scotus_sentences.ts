// The places on the pages of Scotus's commentaries on the Sentences in the
// Vivès edition (see core/scotus_works.ts), the Opus Oxoniense (vols.
// VIII-XXI) and the Reportata Parisiensia (XXII-XXIV), as
// book_pages_to_citations has them: book 1, distinction 3, question 2
// ("Ox. I, d. 3, q. 2"); a book's prologue, by its questions (book 1,
// prologue 1, question 2). Not by paragraph ("n. 4"): Lychetus's and
// Hiquaeus's commentaries, printed among Scotus's text, number their
// paragraphs too.
//
// The places are read from the headings, in order ("LIBER SECUNDUS.",
// "PROLOGUS.", "DISTINCTIO III.", "QUÆSTIO II.", "QUÆSTIO UNICA."), each
// division numbered by counting (the one after the last, from 1 after its
// enclosing division begins), not by the numerals OCR reads ("LXVII" for
// "XLVII"), unless a little past it (a heading between missed); a volume's
// first distinction as read (the volumes begin at "DISTINCTIO XIV."). The
// running heads ("DIST. III. QUÆSTIO II.", "LIB. II. SENTENTIARUM", "LIBRI
// IV.") begin a book; and, on a page with no heading of its own, a
// distinction or question whose heading OCR missed (a volume's first among
// them, printed in a running head only), or put the count right after a
// heading misread; and the places are checked against them
// (disagreements). Pure functions.
import type { PartName } from './book_part_names.ts';
import { strip_tags, squash } from './book_pages.ts';
import { romanValue, type SentencesPlaces } from './quaracchi_sentences.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page } from '../types.ts';

type Section = 'none' | 'prologue' | 'text' | 'end';

type State = {
  section: Section,
  book: number,
  distinction: number | null,
  question: number | null,
};

// The books a volume may have: from the one it begins in to its last (an
// Opus Oxoniense volume one only; the Reportata's run from one book into the
// next), and how many distinctions each book of the Sentences has: a book is
// begun only near the end of the one before (a running head misread "LIB.
// III." for "LIB. II." is not a book begun)
export type ScotusBooks = {
  first: number, last: number,
  // the volume's first distinction (of its first book), and its last (of its
  // last): a running head naming one outside them is misread
  distinctions?: [number, number],
};

const outside = (books: ScotusBooks, state: State, distinction: number): boolean => (
  books.distinctions !== undefined && (
    (state.book === books.first && distinction < books.distinctions[0])
    || (state.book === books.last && distinction > books.distinctions[1])
  )
);

const DISTINCTIONS = [48, 44, 40, 50];

const NEAR_END = 4;

const mayBegin = (state: State, book: number, books: ScotusBooks): boolean => (
  book === state.book + 1 && book <= books.last
  && (state.distinction === null || state.distinction >= DISTINCTIONS[state.book - 1]! - NEAR_END)
);

type Heading =
  | { kind: 'prologue' | 'end' }
  | { kind: 'book' | 'distinction' | 'question', read: number | null };

const ORDINALS = [
  'PRIMUS', 'SECUNDUS', 'TERTIUS', 'QUARTUS',
];

// A numeral as OCR reads it: Roman (its "1" for "I", "IIII" for "III", "L"
// read "I," or "U"), arabic, "UNICA", or a book's ordinal
const numeralValue = (raw: string): number | null => {
  const word = raw.toUpperCase().replace(/[.,;:]+$/, '');
  if (/^UNIC/.test(word)) {
    return 1;
  }
  else if (ORDINALS.includes(word)) {
    return ORDINALS.indexOf(word) + 1;
  }
  else if (/^\d+$/.test(word)) {
    return Number(word);
  }
  else {
    return romanValue(word.replace(/1/g, 'I').replace(/IIII/g, 'III'));
  }
};

const NUMERAL = String.raw`([IVXLC1]+|\d+|UNIC\w*|PRIMUS|SECUNDUS|TERTIUS|QUARTUS)`;

// The headings of the text, as OCR reads them; QUAESTIO's spellings
// ("QUESTIO", "QULESTIO", "QUÆSTIO": not \w, which has no "Æ")
const QUAESTIO = String.raw`QU[A-ZÆŒ]{0,3}STIO`;
const HEADINGS: [RegExp, Heading['kind']][] = [
  [/^INDEX\b/, 'end'],
  [/^PROLOGUS\b/, 'prologue'],
  [new RegExp(String.raw`^LIBER\s+${ NUMERAL }\b`), 'book'],
  [new RegExp(String.raw`^DIST(?:INCTIO)?\.?\s+${ NUMERAL }\b`), 'distinction'],
  [new RegExp(String.raw`^${ QUAESTIO }\.?\s+${ NUMERAL }\b`), 'question'],
];

// The longest a Text block read as a heading is (a SectionHeader's read
// whatever its length: "DISTINCTIO III. DE COGNITIONE DEI")
const HEADING_LENGTH = 60;

const textOf = (html: string): string => squash(strip_tags(html)).toUpperCase();

// A block's heading, if it is one (not a running head, footer or footnote)
export const scotusHeading = (block: { label: string, html: string }): Heading | undefined => {
  if (['PageHeader', 'PageFooter', 'Footnote'].includes(block.label)) {
    return undefined;
  }
  const text = textOf(block.html);
  if (block.label !== 'SectionHeader' && text.length > HEADING_LENGTH) {
    return undefined;
  }
  for (const [pattern, kind] of HEADINGS) {
    const m = text.match(pattern);
    if (m !== null) {
      return kind === 'prologue' || kind === 'end' ? { kind } : { kind, read: numeralValue(m[1]!) };
    }
  }
  return undefined;
};

// What a running head says: a distinction and question ("DIST. III.
// QUÆSTIO II.", "DISTINCTIO XIV."), a book ("LIB. II. SENTENTIARUM", "LIB.
// IV. DISTINCTIO VII."), the prologue ("PROLOGUS. QUÆSTIO I.")
export type HeadPlace = {
  book?: number, distinction?: number, question?: number, prologue?: boolean,
};

export const scotusHeadPlace = (head: string): HeadPlace | undefined => {
  const text = textOf(head);
  // ("LIB. II. SENTENTIARUM", the Reportata's "LIBRI IV.")
  const book = text.match(new RegExp(String.raw`^LIB(?:RI|ER)?\.?\s+${ NUMERAL }`));
  const dist = text.match(new RegExp(String.raw`DIST(?:INCTIO)?\.?\s+${ NUMERAL }`));
  const qu   = text.match(new RegExp(String.raw`${ QUAESTIO }\.?\s+${ NUMERAL }`));
  const pro  = /PROLOG/.test(text);
  const value = (m: RegExpMatchArray | null): number | null => (m === null ? null : numeralValue(m[1]!));
  const [b, d, q] = [value(book), value(dist), value(qu)];
  const place: HeadPlace = {
    ...(b === null ? {} : { book: b }),
    ...(d === null ? {} : { distinction: d }),
    ...(q === null ? {} : { question: q }),
    ...(pro ? { prologue: true } : {}),
  };
  return Object.keys(place).length > 0 ? place : undefined;
};

// A division's number after a heading: as read when it's the next or a
// little past it (a heading missed), or the same again (printed twice);
// else counted
const numbered = (current: number | null, read: number | null, first: boolean): number => {
  const counted = (current ?? 0) + 1;
  if (read !== null && first && current === null) {
    return read;
  }
  else if (read !== null && read >= counted && read <= counted + 2) {
    return read;
  }
  else if (read !== null && read === current) {
    return current;
  }
  else {
    return counted;
  }
};

// The state after a heading
const after = (state: State, heading: Heading, books: ScotusBooks): State => {
  if (heading.kind === 'end') {
    return { ...state, section: 'end', distinction: null, question: null };
  }
  else if (state.section === 'end') {
    return state;
  }
  else if (heading.kind === 'prologue') {
    return { ...state, section: 'prologue', distinction: null, question: null };
  }
  else if (heading.kind === 'book') {
    const book = heading.read ?? state.book + 1;
    return mayBegin(state, book, books) ? { section: 'none', book, distinction: null, question: null } : state;
  }
  else if (heading.kind === 'distinction') {
    return {
      ...state,
      section:     'text',
      distinction: numbered(state.distinction, heading.read, true),
      question:    null,
    };
  }
  else if (state.section === 'none') {
    // a question before any distinction or prologue: the front matter's
    return state;
  }
  else {
    // (a question: the only kind left)
    return { ...state, question: numbered(state.question, 'read' in heading ? heading.read : null, false) };
  }
};

// The state a running head puts a page at, when it has no heading of its
// own: the distinction it names (a little ahead of the one being read, its
// heading missed; or a little either side, the count having drifted from a
// heading misread), with its question; or the question it names in the
// distinction being read. A misread head puts a page wrong, and the next
// puts the count right again.
const DRIFT = 3;

const fromHead = (books: ScotusBooks) => (state: State, head: HeadPlace): State => {
  if (state.section === 'end' || state.section === 'none' && state.distinction === null && head.distinction === undefined) {
    return state;
  }
  else if (head.book !== undefined && mayBegin(state, head.book, books)) {
    return { section: 'none', book: head.book, distinction: null, question: null };
  }
  else if (head.distinction !== undefined && head.distinction !== state.distinction
    && !outside(books, state, head.distinction)
    && (state.distinction === null || Math.abs(head.distinction - state.distinction) <= DRIFT)) {
    return { ...state, section: 'text', distinction: head.distinction, question: head.question ?? null };
  }
  else if (head.question !== undefined && head.question !== state.question
    && (head.distinction === undefined || head.distinction === state.distinction)
    && (state.section === 'text' || state.section === 'prologue')
    && (state.question === null || Math.abs(head.question - state.question) <= DRIFT)) {
    return { ...state, question: head.question };
  }
  else {
    return state;
  }
};

// A state's place: the book, and its prologue or distinction, and question
const placeOf = (state: State): CitationPart[] => {
  const book: CitationPart = { type: 'book', value: state.book };
  const question           = state.question === null ? [] : [{ type: 'question', value: state.question }];

  if (state.section === 'prologue') {
    return [book, { type: 'prologue', value: 1 }, ...question];
  }
  else if (state.section === 'text' && state.distinction !== null) {
    return [book, { type: 'distinction', value: state.distinction }, ...question];
  }
  else {
    return [];
  }
};

const key = (parts: CitationPart[]) => parts.map((p) => `${ p.type } ${ p.value }`).join(', ');

const valueOf = (parts: CitationPart[], type: string): number | undefined => parts.find((p) => p.type === type)?.value;

const isText = (block: { label: string }) => ['Text', 'SectionHeader', 'ListItem', 'Equation'].includes(block.label);

// The places of the pages of a volume of a commentary on the Sentences,
// in `books`
export const scotusSentencesPlaces = (books: ScotusBooks, pages: Page[]): SentencesPlaces => {
  const book = books.first;
  const rows: SentencesPlaces['rows']                   = [];
  const disagreements: SentencesPlaces['disagreements'] = [];
  let state: State                                      = { section: 'none', book, distinction: null, question: null };

  for (const page of pages) {
    const heads    = page.blocks.filter((b) => b.label === 'PageHeader').map((b) => scotusHeadPlace(b.html))
      .filter((h) => h !== undefined);
    const headings = page.blocks.map(scotusHeading).filter((h) => h !== undefined);
    const here     = new Map<string, CitationPart[]>();
    const read     = () => {
      const place = placeOf(state);
      if (place.length > 0) {
        here.set(key(place), place);
      }
    };

    // a book its running heads begin (on any page: its first may have a
    // heading of its own, "DISTINCTIO I."); on a page with no heading of its
    // own, where they say
    state = heads.reduce((at, head) => (
      head.book !== undefined && mayBegin(at, head.book, books)
        ? { section: 'none', book: head.book, distinction: null, question: null }
        : at
    ), state);
    if (headings.length === 0) {
      state = heads.reduce(fromHead(books), state);
    }
    for (const block of page.blocks) {
      const heading = scotusHeading(block);
      if (heading !== undefined) {
        state = after(state, heading, books);
      }
      else if (isText(block)) {
        read();
      }
    }
    // a page whose last heading has no text after it on the page is at it
    read();

    const places = [...here.values()];
    places.forEach((parts) => rows.push({ pageNumber: page.pageNumber, parts }));

    for (const head of heads) {
      const agrees = places.length === 0 || head.distinction === undefined || places.some((parts) => (
        valueOf(parts, 'distinction') === head.distinction
        && (head.question === undefined || valueOf(parts, 'question') === head.question)
      ));
      if (!agrees) {
        disagreements.push({
          pageNumber: page.pageNumber,
          head:       [head.distinction, head.question].filter((v) => v !== undefined).join('/'),
          places:     places.map(key).join('; '),
        });
      }
    }
  }

  const read = [...new Set(rows.map((r) => valueOf(r.parts, 'book')!))];
  const names: PartName[] = read.map((b) => ({
    parts: [{ type: 'book', value: b }, { type: 'prologue', value: 1 }], name: 'Prologus',
  }));
  return { rows, names, disagreements };
};
