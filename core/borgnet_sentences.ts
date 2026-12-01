// The places on the pages of a volume of St. Albert the Great's Commentary
// on the Sentences in Borgnet's edition (Opera Omnia, vols. XXV-XXX, see
// core/albert_works.ts), as book_pages_to_citations has them: book 1,
// distinction 1, article 12, quaestiuncula 2 ("In I Sent., d. 1, a. 12,
// q. 2"); the commentary's prologue (prologue 1: the first book's
// "Praefatio", the others' "Prologus"), and the Master's prologue with
// Albert's exposition of it (prologue 2, the first book's).
//
// The places are read from the headings, in order ("DISTINCTIO IX.",
// "ARTICULUS XII.", and the quaestiunculae's, from the notes in the margins:
// see core/margin_notes.ts), each division numbered by counting (the one
// after the last, from 1 after its enclosing division begins; articles run
// on through a distinction, across the letters of the Master's text), not by
// the numerals OCR reads ("XLIIII" for "XLIII"), unless a little past it (a
// heading between missed); a volume's first distinction as read (the second
// volumes of books I and IV begin at XXVI and XXIII). The running heads of
// right-hand pages ("IN I SENTENT. DIST. XXV, H, ART. 3.") begin a
// distinction or article whose heading OCR missed, the next one, on a page
// with no heading of its own; and the places are checked against them
// (disagreements). Pure functions.
import type { PartName } from './book_part_names.ts';
import { strip_tags, squash } from './book_pages.ts';
import { romanValue, type SentencesPlaces } from './quaracchi_sentences.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page } from '../types.ts';

type Section = 'none' | 'proem' | 'prologue' | 'text' | 'end';

type State = {
  section: Section,
  distinction: number | null,
  article: number | null,
  quaestiuncula: number | null,
};

const START: State = { section: 'none', distinction: null, article: null, quaestiuncula: null };

type Heading =
  | { kind: 'proem' | 'prologue' | 'end' }
  | { kind: 'distinction' | 'article' | 'quaestiuncula', read: number | null, only: boolean };

// The headings, as OCR reads them ("DISTINCTIO 1.", "ARTICULUS UNICUS."); a
// quaestiuncula's as core/margin_notes.ts makes it
const HEADINGS: [RegExp, Heading['kind']][] = [
  [/^INDEX\b/, 'end'],
  [/^PROLOGUS MAGISTRI\b/, 'prologue'],
  [/^(?:PR(?:Æ|AE)\s?F\s?A\s?T\s?I\s?O|PROLOGUS)\b/, 'proem'],
  [/^DIST[IN]*CT[IO]+\.?\s+[IVXLC1]+\b/, 'distinction'],
  [/^ARTI?C\w*\.?\s+(?:[IVXLC1]+|UNIC\w*)\.?$/, 'article'],
  [/^QU(?:Æ|AE)STIUNCULA \d+\.$/, 'quaestiuncula'],
];

// The longest a Text block read as a heading is (a SectionHeader block's
// read whatever its length: "DISTINCTIO II. DE MYSTERIO TRINITATIS")
const HEADING_LENGTH = 60;

const numeralOf = (heading: string): number | null => {
  const numeral = heading.match(/^\S+\.?\s+([IVXLC1]+|\d+)\b/);
  if (numeral === null) {
    return null;
  }
  else if (/^\d+$/.test(numeral[1]!) && numeral[1] !== '1') {
    return Number(numeral[1]);
  }
  else {
    // OCR's "1" for "I", and "IIII" for "III" ("XLIIII": XLIII)
    return romanValue(numeral[1]!.replace(/1/g, 'I').replace(/IIII/g, 'III'));
  }
};

// A block's heading, if it is one; none for a running head, footer or
// footnote
export const borgnetHeading = (block: { label: string, html: string }): Heading | undefined => {
  const text    = squash(strip_tags(block.html)).toUpperCase();
  const heading = ['PageHeader', 'PageFooter', 'Footnote'].includes(block.label) ? ''
    : block.label === 'SectionHeader' || text.length <= HEADING_LENGTH ? text : '';
  const found   = HEADINGS.find(([pattern]) => pattern.test(heading));

  if (found === undefined) {
    return undefined;
  }
  else if (found[1] === 'distinction' || found[1] === 'article' || found[1] === 'quaestiuncula') {
    const only = /\bUNIC/.test(heading);
    return { kind: found[1], only, read: only ? 1 : numeralOf(heading) };
  }
  else {
    return { kind: found[1] };
  }
};

// The next number after `current`: the numeral read when it's a little past
// it (a heading between missed), the same for a heading printed again
const numbered = (current: number | null, heading: { read: number | null, only: boolean }): number => {
  const next = (current ?? 0) + 1;
  const read = heading.read;

  if (heading.only) {
    return 1;
  }
  else if (read !== null && read > next && read <= next + 2) {
    return read;
  }
  else if (read !== null && read === current) {
    return current;
  }
  else {
    return next;
  }
};

const after = (state: State, heading: Heading): State => {
  if (state.section === 'end') {
    return state;
  }

  switch (heading.kind) {
  case 'end':
    return { ...START, section: 'end' };
  case 'proem':
    return { ...START, section: 'proem' };
  case 'prologue':
    return { ...START, section: 'prologue' };
  case 'distinction':
    // the volume's first as read
    return {
      section:       'text',
      distinction:   state.distinction === null ? heading.read ?? 1 : numbered(state.distinction, heading),
      article:       null,
      quaestiuncula: null,
    };
  case 'article':
    return state.distinction === null ? state : {
      ...state, article: numbered(state.article, heading), quaestiuncula: null,
    };
  case 'quaestiuncula':
    return state.distinction === null ? state : {
      ...state, article: state.article ?? 1, quaestiuncula: numbered(state.quaestiuncula, heading),
    };
  }
};

const placeOf = (book: number, s: State): CitationPart[] => {
  const of = (type: string, value: number | null): CitationPart[] => (
    value === null ? [] : [{ type, value }]
  );

  if (s.section === 'proem') {
    return [{ type: 'book', value: book }, { type: 'prologue', value: 1 }];
  }
  else if (s.section === 'prologue') {
    return [{ type: 'book', value: book }, { type: 'prologue', value: 2 }];
  }
  else if (s.section === 'text' && s.distinction !== null) {
    return [
      { type: 'book', value: book }, { type: 'distinction', value: s.distinction },
      ...of('article', s.article), ...of('quaestiuncula', s.quaestiuncula),
    ];
  }
  else {
    return [];
  }
};

// The text a page's place is read from: not its running heads, footers,
// footnotes, nor notes in its margins (narrow blocks)
const isText = (block: Page['blocks'][number], width: number): boolean => (
  (block.label === 'Text' || block.label === 'SectionHeader') && block.bbox[2] - block.bbox[0] > width * 0.15
);

// A running head's distinction and articles, as printed: "IN I SENTENT.
// DIST. XXV, H, ART. 3." -> 25, [3]; "DIST. I, A, ART. 1 ET 2." -> 1, [1, 2]
export const borgnetHeadPlace = (head: string): { distinction: number, articles: number[] } | undefined => {
  const text = squash(head).toUpperCase();
  const dist = text.match(/\bDIST\.?\s*([IVXLC1]+)\b/);
  const arts = text.match(/\bART\.?\s*(\d+(?:\s*(?:ET|-|,)\s*\d+)*)/);
  const at   = dist === null ? null : romanValue(dist[1]!.replace(/1/g, 'I').replace(/IIII/g, 'III'));

  return at === null ? undefined : {
    distinction: at,
    articles:    arts === null ? [] : arts[1]!.split(/\s*(?:ET|-|,)\s*/).map(Number),
  };
};

// The state at a page's beginning, a distinction or article begun there
// whose heading OCR missed: the next, as its running head names it, when the
// page has no heading of the kind
const fromHead = (state: State, page: Page): State => {
  const heads    = page.blocks.filter((b) => b.label === 'PageHeader');
  const printed  = heads.map((b) => borgnetHeadPlace(strip_tags(b.html))).find((h) => h !== undefined);
  const headings = page.blocks.map(borgnetHeading).filter((h) => h !== undefined).map((h) => h.kind);
  const next     = (n: number | null) => (n ?? 0) + 1;

  if (printed === undefined || state.section !== 'text' || state.distinction === null) {
    return state;
  }
  else if (printed.distinction === next(state.distinction) && !headings.includes('distinction')) {
    const begun = after(state, { kind: 'distinction', read: printed.distinction, only: false });
    return printed.articles[0] === 1 && !headings.includes('article')
      ? after(begun, { kind: 'article', read: 1, only: false })
      : begun;
  }
  else if (
    printed.distinction === state.distinction && printed.articles[0] === next(state.article)
    && !headings.includes('article')
  ) {
    return after(state, { kind: 'article', read: printed.articles[0]!, only: false });
  }
  else {
    return state;
  }
};

const key = (parts: CitationPart[]) => parts.map((p) => `${ p.type } ${ p.value }`).join(', ');

const valueOf = (parts: CitationPart[], type: string) => parts.find((p) => p.type === type)?.value;

// The places on the pages of a volume of book `book` (pages in order)
export const borgnetSentencesPlaces = (book: number, pages: Page[]): SentencesPlaces => {
  const rows: SentencesPlaces['rows']                   = [];
  const disagreements: SentencesPlaces['disagreements'] = [];
  let state                                             = START;

  for (const page of pages) {
    const width = Math.max(...page.blocks.map((b) => b.bbox[2]), 1);
    const here  = new Map<string, CitationPart[]>();
    state       = fromHead(state, page);
    const read  = () => {
      const place = placeOf(book, state);
      if (place.length > 0) {
        here.set(key(place), place);
      }
    };

    for (const block of page.blocks) {
      const heading = borgnetHeading(block);
      if (heading !== undefined) {
        state = after(state, heading);
      }
      else if (isText(block, width)) {
        read();
      }
    }
    // a page whose last heading has no text after it on the page is at it
    read();

    const places = [...here.values()];
    places.forEach((parts) => rows.push({ pageNumber: page.pageNumber, parts }));

    for (const head of page.blocks.filter((b) => b.label === 'PageHeader')) {
      const printed = borgnetHeadPlace(strip_tags(head.html));
      const agrees  = printed === undefined || places.some((parts) => (
        valueOf(parts, 'distinction') === printed.distinction
        && (printed.articles.length === 0 || printed.articles.includes(valueOf(parts, 'article') ?? -1))
      ));
      if (!agrees) {
        disagreements.push({
          pageNumber: page.pageNumber, head: squash(strip_tags(head.html)), places: places.map(key).join('; '),
        });
      }
    }
  }

  const names: PartName[] = [
    { parts: [{ type: 'book', value: book }, { type: 'prologue', value: 1 }], name: 'Prologus' },
    { parts: [{ type: 'book', value: book }, { type: 'prologue', value: 2 }], name: 'In Prologum Magistri Expositio' },
  ];
  return { rows, names, disagreements };
};
