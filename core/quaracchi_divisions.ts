// The places on the pages of St. Bonaventure's shorter works in the Quaracchi
// edition (see core/quaracchi_works.ts), as book_pages_to_citations has them:
// by the divisions each is cited by, outermost first: the Breviloquium by
// part and chapter ("Brevil. p. 5, c. 1"), the Itinerarium by chapter, the
// disputed questions by question and article, the collations by collation,
// the sermons by sermon; and a prologue (prologue 1), before them.
//
// The places are read from the headings, in order, which the editors print
// in capitals ("PARS QUINTA.", "CAP. I.", "QUAESTIO II.", "ARTICULUS I.",
// "COLLATIO XIII.", "SERMO IV."; the lists of chapters, "Pars I.", "Cap.
// II.", are not), each division numbered by counting (the one after the last,
// from 1 after its enclosing division begins), not by the numerals OCR reads,
// unless a little past it (a heading between missed). A page is at each
// place it has text of. Pure functions.
import { strip_tags, squash } from './book_pages.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page } from '../types.ts';
import { romanValue } from './quaracchi_sentences.ts';

export type DivisionType = 'part' | 'chapter' | 'question' | 'article' | 'collation' | 'sermon';

const ORDINALS = [
  'PRIMA', 'SECUNDA', 'TERTIA', 'QUARTA', 'QUINTA', 'SEXTA', 'SEPTIMA', 'OCTAVA', 'NONA', 'DECIMA',
];

// The numeral after a heading's word: Roman ("XIII", OCR's "1" for "I"), an
// ordinal ("QUINTA"), or "UNICUS"; [pattern, the heading's division]
const NUMERAL = String.raw`(?:[IVXLC1]+|${ ORDINALS.join('|') }|UNIC\w*)`;
// "CAP.", "CAPUT", "CAPITULUM" as OCR misspells it ("CAPITULEM", "CAPITULUX",
// "CAPITUUM"), but not "CAPITULA" (a list of them)
const CHAPTER                            = String.raw`CAP(?:UT|IT(?!ULA\b)[A-Z]{0,5})?`;
const HEADINGS: [RegExp, DivisionType][] = [
  [new RegExp(String.raw`^PARS\s+(${ NUMERAL })\b`), 'part'],
  // "CAPITULEM. V.", "CAPITULUM." (its numeral missed: counted)
  [new RegExp(String.raw`^${ CHAPTER }\.?\s*(${ NUMERAL })?\.?$|^${ CHAPTER }\.?\s*(${ NUMERAL })\b`), 'chapter'],
  [new RegExp(String.raw`^QU[AE]{0,2}[SE]?STIO\.?\s+(${ NUMERAL })\b`), 'question'],
  [new RegExp(String.raw`^ARTI?C\w*\.?\s+(${ NUMERAL })\b`), 'article'],
  [new RegExp(String.raw`^COLLATIO\.?\s+(${ NUMERAL })\b`), 'collation'],
  [new RegExp(String.raw`^SERMO\.?\s+(${ NUMERAL })\b`), 'sermon'],
];

// A heading begins the prologue, ends it, begins or ends a list of chapters
// (passed over), or begins an appendix of other versions ("ADDITAMENTUM I.",
// with chapters of their own: the work's divisions are over)
const PROLOGUE   = /^(?:INCIPIT\s+)?PROLOGUS\b/;
const END        = /^EXPLICIT\s+PROLOGUS\b/;
const APPENDIX   = /^ADDITAMENT/;
const LIST_BEGIN = /^INCIPIUNT\s+CAPITULA\b/;
const LIST_END   = /^EXPLICIUNT\s+CAPITULA\b/;

// The longest a heading is, but for a SectionHeader block's (read up to its
// subject: "CAP. I. De productione mundi")
const HEADING_LENGTH = 40;

type Heading =
  | { kind: 'prologue' | 'end' | 'list' | 'listEnd' | 'appendix' }
  | { kind: DivisionType, read: number | null, only: boolean };

const numeralValue = (numeral: string): number | null => {
  const ordinal = ORDINALS.indexOf(numeral);
  return ordinal >= 0 ? ordinal + 1 : romanValue(numeral.replace(/1/g, 'I'));
};

// A block's heading, if it is one, as printed (in capitals); none for a
// running head, footer or footnote
export const divisionHeading = (block: { label: string, html: string }): Heading | undefined => {
  // without the specks OCR reads in it ("COLLATIO· XXII."), nor brackets
  const text    = squash(strip_tags(block.html)).replace(/Æ/g, 'AE').replace(/Œ/g, 'OE').replace(/[·•'’‘`]/g, '')
    // in brackets ("(CAPITULUM II.)", the Rule's chapter, expounded)
    .replace(/^\((.*)\)$/, '$1');
  const heading = ['PageHeader', 'PageFooter', 'Footnote'].includes(block.label) ? ''
    : block.label === 'SectionHeader' || text.length <= HEADING_LENGTH ? text : '';
  const found   = HEADINGS.map(([p, kind]) => [heading.match(p), kind] as const).find(([m]) => m !== null);

  if (END.test(heading)) {
    return { kind: 'end' };
  }
  else if (APPENDIX.test(heading)) {
    return { kind: 'appendix' };
  }
  else if (PROLOGUE.test(heading)) {
    return { kind: 'prologue' };
  }
  else if (LIST_END.test(heading)) {
    return { kind: 'listEnd' };
  }
  else if (LIST_BEGIN.test(heading)) {
    return { kind: 'list' };
  }
  else if (found !== undefined) {
    const [m, kind] = found;
    const numeral   = m![1] ?? m![2];
    const only      = numeral !== undefined && /^UNIC/.test(numeral);
    return { kind, only, read: numeral === undefined ? null : only ? 1 : numeralValue(numeral) };
  }
  else {
    return undefined;
  }
};

type State = {
  // outside the work's places (before its first division, in a list of
  // chapters, in its appendix), in its prologue, or in its divisions
  section: 'none' | 'list' | 'appendix' | 'prologue' | 'divisions',
  // the number of each division being read, outermost first (levels)
  numbers: (number | null)[],
};

// The state after a heading, of a work divided by `levels`
const after = (levels: DivisionType[], state: State, heading: Heading): State => {
  const level = levels.indexOf(heading.kind as DivisionType);

  if (state.section === 'appendix' || heading.kind === 'appendix') {
    // to the end of the work
    return { section: 'appendix', numbers: levels.map(() => null) };
  }
  else if (heading.kind === 'prologue') {
    return { section: 'prologue', numbers: levels.map(() => null) };
  }
  else if (heading.kind === 'end' || heading.kind === 'listEnd') {
    return { section: 'none', numbers: levels.map(() => null) };
  }
  else if (heading.kind === 'list') {
    return { ...state, section: 'list' };
  }
  else if (level < 0 || !('read' in heading)) {
    // a division the work isn't cited by
    return state;
  }
  else if (state.section === 'list' && level > 0) {
    // the list's entries, until its first division's heading
    return state;
  }
  else {
    const current = state.numbers[level] ?? null;
    const counted = (current ?? 0) + 1;
    const read    = heading.read;
    // the numeral read when a little past the next (a heading missed), the
    // same numeral again a heading printed twice
    const number = heading.only ? 1
      : read !== null && read > counted && read <= counted + 2 ? read
        : read !== null && read === current ? current
          : counted;
    // a division before the first of its enclosing one's is in the first
    // ("QUAESTIO I." of a work in articles, its question heading missed)
    const outer = state.numbers.slice(0, level).map((n) => n ?? 1);
    return {
      section: 'divisions',
      numbers: [...outer, number, ...levels.slice(level + 1).map(() => null)],
    };
  }
};

// A state's place: its divisions read, up to the first not yet begun
const placeOf = (levels: DivisionType[], state: State): CitationPart[] => {
  if (state.section === 'prologue') {
    return [{ type: 'prologue', value: 1 }];
  }
  else if (state.section === 'divisions') {
    const begun = state.numbers.findIndex((n) => n === null);
    return levels.slice(0, begun < 0 ? levels.length : begun)
      .map((type, i) => ({ type, value: state.numbers[i]! }));
  }
  else {
    return [];
  }
};

// The chapter a page's running head names ("COMMENT. IN SAPIENTIAM C. VI.",
// "EXPOSITIO THRENORUM C. I.")
const headChapter = (page: Page): number | undefined => {
  const heads = page.blocks.filter((b) => b.label === 'PageHeader').map((b) => squash(strip_tags(b.html)));
  const m     = heads.map((h) => h.match(/\bC(?:AP)?\.\s*([IVXL]+)\.?$/)).find((x) => x !== null);
  return m === undefined || m === null ? undefined : romanValue(m[1]!) ?? undefined;
};

// The text a page's place is read from: not its running heads, footers,
// footnotes, nor notes in its margins (narrow blocks)
const isText = (block: Page['blocks'][number], width: number): boolean => (
  (block.label === 'Text' || block.label === 'SectionHeader') && block.bbox[2] - block.bbox[0] > width * 0.15
);

// The places on the pages of a work divided by `levels` (outermost first),
// in page order: each page's places, book_pages_to_citations rows
export const divisionPlaces = (
  levels: DivisionType[], pages: Page[],
): { pageNumber: number, parts: CitationPart[] }[] => {
  const rows: { pageNumber: number, parts: CitationPart[] }[] = [];
  let state: State                                            = { section: 'none', numbers: levels.map(() => null) };

  for (const page of pages) {
    const width = Math.max(...page.blocks.map((b) => b.bbox[2]), 1);
    const here  = new Map<string, CitationPart[]>();
    const level = levels.indexOf('chapter');
    const head  = level < 0 ? undefined : headChapter(page);
    const now   = level < 0 ? null : state.numbers[level] ?? null;
    // a chapter whose heading OCR missed, from the running head: the next one
    // there, on a page with no chapter heading of its own
    // (or the first, after a prologue)
    const begins = now === null ? head === 1 && state.section === 'prologue'
      : head === now + 1 && state.section === 'divisions';
    if (head !== undefined && begins && !page.blocks.some((b) => divisionHeading(b)?.kind === 'chapter')) {
      state = after(levels, state, { kind: 'chapter', only: false, read: head });
    }
    const read = () => {
      const place = placeOf(levels, state);
      if (place.length > 0) {
        here.set(place.map((p) => `${ p.type } ${ p.value }`).join(', '), place);
      }
    };

    for (const block of page.blocks) {
      const heading = divisionHeading(block);
      if (heading !== undefined) {
        state = after(levels, state, heading);
      }
      else if (isText(block, width)) {
        read();
      }
    }
    // a page whose last heading has no text after it is at it too
    read();

    here.forEach((parts) => rows.push({ pageNumber: page.pageNumber, parts }));
  }
  return rows;
};
