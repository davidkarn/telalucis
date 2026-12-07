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

export type DivisionType = 'part' | 'chapter' | 'question' | 'article' | 'collation' | 'sermon'
  // St. Albert's Summae (core/albert_works.ts): "MEMBRUM II.", "PARTICULA I."
  | 'member' | 'particula'
  // his commentaries on Aristotle: "LIBER II", "TRACTATUS PRIMUS"
  | 'book' | 'treatise'
  // Suárez's (core/suarez_works.ts): "DISPUTATIO XXII.", "SECTIO III.",
  // "PROLEGOMENUM PRIMUM."
  | 'disputation' | 'section' | 'prolegomenon';

const ORDINALS = [
  'PRIMA', 'SECUNDA', 'TERTIA', 'QUARTA', 'QUINTA', 'SEXTA', 'SEPTIMA', 'OCTAVA', 'NONA', 'DECIMA',
];
// ("LIBER PRIMUS", "TRACTATUS SECUNDUS")
const MASCULINE = ORDINALS.map((o) => o.replace(/A$/, 'US'));
// ("CAPUT PRIMUM": Bellarmine's, core/bellarmine_works.ts)
const NEUTER    = ORDINALS.map((o) => o.replace(/A$/, 'UM'));

// The numeral after a heading's word: Roman ("XIII", OCR's "1" for "I"), an
// ordinal ("QUINTA"), or "UNICUS"; [pattern, the heading's division]
const NUMERAL = String.raw`(?:[IVXLC1]+|${ [...MASCULINE, ...NEUTER, ...ORDINALS].join('|') }|UNIC\w*)`;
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
  [new RegExp(String.raw`^MEMBRUM\.?\s+(${ NUMERAL })\b`), 'member'],
  // not "SUBPARTICULA"
  [new RegExp(String.raw`^PARTICULA\.?\s+(${ NUMERAL })\b`), 'particula'],
  // its numeral run into the work's title as OCR reads it ("LIBER IIDE
  // PRÆDICAMENTIS", "LIBER PRIMUSPOSTERIORUM"); not a word after it ("LIBER
  // VEGETABILIUM"), nor one without ("LIBERDE SEX PRINCIPIIS": a work of one)
  [new RegExp(String.raw`^LIBER\.?\s*(${ NUMERAL })(?![AEOUÆa-z])`), 'book'],
  // after the title run into it ("DE SOMNO ET VIGILIALIBER PRIMUS")
  [new RegExp(String.raw`^[A-ZÆŒ][A-ZÆŒ ,.]*LIBER\s*(${ NUMERAL })\b`), 'book'],
  // its numeral run into its title as OCR reads it ("TRACTATUS PRIMUSDE
  // NATURA"), but not a word after it ("TRACTATUS CONTRA")
  [new RegExp(String.raw`^TRACTATUS\.?\s+(${ NUMERAL })(?![AEOUÆa-z])`), 'treatise'],
  [new RegExp(String.raw`^DISPUTATIO\.?\s*(${ NUMERAL })(?![AEOUÆa-z])`), 'disputation'],
  [new RegExp(String.raw`^SECTIO\.?\s*(${ NUMERAL })(?![AEOUÆa-z])`), 'section'],
  [new RegExp(String.raw`^PROLEGOMEN\w*\.?\s*(${ NUMERAL })(?![AEOUÆa-z])`), 'prolegomenon'],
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

// A running head surya didn't label one ("LIBER II DE ANIMA, TRACT. IV",
// "LIBER I POLITICORUM, CAP. 3"), its page's number with it or not
const RUNNING_HEAD = /^LI[BJ]\w*\.?\s.*,\s*(?:TRACT|CAP)\.\s*(?:[IVXL]+|\d+)\.?(?:\s*\|?\s*\d+)?$/;

type Heading =
  | { kind: 'prologue' | 'end' | 'list' | 'listEnd' | 'appendix' }
  | { kind: DivisionType, read: number | null, only: boolean };

const numeralValue = (numeral: string): number | null => {
  const ordinal = Math.max(ORDINALS.indexOf(numeral), MASCULINE.indexOf(numeral), NEUTER.indexOf(numeral));
  // OCR's "1" for "I", and "IIII" for "III" ("XLIIII": XLIII)
  return ordinal >= 0 ? ordinal + 1 : romanValue(numeral.replace(/1/g, 'I').replace(/IIII/g, 'III'));
};

// A block's heading, if it is one, as printed (in capitals); none for a
// running head, footer or footnote
export const divisionHeading = (block: { label: string, html: string }): Heading | undefined => {
  // without the specks OCR reads in it ("COLLATIO· XXII."), nor brackets
  const text    = squash(strip_tags(block.html)).replace(/Æ/g, 'AE').replace(/Œ/g, 'OE').replace(/[·•'’‘`]/g, '')
    // without OCR's accents ("CAPÚT II.")
    .normalize('NFD').replace(/\p{M}/gu, '')
    // its word spaced out ("C A P U T XIII.")
    .replace(/^((?:[A-Z] ){3,}[A-Z])\b/, (spaced) => spaced.replace(/ /g, ''))
    // in brackets ("(CAPITULUM II.)", the Rule's chapter, expounded)
    .replace(/^\((.*)\)$/, '$1');
  const heading = ['PageHeader', 'PageFooter', 'Footnote'].includes(block.label) || RUNNING_HEAD.test(text) ? ''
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

// How a work's divisions are read: asRead, its first outermost division
// numbered as read (a volume beginning at "QUAESTIO LXVIII."); sparse, a
// division whose enclosing one has no heading left out of its place
// ("QUAESTIO XX." then "ARTICULUS I.", with no member: question 20,
// article 1), not taken to be in the first of it; indexes, a list of
// divisions ("ELENCHUS TRACTATUS QUARTI.", "INDEX DISPUTATIONUM ET
// SECTIONUM", "INDEX CAPITUM LIBRI SECUNDI": Suárez's) passed over, from its
// heading (or a running head naming it) to its page's end or the first
// heading of a division of a kind it doesn't list ("LIBER SECUNDUS." after
// the list of its chapters), its entries not taken for headings
export type DivisionOptions = { asRead?: boolean, sparse?: boolean, indexes?: boolean };

const ALL: DivisionType[]                           = [
  'part', 'chapter', 'question', 'article', 'collation', 'sermon', 'member', 'particula', 'book', 'treatise',
  'disputation', 'section', 'prolegomenon',
];
// A list's heading, and the kinds of division it lists
const INDEXES: [RegExp, DivisionType[]][]          = [
  [/^INDEX\s*CAPITUM\b/, ['chapter']],
  [/^(?:ELENCHUS|INDEX\s*(?:DISPUTATIONUM|SECTIONUM))\b/, ['disputation', 'section']],
  [/^INDEX\s*QU(?:Æ|AE)STIONUM\b/, ['question', 'article']],
  [/^INDEX\s*(?:TRACTATUUM|LIBRORUM)\b/, ALL],
];

const listOf = (block: Page['blocks'][number]): DivisionType[] | undefined => (
  ['SectionHeader', 'PageHeader'].includes(block.label)
    ? INDEXES.find(([p]) => p.test(squash(strip_tags(block.html))))?.[1]
    : undefined
);

// The state after a heading, of a work divided by `levels`
const after = (
  levels: DivisionType[], state: State, heading: Heading, options: DivisionOptions = {},
): State => {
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
    // same numeral again a heading printed twice, the one before when read
    // after it (a page's columns' headings out of order: "CAPUT XVI." then
    // "CAPUT XV.")
    const first  = options.asRead === true && level === 0 && current === null && read !== null;
    const number = heading.only ? 1
      : first ? read
      : read !== null && read > counted && read <= counted + 2 ? read
        : read !== null && read === current ? current
          : read !== null && current !== null && read === current - 1 ? read
            : counted;
    // a division before the first of its enclosing one's is in the first
    // ("QUAESTIO I." of a work in articles, its question heading missed)
    const outer = state.numbers.slice(0, level).map((n) => (options.sparse === true ? n : n ?? 1));
    return {
      section: 'divisions',
      numbers: [...outer, number, ...levels.slice(level + 1).map(() => null)],
    };
  }
};

// A state's place: its divisions read, up to the first not yet begun
const placeOf = (levels: DivisionType[], state: State, options: DivisionOptions = {}): CitationPart[] => {
  if (state.section === 'prologue') {
    return [{ type: 'prologue', value: 1 }];
  }
  else if (state.section === 'divisions' && options.sparse === true) {
    // those with headings, the others left out
    return levels.flatMap((type, i) => (state.numbers[i] === null ? [] : [{ type, value: state.numbers[i]! }]));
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
// "EXPOSITIO THRENORUM C. I.", "LIBER I POLITICORUM, CAP. 3")
const headChapter = (page: Page): number | undefined => {
  const heads = page.blocks.filter((b) => b.label === 'PageHeader').map((b) => squash(strip_tags(b.html)));
  const m     = heads.map((h) => h.match(/\bC(?:AP)?\.\s*([IVXL]+|\d+)\.?$/)).find((x) => x !== null);
  return m === undefined || m === null ? undefined
    : /^\d+$/.test(m[1]!) ? Number(m[1]) : romanValue(m[1]!) ?? undefined;
};

// The question a page's running head names, in figures ("IN I P. SUM. THEOL.
// TRACT. III, QUÆST. 15.", "SUMMA DE CREATURIS, TRACT. I, QUÆST. 2.")
const headQuestion = (page: Page): number | undefined => {
  const heads = page.blocks.filter((b) => b.label === 'PageHeader').map((b) => squash(strip_tags(b.html)));
  const m     = heads.map((h) => h.match(/\bQU(?:Æ|AE?)ST\.?,?\s*(\d+)\b/)).find((x) => x !== null);
  const n     = m === undefined || m === null ? undefined : Number(m[1]);
  // OCR's "4" for a hundred's "1" ("QUÆST. 416.": 116; no Summa has 200)
  return n !== undefined && n >= 400 && n < 500 ? n - 300 : n;
};

// The section a page's running head names ("DISPUTAT. I, SECT. II.", "SECT.
// III. AN PRÆSUMPTIO SIT ...": Suárez's)
const headSection = (page: Page): number | undefined => {
  const heads = page.blocks.filter((b) => b.label === 'PageHeader').map((b) => squash(strip_tags(b.html)));
  const m     = heads.map((h) => h.match(/\bSECT\.\s*([IVXL]+|\d+)\b/)).find((x) => x !== null);
  return m === undefined || m === null ? undefined
    : /^\d+$/.test(m[1]!) ? Number(m[1]) : romanValue(m[1]!) ?? undefined;
};

// The division a page's running head names, of the kind it's read for: a
// chapter, or (where there are no chapters) a question, or a section
const headDivision = (levels: DivisionType[], page: Page): { kind: DivisionType, read: number } | undefined => {
  const kind = levels.includes('chapter') ? 'chapter' : levels.includes('question') ? 'question'
    : levels.includes('section') ? 'section' : undefined;
  const read = kind === 'chapter' ? headChapter(page) : kind === 'question' ? headQuestion(page)
    : kind === 'section' ? headSection(page) : undefined;
  return kind === undefined || read === undefined ? undefined : { kind, read };
};

// The book and treatise a page's running head names ("LIBER II DE ANIMA,
// TRACT. IV", "LIB. XIII DE ANIMALIBUS, TRACT. I", "LIBER QUARTUS")
// (after an opusculum's number: "OPUSC. I, LIB. III. DE AUXILIIS", Suárez's)
const HEAD_BOOK = new RegExp(String.raw`^(?:OPUSC\.?\s*[IVX]+\s*[.,]\s*)?LI[BJ]\w*\.?\s+(${ NUMERAL })(?![A-Z])`);
// (and Suárez's disputation, "DISPUTAT. XXV. SECT. III.", "DISP. XXIV. DE
// EXCOMMUNICATIONE", and prolegomenon, "PROLEGOM. VI. DE SCRIPTIS")
type HeadDivisions = { book?: number, treatise?: number, disputation?: number, prolegomenon?: number };
const HEAD_PROLEGOMENON = new RegExp(String.raw`^PROLEGOM\w*\.?\s*(${ NUMERAL })(?![A-Z])`);
const headBookTreatise = (page: Page | undefined): HeadDivisions => {
  const heads    = (page?.blocks ?? []).filter((b) => b.label === 'PageHeader').map((b) => squash(strip_tags(b.html)));
  const book     = heads.map((h) => h.match(HEAD_BOOK)).find((m) => m !== null);
  const treatise = heads.map((h) => h.match(/\bTRACT\.\s*([IVXL]+)\b/)).find((m) => m !== null);
  const disputed = heads.map((h) => h.match(/^DISP\w*\.?,?\s*([IVXL]+)\b/)).find((m) => m !== null);
  const prolegom = heads.map((h) => h.match(HEAD_PROLEGOMENON)).find((m) => m !== null);
  const value    = (m: RegExpMatchArray | null | undefined) => (
    m === undefined || m === null ? undefined : numeralValue(m[1]!) ?? undefined
  );
  return {
    ...(value(book) === undefined ? {} : { book: value(book)! }),
    ...(value(treatise) === undefined ? {} : { treatise: value(treatise)! }),
    ...(value(disputed) === undefined ? {} : { disputation: value(disputed)! }),
    ...(value(prolegom) === undefined ? {} : { prolegomenon: value(prolegom)! }),
  };
};

// The state after the books and treatises (Suárez's disputations and
// prolegomena) a page's running head names that
// begin there, their headings missed (or run into the line before): the
// next one of each (or the first book, a volume's, read as it is), when the
// next page's running head names it too (a head misread names another)
const asHeadsBegin = (
  levels: DivisionType[], state: State, pages: Page[], i: number, options: DivisionOptions,
): State => {
  const page  = pages[i]!;
  const ahead = [pages[i + 1], pages[i + 2]].map(headBookTreatise);
  // the next page's head that names one of the kind
  const next  = (kind: keyof HeadDivisions) => ahead.find((h) => h[kind] !== undefined)?.[kind];
  const head  = headBookTreatise(page);

  return (['book', 'treatise', 'disputation', 'prolegomenon'] as const).reduce((s, kind) => {
    const level  = levels.indexOf(kind);
    const read   = head[kind];
    const now    = level < 0 ? null : s.numbers[level] ?? null;
    const first  = level === 0 && now === null && s.section === 'none' && options.asRead === true;
    const within = kind === 'treatise' && head.book !== undefined && levels.includes('book')
      ? s.numbers[levels.indexOf('book')] === head.book
      : true;
    const begins = read !== undefined && next(kind) === read && within
      && (first || (s.section === 'divisions' && read === (now ?? 0) + 1))
      && !page.blocks.some((b) => divisionHeading(b)?.kind === kind);
    return begins ? after(levels, s, { kind, only: false, read: read! }, options) : s;
  }, state);
};

// The text a page's place is read from: not its running heads, footers,
// footnotes, nor notes in its margins (narrow blocks)
const isText = (block: Page['blocks'][number], width: number): boolean => (
  (block.label === 'Text' || block.label === 'SectionHeader') && block.bbox[2] - block.bbox[0] > width * 0.15
);

// A heading read a little past the next of its kind ("QUAESTIO XXXVIII."
// after XXXVI), as the next, when the running head of its page or the one
// after names that (misprinted, or misread: else a heading between missed)
const asHeadsSay = (
  levels: DivisionType[], state: State, heading: Heading, near: (Page | undefined)[],
): Heading => {
  const level = levels.indexOf(heading.kind as DivisionType);
  const next  = level < 0 ? null : (state.numbers[level] ?? 0) + 1;
  const heads = near.flatMap((p) => (p === undefined ? [] : [headDivision(levels, p)]));
  const named = heads.some((h) => h?.kind === heading.kind && h.read === next);

  return 'read' in heading && heading.read !== null && next !== null && heading.read > next && named
    ? { ...heading, read: next }
    : heading;
};

// The places on the pages of a work divided by `levels` (outermost first),
// in page order: each page's places, book_pages_to_citations rows
export const divisionPlaces = (
  levels: DivisionType[], pages: Page[], options: DivisionOptions = {},
): { pageNumber: number, parts: CitationPart[] }[] => {
  const rows: { pageNumber: number, parts: CitationPart[] }[] = [];
  let state: State                                            = { section: 'none', numbers: levels.map(() => null) };

  for (const [i, page] of pages.entries()) {
    state       = asHeadsBegin(levels, state, pages, i, options);
    const width = Math.max(...page.blocks.map((b) => b.bbox[2]), 1);
    const here  = new Map<string, CitationPart[]>();
    const named = headDivision(levels, page);
    const head  = named?.read;
    const now   = named === undefined ? null : state.numbers[levels.indexOf(named.kind)] ?? null;
    // a chapter (or question) whose heading OCR missed, from the running
    // head: the next one there, on a page with no heading of its own of the
    // kind (or the first, after a prologue)
    const begins = now === null ? head === 1 && state.section === 'prologue'
      : head === now + 1 && state.section === 'divisions';
    if (named !== undefined && begins && !page.blocks.some((b) => divisionHeading(b)?.kind === named.kind)) {
      state = after(levels, state, { kind: named.kind, only: false, read: named.read }, options);
    }
    const read = () => {
      const place = placeOf(levels, state, options);
      if (place.length > 0) {
        here.set(place.map((p) => `${ p.type } ${ p.value }`).join(', '), place);
      }
    };

    // (the kinds a list of divisions being passed over lists: see
    // DivisionOptions)
    let listing: DivisionType[] | undefined = undefined;

    for (const block of page.blocks) {
      const heading = divisionHeading(block);
      const list    = options.indexes === true ? listOf(block) : undefined;
      listing       = list ?? (listing !== undefined && heading !== undefined && ALL.includes(heading.kind as DivisionType)
        && !listing.includes(heading.kind as DivisionType) ? undefined : listing);
      if (listing !== undefined) {
        continue;
      }
      else if (heading !== undefined) {
        state = after(levels, state, asHeadsSay(levels, state, heading, [page, pages[i + 1]]), options);
      }
      else if (isText(block, width)) {
        read();
      }
    }
    // a page whose last heading has no text after it is at it too
    if (listing === undefined) {
      read();
    }

    here.forEach((parts) => rows.push({ pageNumber: page.pageNumber, parts }));
  }
  return rows;
};
