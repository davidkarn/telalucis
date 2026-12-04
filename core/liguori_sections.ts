// St. Alphonsus Liguori's Theologia Moralis (and the works printed with it:
// the Praxis Confessarii, the Examen Ordinandorum...) as sections rather than
// printed pages, as the Summa is stored by article (core/summa_thml.ts): a
// page of the book for each dubium, or each chapter without dubia, appendix
// or dissertation, read from surya's scans of whichever edition holds it
// (../latin_pdfs/230_De_Ligorio_Alphonsus: four editions' tomes; see
// core/liguori_works.ts), the editions' page numbers dropped. He's cited by
// book and the number of his paragraph ("lib. 6, n. 432"), which every
// edition prints alike at the start of each ("432. — Quaeritur..."): each
// section is placed by its book, treatise, chapter and dubium, and by each
// paragraph number it holds ([book 6, number 432]: see sectionPlaces).
//
// The scans' running heads and page numbers are dropped, and a paragraph
// broken by a page joined again (see textBlocks). The paragraph numbers, as
// OCR misreads them ("18" for 15, "80" for 50), are read again as the run
// they make (see repairedNumbers). Pure functions.
import { decode, squash } from './book_pages.ts';
import type { CitationPart } from './summa_thml.ts';
import type { Page, PageBlock } from '../types.ts';
import type { PartName } from './book_part_names.ts';

export type LiguoriScanBlock = {
  label: string, html: string, reading_order: number, bbox: number[],
};
export type LiguoriScan = { blocks: LiguoriScanBlock[], page: number };

// A block of the text in reading order, and the scan it was read from (its
// number in the volume, from 1)
export type TextBlock = { scan: number, label: PageBlock['label'], html: string, bbox: number[] };

// A section's text shorter than this, without a numbered paragraph, is a
// heading's (a chapter's summary), not a section of its own
const SHORT = 1500;

// A running head read as a heading: "34 LIB. III. TRACT. II. DE SECUNDO..."
const RUNNING_HEAD = /^(?:\d+\s+)?(?:LIB|CAP)\.\s|\s\d+$/i;

const DROPPED = new Set(['PageHeader', 'PageFooter', 'Picture', 'Figure', 'BlankPage', 'TableOfContents']);

const text = (html: string): string => squash(decode(html.replace(/<[^>]+>/g, ' ')));

// "<p>...</p>" -> "..."
const inner = (html: string): string => html.replace(/^\s*<p[^>]*>/, '').replace(/<\/p>\s*$/, '');

// A paragraph ends with its sentence, or a quotation's
const ENDED = /[.?!:»"”)]\s*$/;

// The text's blocks, in reading order, scan after scan: running heads, page
// numbers and pictures dropped; a Text block that begins a scan continuing
// the paragraph the last scan ended (the last didn't end a sentence, or this
// begins in lower case) joined to it ("ani-" "mae" made "animae")
export const textBlocks = (scans: { scan: number, page: LiguoriScan }[]): TextBlock[] => (
  scans.reduce<TextBlock[]>((blocks, { scan, page }) => {
    const kept = [...page.blocks]
      .sort((a, b) => a.reading_order - b.reading_order)
      .filter((b) => !DROPPED.has(b.label) && text(b.html).length > 0)
      .filter((b) => b.label !== 'SectionHeader' || !RUNNING_HEAD.test(text(b.html)));

    return kept.reduce<TextBlock[]>((all, b, k) => {
      const label: PageBlock['label'] = b.label === 'SectionHeader' || b.label === 'Footnote'
        ? b.label
        : 'Text';
      const last  = all.at(-1);
      const words = text(b.html);
      const joins = k === 0 && label === 'Text' && last !== undefined && last.label === 'Text'
        && (/^[a-zæœ»]/.test(words) || !ENDED.test(text(last.html)));

      if (joins) {
        const before = inner(last.html);
        const glue   = /-\s*$/.test(text(before)) ? '' : ' ';
        const joined = `<p>${ before.replace(/-\s*$/, '') }${ glue }${ inner(b.html) }</p>`;
        return [...all.slice(0, -1), { ...last, html: joined }];
      }
      else {
        return [...all, { scan, label, html: b.html, bbox: b.bbox }];
      }
    }, blocks);
  }, [])
);

// how many scans back a scan scanned again may be found
const RESCANNED = 16;

// A scan's long words: much the same when the same page was scanned twice,
// though OCR'd a little differently
const longWords = (page: LiguoriScan): Set<string> => new Set(
  page.blocks
    .filter((b) => b.label === 'Text' || b.label === 'SectionHeader')
    .flatMap((b) => text(b.html).toLowerCase().match(/\p{L}{7,}/gu) ?? []),
);

// the share of two scans' long words they must share to be the same page's
const SAME_PAGE = 0.6;
// a scan with fewer long words is too short to tell
const FEW_WORDS = 40;

const samePage = (a: Set<string>, b: Set<string>): boolean => {
  const shared = [...a].filter((w) => b.has(w)).length;
  return a.size >= FEW_WORDS && b.size >= FEW_WORDS && shared / Math.min(a.size, b.size) >= SAME_PAGE;
};

// The scans without a page scanned again (the volumes' PDFs repeat runs
// of pages): a scan with the words of one of the RESCANNED before it
export const withoutRescans = <S extends { page: LiguoriScan }>(scans: S[]): S[] => {
  const words = scans.map((s) => longWords(s.page));
  return scans.filter((_, i) => (
    !words.slice(Math.max(0, i - RESCANNED), i).some((before) => samePage(words[i]!, before))
  ));
};

const ORDINALS: Record<string, number> = {
  primus: 1, prima: 1, primum: 1, secundus: 2, secunda: 2, secundum: 2, tertius: 3, tertia: 3,
  tertium: 3, quartus: 4, quarta: 4, quartum: 4, quintus: 5, quinta: 5, quintum: 5, sextus: 6,
  sexta: 6, sextum: 6, septimus: 7, septima: 7, septimum: 7, octavus: 8, octava: 8, octavum: 8,
  nonus: 9, nona: 9, nonum: 9, decimus: 10, decima: 10, decimum: 10, unicus: 1, unica: 1,
  praeambulus: 0, præambulus: 0, unicum: 1,
};

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

export const romanValue = (r: string): number | null => (
  /^[ivxlc]+$/i.test(r)
    ? [...r.toLowerCase()].reduce((n, ch, k, all) => {
      const v = ROMAN[ch]!;
      return n + (v < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -v : v);
    }, 0)
    : null
);

// "SECUNDUS", "II", "2", "IV" (OCR's "1V", "Il") -> its number; null for none
const numberWord = (word: string): number | null => {
  const w = word.toLowerCase().replace(/[.,;:]+$/, '');
  if (ORDINALS[w] !== undefined) {
    return ORDINALS[w]!;
  }
  else if (/^\d{1,3}$/.test(w)) {
    return Number(w);
  }
  else {
    return romanValue(w.replace(/1/g, 'i').replace(/l(?=[iv])|(?<=i)l/g, 'i'));
  }
};

export type HeadingType = 'book' | 'treatise' | 'chapter' | 'dubium' | 'article' | 'appendix'
  | 'dissertation' | 'section' | 'index';

// What a heading begins: "LIBER PRIMUS. TRACTATUS PRIMUS. DE CONSCIENTIA."
// -> a book and treatise; "DUBIUM III." -> a dubium; "§ II. ..." a section;
// [] for a title ("Quid Conscientia, et quotuplex?")
export const headingParts = (heading: string): { type: HeadingType, value: number | null }[] => {
  const words = text(heading).replace(/[«»]/g, ' ');
  const found = (type: HeadingType, pattern: RegExp) => {
    const m = pattern.exec(words);
    return m === null ? [] : [{ type, value: m[1] === undefined ? null : numberWord(m[1]) }];
  };

  return [
    ...found('book', /^\s*LIBER\s+([A-ZÆ0-9]+)/i),
    ...found('treatise', /\bTRACTATUS(?:\s+(?!PRÆAMB|PRAEAMB)([A-ZÆ0-9]+)\.?)?/i)
      .filter(() => !/TRACTATUS\s+PR(?:Æ|AE)AMB/i.test(words)),
    ...found('chapter', /^\s*CAP(?:UT|ITULUM|\.)\s+([IVXL1]+|\d+|UNICUM|[A-Z]+(?:US|UM))\b/i),
    ...found('dubium', /^\s*DUB(?:IUM|\.)\s+([IVXL1]+|\d+|UNICUM)\b/i),
    ...found('article', /(?:^|\.\s*)ART(?:ICULUS|\.)\s+([IVXL1]+|\d+|UNICUS)\b/i),
    ...found('appendix', /^\s*APPENDIX(?:\s+([IVX]+)\b)?/i),
    ...found('dissertation', /^\s*DISSERTATIO\b()/i),
    ...found('section', /^\s*(?:§\s*([IVXL]+|\d+)|MORALE\s+SYSTEMA()|MONITUM()|COROLLARIUM\s+(\w+)|TRACTATUS\s+PR(?:Æ|AE)AMB\w*())/i),
    ...found('index', /^\s*INDEX\b()/i),
  ].filter((p) => p.type !== 'treatise' || /TRACTATUS/i.test(words));
};

// A paragraph's number as read: "136. — Quaeritur", "2. 2. — Conscientia"
// (its number read twice), "I. — DUPLEX" (the first, as I); undefined for a
// paragraph without one. A paragraph listing a chapter's numbers ("1. De
// Regula... — 2. De Conscientia...") is its summary, without one of its own.
// With `plain`, a number without the dash after it (the Praxis Confessarii's:
// "2. QUATUOR sunt Officia").
export const paragraphNumber = (html: string, plain = false): number | undefined => {
  const words = text(html);
  const m     = plain
    ? /^(\d{1,4})\s*[.,]\s+[A-ZÆŒÉa-zæœ]/.exec(words)
    : /^(\d{1,4}|[IVXL]{1,4})\s*[.,]\s*(?:\d{1,4}\s*\.\s*)?[—–-]/.exec(words);
  const many  = (words.match(/[—–-]\s*\d{1,4}\s*\.\s+[A-ZÆ]/g) ?? []).length >= 2;

  if (m === null || many) {
    return undefined;
  }
  else {
    return /^\d/.test(m[1]!) ? Number(m[1]) : (romanValue(m[1]!) ?? undefined);
  }
};

// The cost of a number that isn't the last plus one, and of a number that
// isn't the one read
const JUMP     = 3;
const BACK     = 8;
const MISREAD  = 2;
const KEPT_BEST = 12;
// A jump to a number that's a misreading of one just after the last (536
// read 836, again and again) costs this
const CONFUSED_JUMP = 20;
// how far after the last number a misread one may be
const NEAR = 20;

// Digits OCR takes for each other
const CONFUSED = new Set(['58', '85', '38', '83', '35', '53', '14', '41', '17', '71', '09', '90',
  '06', '60', '68', '86', '49', '94']);

// Whether `read` is a number shortly after `last` with digits misread
export const misreadNear = (read: number, last: number): boolean => (
  Array.from({ length: NEAR }, (_, k) => String(last + 1 + k)).some((near) => {
    const r = String(read);
    return r.length === near.length && r !== near
      && [...r].every((d, i) => d === near[i] || CONFUSED.has(d + near[i]));
  })
);

// Paragraph numbers as they run, from those read (undefined: none read):
// each the last plus one, but where the numbers read jump on together (a
// number missing in the book, or a paragraph read without one), the least
// costly run (a misread number costs MISREAD; a jump, JUMP; going back, BACK)
export const repairedNumbers = (reads: (number | undefined)[], first = 1): number[] => {
  type Path = { cost: number, numbers: number[] };
  const start: Path[] = [{ cost: 0, numbers: [] }];

  const paths = reads.reduce<Path[]>((before, read) => {
    const next = new Map<number, Path>();
    const offer = (value: number, path: Path, cost: number) => {
      const had = next.get(value);
      if (had === undefined || had.cost > path.cost + cost) {
        next.set(value, { cost: path.cost + cost, numbers: [...path.numbers, value] });
      }
    };

    for (const path of before) {
      const last = path.numbers.at(-1) ?? first - 1;
      offer(last + 1, path, read === undefined || read === last + 1 ? 0 : MISREAD);
      if (read !== undefined && read !== last + 1) {
        offer(read, path, read > last && !misreadNear(read, last) ? JUMP : CONFUSED_JUMP);
      }
    }
    return [...next.values()].sort((a, b) => a.cost - b.cost).slice(0, KEPT_BEST);
  }, start);

  return paths[0]?.numbers ?? [];
};

// How an edition prints its paragraph numbers: at the paragraph's start
// ("136. — Quaeritur"), or in its margin, which OCR reads into the lines
// (the 1822 edition's: "tenetur ad 979 » restitutionem", "<sup>80</sup> An
// autem" for 980, "98<sup>i</sup>" for 981)
export type Numbering = 'paragraph' | 'plain' | 'margin';

// The numbers in a paragraph that may be its margin's, in order: those
// ending a line (not a citation's: "n. 130"), beginning one, or raised
export const marginCandidates = (html: string): number[] => (
  html.split(/<br\s*\/?>|<\/?p[^>]*>/).flatMap((line) => {
    const raised = [...line.matchAll(/(\d{0,3})<sup>\s*(\d{1,4}|[il1I|])\s*<\/sup>/g)]
      .map((m) => Number(m[1]! + (/^\d+$/.test(m[2]!) ? m[2] : '1')));
    const words  = text(line.replace(/<sup>.*?<\/sup>/g, ' '));
    const ending = /(\S+)\s+(\d{2,4})\s*[»*]?\s*$/.exec(words);
    const begins = /^[»\s]*(\d{2,4})\s+[A-ZÆ«»]/.exec(words);
    return [
      ...(begins === null ? [] : [Number(begins[1])]),
      ...raised,
      ...(ending === null || /[.\d]$/.test(ending[1]!) ? [] : [Number(ending[2])]),
    ];
  })
);

// how far on from the last a margin's number may be; how many candidates
// on a number jumped to must be confirmed by the next after it
const MARGIN_NEAR    = 4;
const MARGIN_CONFIRM = 6;
// how far a confirmed jump may go
const MARGIN_JUMP    = 60;

// The margin numbers of paragraphs' candidates (see marginCandidates), from
// `first`: each the next after the last, or a little further (a margin's
// number missed), whole or its last digits ("80" for 980); or further on
// (the numbers jumping, or the run lost), when one of the next candidates is
// the number after it; the others not
export const marginNumbers = (candidates: number[][], first: number, last?: number): number[][] => {
  const until = last ?? Infinity;
  const flat  = candidates.flatMap((inBlock, block) => inBlock.map((read) => ({ block, read })));
  const near  = (read: number, last: number) => Array.from({ length: MARGIN_NEAR }, (_, k) => last + 1 + k)
    .find((n) => {
      const digits = String(read).length;
      return n === read || (digits >= 2 && digits < String(n).length && n % 10 ** digits === read);
    });
  const found: number[][] = candidates.map(() => []);
  let previous = first - 1;

  flat.forEach(({ block, read }, k) => {
    const next      = near(read, previous);
    const confirmed = read > previous && read - previous <= MARGIN_JUMP && flat.slice(k + 1, k + 1 + MARGIN_CONFIRM)
      .some((c) => near(c.read, read) !== undefined && c.read > read);
    if (next !== undefined && next <= until) {
      previous = next;
      found[block]!.push(next);
    }
    else if (confirmed && read <= until) {
      previous = read;
      found[block]!.push(read);
    }
  });
  return found;
};

// A section of the book: where it is (its book, treatise, chapter, dubium,
// or its appendix, dissertation, § among them), its title, its blocks, and
// the paragraph numbers it holds
export type Section = {
  book: number,
  treatise: number | null,
  chapter: number | null,
  dubium: number | null,
  article: number | null,
  other: { type: 'appendix' | 'dissertation' | 'section', value: number | null, name: string } | null,
  title: string,
  blocks: TextBlock[],
  numbers: number[],
  // the block each number is read in (its index in blocks)
  numberedBlocks: number[],
  // its part, of a section too long for one page (see splitLong)
  part?: number | null,
};

// The sections of a book's (or several books') text: cut where a treatise,
// chapter, dubium, appendix, dissertation or § begins (or a book, when the
// text goes on into the next; an index ends it), the headings that follow
// one its title. `book`: the book the text begins in, when it begins without
// its heading (a tome beginning in the middle of one); its treatise,
// chapter, dubium, and the number of its first paragraph (else 1), likewise in `from`.
// A section longer than this (in its html's characters) is split, at its
// numbered paragraphs, into parts of about PART_SIZE
const LONG      = 60000;
const PART_SIZE = 40000;

// A long section as parts of the same place, each beginning with a
// numbered paragraph (its title and headings with the first); a section
// without numbers is left whole
export const splitLong = (s: Section): Section[] => {
  const size     = (from: number, to: number) => s.blocks.slice(from, to).reduce((n, b) => n + b.html.length, 0);
  const numbered = new Set(s.numberedBlocks);

  if (size(0, s.blocks.length) <= LONG) {
    return [s];
  }
  else {
    // where each part begins: at the first numbered paragraph past
    // PART_SIZE, or the first paragraph past LONG; not leaving a last part
    // of less than a quarter of PART_SIZE
    const starts = s.blocks.reduce<number[]>((at, b, i) => {
      const grown = size(at.at(-1)!, i);
      const cut   = i > 0 && b.label === 'Text' && size(i, s.blocks.length) >= PART_SIZE / 4
        && ((numbered.has(i) && grown >= PART_SIZE) || grown >= LONG);
      return cut ? [...at, i] : at;
    }, [0]);
    return starts.map((start, k) => {
      const end  = starts[k + 1] ?? s.blocks.length;
      const mine = s.numbers.map((n, i) => ({ n, b: s.numberedBlocks[i]! })).filter(({ b }) => b >= start && b < end);
      return {
        ...s,
        part:           starts.length > 1 ? k + 1 : null,
        blocks:         s.blocks.slice(start, end),
        numbers:        mine.map(({ n }) => n),
        numberedBlocks: mine.map(({ b }) => b - start),
      };
    });
  }
};

const placeKey = (s: Omit<Section, 'blocks' | 'numbers' | 'title'>): string => JSON.stringify([
  s.book, s.treatise, s.chapter, s.dubium, s.article, s.other?.type ?? null, s.other?.value ?? null,
  s.other?.value === null ? s.other.name : null,
]);

export const sections = (
  blocks: TextBlock[],
  from: {
    book: number, treatise?: number | null, chapter?: number | null, dubium?: number | null,
    number?: number,
    // the number of its last paragraph, when known (no number read past it)
    last?: number, numbering?: Numbering,
  },
): Section[] => {
  type Building = Section & { reads: number[], marks: number[][], readAt: number[], markAt: number[] };

  const start = (s: Partial<Section> & { book: number }): Building => ({
    treatise: null, chapter: null, dubium: null, article: null, other: null, title: '', blocks: [], numbers: [],
    numberedBlocks: [], reads: [], marks: [], readAt: [], markAt: [], ...s,
  });

  const built: Building[] = [start({
    book: from.book, treatise: from.treatise ?? null, chapter: from.chapter ?? null, dubium: from.dubium ?? null,
  })];
  let ended = false;

  for (const block of blocks) {
    const current = built.at(-1)!;
    const parts   = block.label === 'SectionHeader' ? headingParts(block.html) : [];

    if (ended) {
      continue;
    }
    else if (parts.some((p) => p.type === 'index')) {
      ended = true;
    }
    else if (parts.length > 0) {
      const has    = (type: HeadingType) => parts.find((p) => p.type === type);
      const book   = has('book');
      const tract  = has('treatise');
      const chap   = has('chapter');
      const dub    = has('dubium');
      const art    = has('article');
      const other  = parts.find((p) => p.type === 'appendix' || p.type === 'dissertation' || p.type === 'section');
      // a section begun with no paragraph of its own but a chapter's summary
      // ("1. De Regula... — 2. De Conscientia...") goes on into the next
      const words  = current.blocks.reduce((n, b) => n + (b.label === 'SectionHeader' ? 0 : text(b.html).length), 0);
      const fresh  = current.reads.length > 0 || words > SHORT;
      const next   = start({
        book:     book?.value ?? current.book,
        treatise: tract !== undefined ? tract.value : book !== undefined ? null : current.treatise,
        chapter:  chap !== undefined ? chap.value : (book ?? tract) !== undefined ? null : current.chapter,
        dubium:   dub !== undefined ? dub.value : (book ?? tract ?? chap) !== undefined ? null : current.dubium,
        article:  art !== undefined ? art.value : (book ?? tract ?? chap ?? dub) !== undefined ? null : current.article,
        other:    other === undefined || (book ?? tract ?? chap ?? dub ?? art) !== undefined
          ? null
          : { type: other.type as 'appendix', value: other.value, name: text(block.html) },
        title:    '',
        blocks:   [block],
      });

      // (a heading repeated at a page's top: the same place again)
      const same = placeKey(next) === placeKey(current);

      if (same) {
        current.blocks.push(block);
      }
      else if (fresh) {
        built.push(next);
      }
      else {
        built[built.length - 1] = {
          ...next, title: current.title, blocks: [...current.blocks, block], reads: current.reads,
          marks: current.marks, readAt: current.readAt, markAt: current.markAt,
        };
      }
    }
    else if (block.label === 'SectionHeader' && !current.blocks.some((b) => b.label !== 'SectionHeader')) {
      current.title = squash(`${ current.title } ${ text(block.html) }`);
      current.blocks.push(block);
    }
    else {
      const margin = from.numbering === 'margin';
      const read   = block.label === 'Text' && !margin ? paragraphNumber(block.html, from.numbering === 'plain') : undefined;
      current.blocks.push(block);
      if (read !== undefined) {
        current.reads.push(read);
        current.readAt.push(current.blocks.length - 1);
      }
      if (block.label === 'Text' && margin) {
        current.marks.push(marginCandidates(block.html));
        current.markAt.push(current.blocks.length - 1);
      }
    }
  }

  // numbers run on through each book's sections, from its first
  const byBook = new Map<number, Building[]>();
  for (const s of built) {
    byBook.set(s.book, [...(byBook.get(s.book) ?? []), s]);
  }
  for (const inBook of byBook.values()) {
    const first = inBook[0]!.book === from.book ? (from.number ?? 1) : 1;
    if (from.numbering === 'margin') {
      const marked = marginNumbers(inBook.flatMap((s) => s.marks), first, inBook[0]!.book === from.book ? from.last : undefined);
      let at = 0;
      for (const s of inBook) {
        const mine = marked.slice(at, at + s.marks.length);
        s.numbers        = mine.flat();
        s.numberedBlocks = mine.flatMap((ns, k) => ns.map(() => s.markAt[k]!));
        at += s.marks.length;
      }
    }
    else {
      const numbers = repairedNumbers(inBook.flatMap((s) => s.reads), first);
      let at = 0;
      for (const s of inBook) {
        s.numbers        = numbers.slice(at, at + s.reads.length);
        s.numberedBlocks = s.readAt;
        at += s.reads.length;
      }
    }
  }

  return built
    .filter((s) => s.blocks.some((b) => b.label !== 'SectionHeader'))
    .map(({ reads: _r, marks: _m, readAt: _ra, markAt: _ma, ...s }) => s)
    .flatMap(splitLong);
};

const ROMANS = ['', 'I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX', 'X', 'XI', 'XII', 'XIII',
  'XIV', 'XV', 'XVI', 'XVII', 'XVIII', 'XIX', 'XX'];

const roman = (n: number): string => ROMANS[n] ?? String(n);

// A section's label: "Lib. VI, tr. 3, c. 2, dub. 1 (nn. 210–225)"
// (without its book, for a work not in books: byBook false)
export const sectionLabel = (s: Section, byBook = true): string => {
  const where = [
    ...(byBook ? [`Lib. ${ roman(s.book) }`] : []),
    ...(s.treatise === null ? [] : [s.treatise === 0 ? 'tr. praeamb.' : `tr. ${ s.treatise }`]),
    ...(s.chapter === null ? [] : [`c. ${ s.chapter }`]),
    ...(s.dubium === null ? [] : [`dub. ${ s.dubium }`]),
    ...(s.article === null ? [] : [`art. ${ s.article }`]),
    ...(s.other === null ? [] : [s.other.type === 'section' && s.other.value !== null
      ? `§ ${ s.other.value }`
      : s.other.name.replace(/\.$/, '').toLowerCase().replace(/^./, (c) => c.toUpperCase())]),
  ].join(', ');
  const first = s.numbers[0];
  const last  = s.numbers.at(-1);
  const nn    = first === undefined || last === undefined
    ? ''
    : first === last ? ` (n. ${ first })` : ` (nn. ${ first }–${ last })`;
  // (a work's introduction, before its first chapter: by its title)
  const named = where.length > 0 ? where : (s.title.replace(/\.$/, '') || 'Prooemium');
  const part  = s.part === undefined || s.part === null || s.part === 1 ? '' : `, pars ${ s.part }`;
  return named + part + nn;
};

// How a section is cited: by its book, treatise, chapter, dubium (as far as
// it has them), and by its book and each paragraph number it holds
export const sectionPlaces = (s: Section, byBook = true): CitationPart[][] => {
  const book: CitationPart[]  = byBook ? [{ type: 'book', value: s.book }] : [];
  const where: CitationPart[] = [
    ...book,
    ...(s.treatise === null ? [] : [{ type: 'treatise', value: s.treatise }]),
    ...(s.chapter === null ? [] : [{ type: 'chapter', value: s.chapter }]),
    ...(s.dubium === null ? [] : [{ type: 'dubium', value: s.dubium }]),
    ...(s.article === null ? [] : [{ type: 'article', value: s.article }]),
  ];
  return [
    ...(s.chapter === null ? [] : [where]),
    ...[...new Set(s.numbers)].map((n) => [...book, { type: 'position', value: n }]),
  ];
};

const MAX_NAMED_PARTS = 4;

// A work's sections as its book's pages (one a section, labelled by
// sectionLabel), how they're cited (sectionPlaces), and the names of its
// parts (each section's place, by its title: "Quid sit Juramentum?")
export const sectionPages = (
  all: Section[], byBook: boolean,
): { pages: Page[], places: { pageNumber: number, parts: CitationPart[] }[], names: PartName[] } => {
  const pages = all.map((s, i): Page => ({
    pageNumber:        i + 1,
    printedPageNumber: sectionLabel(s, byBook),
    blocks:            s.blocks.map((b) => ({
      bbox:      [b.bbox[0] ?? 0, b.bbox[1] ?? 0, b.bbox[2] ?? 0, b.bbox[3] ?? 0],
      label:     b.label,
      html:      b.html,
      citations: [],
    })),
  }));
  const places = all.flatMap((s, i) => sectionPlaces(s, byBook).map((parts) => ({ pageNumber: i + 1, parts })));
  const named  = new Map<string, PartName>();
  for (const s of all) {
    const where = sectionPlaces(s, byBook)[0];
    const title = s.title.replace(/\s*\.$/, '');
    // (a name has at most MAX_NAMED_PARTS parts: an article's place has five)
    if (where !== undefined && where.length <= MAX_NAMED_PARTS && s.chapter !== null && title.length > 0
      && !named.has(JSON.stringify(where))) {
      named.set(JSON.stringify(where), { parts: where, name: title });
    }
  }
  return { pages, places, names: [...named.values()] };
};
