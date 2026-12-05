// The Latin of Augustine's works in the Patrologia Latina (see
// core/patrologia_works.ts) set beside their English in the Nicene and
// Post-Nicene Fathers (npnf1..), section by section: each English page is one
// section of its work (a chapter, a numbered paragraph, a letter, a sermon, a
// psalm or a part of one, a tractate), named by its running heads ("Book I",
// "Chapter 3", "Section 2", "Letter LXI", "Sermon I" with "[LI. Ben.]",
// "Psalm XXXVII" with "Part 3", "Tractate X", "Homily 3"); the Latin is
// walked through its headings ("LIBER SECUNDUS", "CAPUT III. — ...",
// "EPISTOLA LXI", "SERMO LI", "IN PSALMUM XXXVI ENARRATIO", "TRACTATUS X")
// and numbered paragraphs ("2. Quoniam ..."), and the Latin blocks of each
// section are put beside the English page of the same one.
import type { PlacedBlock } from './parallel_alignment.ts';

// Where a block of text is in its work, as far as it's divided
export type Place = {
  book?: number, chapter?: number, section?: number, letter?: number, sermon?: number,
  psalm?: number, part?: number, tractate?: number,
};

// A Latin work, or a part of one, given as an English work's original: all of
// it, only one of its books (onlyBook: the English work is that book alone),
// or taken as one of the English work's books (asBook: two Latin works
// translated as one, in books)
export type LatinSource = { id: string, onlyBook?: number, asBook?: number };

export type AugustinePair = { english: string, latin: LatinSource[] };

const letters = [
  'pl-33-61-epistolarum-classis-prima-epistolae-quas-scripsit-nondum-epi',
  'pl-33-121-epistolarum-classis-ii-epistolae-quas-episcopus-ante-collati',
  'pl-33-471-epistolarum-classis-iii-epistolae-quas-scripsit-reliquo-vita',
  'pl-33-1025-epistolarum-classis-iv-epistolae-ipso-etiam-episcopo-scripta',
].map((id) => ({ id }));

const one = (english: string, latin: string): AugustinePair => ({ english, latin: [{ id: latin }] });

const MORALS = 'pl-32-1309-de-moribus-ecclesiae-catholicae-et-de-moribus-manichaeorum-l';

// The English works of Augustine with their Latin in the Patrologia Latina
export const AUGUSTINE_PAIRS: AugustinePair[] = [
  { english: 'npnf101-letters-of-st-augustin', latin: letters },
  one('npnf101-the-confessions', 'pl-32-659-confessionum-libri-xiii'),
  one('npnf102-city-of-god', 'pl-41-13-de-civitate-dei-libri-xxii'),
  one('npnf102-on-christian-doctrine', 'pl-34-15-de-doctrina-christiana-libri-iv'),
  one('npnf103-a-treatise-on-faith-and-the-creed', 'pl-40-181-de-fide-et-symbolo-liber-unus'),
  one('npnf103-against-lying', 'pl-40-517-contra-mendacium-liber-unus'),
  one('npnf103-concerning-faith-of-things-not-seen', 'pl-40-171-de-fide-rerum-quae-non-videntur-liber-unus'),
  one('npnf103-of-holy-virginity', 'pl-40-395-de-sancta-virginitate-liber-unus'),
  one('npnf103-of-the-work-of-monks', 'pl-40-547-de-opere-monachorum-liber-unus'),
  one('npnf103-on-care-to-be-had-for-the-dead', 'pl-40-591-de-cura-pro-mortuis-gerenda-liber-unus'),
  one('npnf103-on-continence', 'pl-40-349-de-continentia-liber-unus'),
  one('npnf103-on-lying', 'pl-40-487-de-mendacio-liber-unus'),
  one('npnf103-on-patience', 'pl-40-611-de-patientia-liber-unus'),
  one('npnf103-on-the-catechising-of-the-uninstructed', 'pl-40-309-de-catechizandis-rudibus-liber-unus'),
  one('npnf103-on-the-creed', 'pl-40-627-de-symbolo-ad-catechumenos-tractatus-iv'),
  one('npnf103-on-the-good-of-marriage', 'pl-40-373-de-bono-conjugali-liber-unus'),
  one('npnf103-on-the-good-of-widowhood', 'pl-40-429-de-bono-viduitatis-liber-unus'),
  one('npnf103-on-the-holy-trinity', 'pl-42-819-de-trinitate-libri-xv'),
  one('npnf103-on-the-profit-of-believing', 'pl-42-63-de-utilitate-credendi-ad-honoratum-liber-unus'),
  one('npnf103-the-enchiridion', 'pl-40-231-enchiridion-de-fide-spe-et-charitate-liber-unus'),
  one('npnf104-against-the-epistle-of-manich-us-called-fundamental',
    'pl-42-173-contra-epistolam-manichaei-quam-vocant-fundamenti-liber-unus'),
  one('npnf104-answer-to-the-letters-of-petilian-the-donatist', 'pl-43-245-contra-litteras-petiliani'),
  one('npnf104-concerning-the-nature-of-good-against-the-manich-ans',
    'pl-42-551-de-natura-boni-contra-manichaeos-liber-unus'),
  one('npnf104-on-baptism-against-the-donatists', 'pl-43-107-de-baptismo-contra-donatistas'),
  { english: 'npnf104-on-the-morals-of-the-catholic-church', latin: [{ id: MORALS, onlyBook: 1 }] },
  { english: 'npnf104-on-the-morals-of-the-manich-ans', latin: [{ id: MORALS, onlyBook: 2 }] },
  one('npnf104-on-two-souls-against-the-manich-ans', 'pl-42-95-de-duabus-animabus-contra-manichaeos-liber-unus'),
  one('npnf104-reply-to-faustus-the-manich-an', 'pl-42-207-contra-faustum-manichaeum-libri-xxiii'),
  one('npnf105-a-treatise-against-two-letters-of-the-pelagians',
    'pl-44-549-contra-duas-epistolas-pelagianorum-ad-bonifacium-libri-iv'),
  one('npnf105-a-treatise-concerning-man-s-perfection-in-righteousness',
    'pl-44-291-de-perfectione-justitiae-hominis-liber'),
  one('npnf105-a-treatise-on-nature-and-grace', 'pl-44-247-de-natura-et-gratia-liber-unus'),
  one('npnf105-a-treatise-on-rebuke-and-grace', 'pl-44-915-de-correptione-et-gratia-liber-unus'),
  one('npnf105-a-treatise-on-the-grace-of-christ-and-on-original-sin',
    'pl-44-359-de-gratia-christi-et-de-peccato-originali-libri-ii'),
  one('npnf105-a-treatise-on-the-merits-and-forgiveness-of-sins-and-on-the',
    'pl-44-109-de-peccatorum-meritis-et-remissione-libri-iii'),
  {
    english: 'npnf105-a-treatise-on-the-predestination-of-the-saints',
    latin:   [
      { id: 'pl-44-959-de-praedestinatione-sanctorum-liber', asBook: 1 },
      { id: 'pl-45-993-de-dono-perseverantiae-liber', asBook: 2 },
    ],
  },
  one('npnf105-a-treatise-on-the-soul-and-its-origin', 'pl-44-475-de-anima-et-ejus-origine-libri-iv'),
  one('npnf105-a-treatise-on-the-spirit-and-the-letter', 'pl-44-199-de-spiritu-et-littera-liber-unus'),
  one('npnf105-a-work-on-the-proceedings-of-pelagius', 'pl-44-319-de-gestis-pelagii-liber-unus'),
  one('npnf105-abstract', 'pl-44-881-de-gratia-et-libero-arbitrio-liber-unus'),
  one('npnf105-on-marriage-and-concupiscence', 'pl-44-415-de-nuptiis-et-concupiscentia-libri-ii'),
  { english: 'npnf105-two-letters-written-by-augustin-to-valentinus-and-the-monks', latin: letters },
  one('npnf106-our-lord-s-sermon-on-the-mount', 'pl-34-1229-de-sermone-domini-in-monte-libri-ii'),
  one('npnf106-sermons-on-selected-lessons-of-the-new-testament',
    'pl-38-23-sermonum-classis-prima-sermones-de-scripturis'),
  one('npnf106-the-harmony-of-the-gospels', 'pl-34-1041-de-consensu-evangelistarum-libri-iv'),
  one('npnf107-lectures-or-tractates-on-the-gospel-according-to-st-john',
    'pl-35-1379-in-joannis-evangelium-tractatus-cxxiv'),
  one('npnf107-ten-homilies-on-the-first-epistle-of-john', 'pl-35-1977-in-epistolam-joannis-ad-parthos-tractatus-x'),
  one('npnf107-two-books-of-soliloquies', 'pl-32-869-soliloquiorum-libri-ii'),
  one('npnf108-expositions-on-the-book-of-psalms', 'pl-36-69-enarrationes-in-psalmos-psalmi-i-lxxix'),
];

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100, d: 500, m: 1000 };

// "XLV" -> 45, OCR's "H" read for "II" and "l" or "1" for "I" taken as such;
// null for none
export const romanValue = (numeral: string): number | null => {
  const r = numeral.replace(/H/g, 'II').replace(/[l1]/g, 'I').toLowerCase();

  if (!/^[ivxlcdm]+$/.test(r)) {
    return null;
  }
  else {
    return [...r].reduce((n, ch, k, all) => {
      const v = ROMAN[ch]!;
      return n + (v < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -v : v);
    }, 0);
  }
};

const ORDINALS: Record<string, number> = {
  primus: 1, primum: 1, prima: 1, secundus: 2, secundum: 2, tertius: 3, tertium: 3, quartus: 4,
  quartum: 4, quintus: 5, quintum: 5, sextus: 6, sextum: 6, septimus: 7, septimum: 7, octavus: 8,
  octavum: 8, nonus: 9, nonum: 9, decimus: 10, decimum: 10, undecimus: 11, undecimum: 11,
  duodecimus: 12, duodecimum: 12, vicesimus: 20, vigesimus: 20, vicesimum: 20, vigesimum: 20,
  trigesimus: 30, tricesimus: 30, unus: 1, unicus: 1,
};

// "II", "PRIMUM", "DECIMUS TERTIUS", "12" -> its number; null for none
export const numberOf = (words: string): number | null => {
  const ws      = words.toLowerCase().replace(/[^a-z0-9 ]/g, ' ').trim().split(/\s+/).slice(0, 3);
  const ordinal = ws.map((w) => ORDINALS[w]).filter((n) => n !== undefined);
  const first   = ws[0] ?? '';

  if (ordinal.length > 0) {
    return ordinal.reduce((a, b) => a + b, 0);
  }
  else if (/^\d+$/.test(first)) {
    return Number(first);
  }
  else {
    return romanValue(first.toUpperCase());
  }
};

// A psalm by the English Bible's (Hebrew) numbers -> by Augustine's (the
// Septuagint's, the Vulgate's)
export const latinPsalm = (hebrew: number): number => {
  if (hebrew <= 8 || hebrew >= 148) {
    return hebrew;
  }
  else if (hebrew <= 10) {
    return 9;
  }
  else if (hebrew <= 113) {
    return hebrew - 1;
  }
  else if (hebrew <= 115) {
    return 113;
  }
  else if (hebrew === 116) {
    return 114;
  }
  else {
    return hebrew - 1;
  }
};

// An English page's running heads ("Book I", "Chapter 3") and text: its
// place; null for a page with none (a title page). A sermon's number is the
// Benedictine one its text gives ("[LI. Ben.]"); 0 when it gives none.
export const englishPlace = (heads: string[], text: string): Place | null => {
  const place: Place = {};
  let sermonHead = false;

  for (const head of heads) {
    const m = /^\s*(Book|Chapter|Section|Letter|Sermon|Psalm|Part|Tractate|Homily)\s+([0-9]+|[IVXLCDM]+)\b/i.exec(head);
    const n = m === null ? null : numberOf(m[2]!);

    if (m !== null && n !== null) {
      const kind = m[1]!.toLowerCase();
      if (kind === 'homily') {
        place.tractate = n;
      }
      else if (kind === 'psalm') {
        place.psalm = latinPsalm(n);
      }
      else if (kind === 'sermon') {
        const ben  = /\[\s*([IVXLCDM]+)\.?\s*Ben\.?\s*\]/.exec(text);
        const read = ben === null ? null : romanValue(ben[1]!);
        if (read !== null) {
          place.sermon = read;
        }
        // (else numbered after the sermon before: see englishPlaces)
        sermonHead = true;
      }
      else {
        place[kind as 'book' | 'chapter' | 'section' | 'letter' | 'part'] = n;
      }
    }
  }

  if (sermonHead && place.sermon === undefined) {
    place.sermon = 0;
  }
  return Object.keys(place).length === 0 ? null : place;
};

// The English pages' places, a sermon whose Benedictine number isn't given
// numbered after the one before it
export const englishPlaces = (pages: { heads: string[], text: string }[]): (Place | null)[] => {
  let sermon = 0;
  return pages.map((p) => {
    const place = englishPlace(p.heads, p.text);
    if (place?.sermon !== undefined) {
      sermon = place.sermon === 0 ? sermon + 1 : place.sermon;
      return { ...place, sermon };
    }
    else {
      return place;
    }
  });
};

// A number read in a heading, taken when it's the first or follows the one
// before closely enough (a reset to 1 too, where allowed); else the next one,
// it being misread
const following = (prev: number, read: number | null, jump: number, resets: boolean): number => {
  if (read !== null && read > prev && (prev === 0 || read <= prev + jump)) {
    return read;
  }
  else if (read === 1 && resets) {
    return 1;
  }
  else {
    return prev + 1;
  }
};

// A Latin block's place, whether it's a heading (which goes with the text
// after it), and the numbered paragraphs begun within it after its start
export type LatinPlace = { place: Place, heading: boolean, within: number[] };

// The indexes of the longest run of numbers rising in order (a longest
// increasing subsequence): numbers misread out of order fall out of it
export const risingRun = (ns: number[]): number[] => {
  const tails: number[] = [];
  const before = ns.map(() => -1);

  ns.forEach((n, i) => {
    let lo = 0, hi = tails.length;
    while (lo < hi) {
      const mid = (lo + hi) >> 1;
      if (ns[tails[mid]!]! < n) {
        lo = mid + 1;
      }
      else {
        hi = mid;
      }
    }
    before[i] = lo > 0 ? tails[lo - 1]! : -1;
    tails[lo] = i;
  });

  const run: number[] = [];
  for (let i = tails.at(-1) ?? -1; i >= 0; i = before[i]!) {
    run.unshift(i);
  }
  return run;
};

type Headed = 'chapter' | 'letter' | 'sermon' | 'psalm' | 'tractate';

// The numbers of the headings of each kind, in each run of them numbered
// from 1 (a book's chapters): those of the longest run of numbers read rising
// in order as read, the others (misread, or not read) the number after the
// one before them
const resolved = (heads: { kind: Headed, read: number | null, run: number }[]): number[] => {
  const numbers = heads.map(() => 0);
  const runs    = [...new Set(heads.map((h) => `${ h.kind } ${ h.run }`))];

  for (const run of runs) {
    const ofKind = heads.map((h, i) => ({ ...h, i })).filter((h) => `${ h.kind } ${ h.run }` === run);
    const read   = ofKind.filter((h) => h.read !== null);
    const rising = new Set(risingRun(read.map((h) => h.read!)).map((j) => read[j]!.i));
    let before   = 0;

    for (const h of ofKind) {
      numbers[h.i] = rising.has(h.i) ? h.read! : before + 1;
      before       = numbers[h.i]!;
    }
  }
  return numbers;
};

// A numbered paragraph's number read: in a block, at its start or within it,
// in a stretch of the work numbered on its own (a book, a letter, a sermon)
type Numbered = { block: number, n: number, within: boolean, stretch: number };

// The places of a Latin work's blocks of text, in order, as its headings and
// numbered paragraphs divide it: the paragraphs' numbers those in the longest
// run rising in order in each book (or letter, sermon...), others misread
export const latinPlaces = (texts: string[]): LatinPlace[] => {
  const at: Place = {};
  const numbered: Numbered[] = [];
  let book = 0, stretch = 0, inPsalms = false;
  // chapters numbered from 1 again: in each book (letter, sermon...), or
  // after a first chapter
  let chapters = 0, chaptered = false;
  // the numbers read in the headings of letters, sermons, psalms and
  // tractates, a heading's place given its index among them till they're
  // resolved (see resolved)
  const heads: { kind: Headed, read: number | null, run: number }[] = [];
  const headed = (kind: Headed, read: number | null): number => {
    if (kind !== 'chapter') {
      chapters++;
      chaptered = false;
    }
    return heads.push({ kind, read, run: kind === 'chapter' ? chapters : 0 }) - 1;
  };

  const places = texts.map((raw, block) => {
    const text  = raw.replace(/\s+/g, ' ').trim();
    const short = text.length < 120;
    let heading = false;
    let start: number | null = null;
    let m: RegExpExecArray | null;

    if (short && (m = /^LIBER\s+([A-Z0-9 ]{1,40})/.exec(text)) !== null) {
      book       = following(book, numberOf(m[1]!), 2, false);
      chapters++;
      chaptered  = false;
      at.book    = book;
      delete at.chapter;
      heading    = true;
      stretch++;
    }
    else if ((m = /^C[AÀÁ]P(?:UT|\.)\s*\.?\s*(PRIMUM|[IVXLCDMHl1]+\b|\d+)/.exec(text)) !== null) {
      const read = numberOf(m[1]!);
      if (read === 1 && chaptered) {
        chapters++;
      }
      chaptered  = true;
      at.chapter = headed('chapter', read);
      // (a heading going with the text after it only when it has little of
      // its own: a chapter's title, not its text too)
      heading    = text.length < 200;
      // its first numbered paragraph's number after it ("CAPUT II. — 4. ...")
      const n = /^[^—–]{0,40}[—–]+\s*(\d{1,3})\b/.exec(text);
      start   = n === null ? null : Number(n[1]);
    }
    else if (short && (m = /^EPISTOLA\s+([IVXLCDMH]+)/.exec(text)) !== null) {
      at.letter  = headed('letter', romanValue(m[1]!));
      heading    = true;
      stretch++;
    }
    else if (short && (m = /^IN\s+PSALM\w*\s+(?:ALTERUM\s+)?([IVXLCDMH]+)/.exec(text)) !== null) {
      inPsalms   = true;
      at.psalm   = headed('psalm', romanValue(m[1]!));
      at.part    = 1;
      heading    = true;
      stretch++;
    }
    else if (short && inPsalms && (m = /^(?:SERMO|ENARRATIO)\s+([IVXLCDMH]+|PRIMUS)\b/.exec(text)) !== null) {
      at.part    = following((at.part ?? 1) - 1, numberOf(m[1]!), 2, true);
      heading    = true;
      stretch++;
    }
    else if (short && (m = /^SERMO\s+(PRIMUS|[IVXLCDMH]+\b|\d+)/.exec(text)) !== null) {
      at.sermon  = headed('sermon', numberOf(m[1]!));
      heading    = true;
      stretch++;
    }
    else if (short && (m = /^TRACTATUS\s+(PRIMUS|[IVXLCDMH]+\b|\d+)/.exec(text)) !== null) {
      at.tractate = headed('tractate', numberOf(m[1]!));
      heading     = true;
      stretch++;
    }
    else if ((m = /^(\d{1,3})\s?[.,]\s+\S/.exec(text)) !== null) {
      start = Number(m[1]);
    }

    if (start !== null) {
      numbered.push({ block, n: start, within: false, stretch });
    }
    for (const w of text.slice(1).matchAll(/[.!?:;»"]\s+(\d{1,3})\s?\.\s+[A-ZÆŒ«"(]/g)) {
      numbered.push({ block, n: Number(w[1]), within: true, stretch });
    }
    return { place: { ...at }, heading, stretch };
  });

  // the numbers kept: each stretch's longest run rising in order
  const kept = new Set<Numbered>();
  for (let s = 0; s <= stretch; s++) {
    const inStretch = numbered.filter((x) => x.stretch === s);
    risingRun(inStretch.map((x) => x.n)).forEach((i) => kept.add(inStretch[i]!));
  }

  const byBlock = new Map<number, Numbered[]>();
  numbered.filter((x) => kept.has(x)).forEach((x) => byBlock.set(x.block, [...(byBlock.get(x.block) ?? []), x]));

  const numbers = resolved(heads);
  const books   = places.some((p) => (p.place.book ?? 0) > 1);
  let section: number | undefined;
  let last = -1;
  return places.map((p, block) => {
    if (p.stretch !== last) {
      section = undefined;
      last    = p.stretch;
    }
    const here   = byBlock.get(block) ?? [];
    const begun  = here.find((x) => !x.within);
    section      = begun === undefined ? section : begun.n;
    // (the first book, its heading missed, when the others have theirs)
    const inBook = p.place.book === undefined && books && p.place.chapter !== undefined
      ? { ...p.place, book: 1 }
      : p.place;
    const headedAt = Object.fromEntries((['chapter', 'letter', 'sermon', 'psalm', 'tractate'] as const)
      .filter((k) => inBook[k] !== undefined).map((k) => [k, numbers[inBook[k]!]!]));
    const place    = section === undefined ? { ...inBook, ...headedAt } : { ...inBook, ...headedAt, section };
    const within = here.filter((x) => x.within).map((x) => x.n);
    section      = within.at(-1) ?? section;
    return { place, heading: p.heading, within };
  });
};

// How an English page's place is looked for among the Latin's
export type Scheme =
  'book-chapter' | 'book-section' | 'book-intro' | 'book' | 'chapter' | 'section' | 'letter' | 'sermon' | 'psalm'
  | 'psalm-part' | 'tractate';

// A place's key in a scheme; null when it has none there
export const keyOf = (scheme: Scheme, p: Place): string | null => {
  switch (scheme) {
    case 'book-chapter': return p.book !== undefined && p.chapter !== undefined ? `b${ p.book }c${ p.chapter }` : null;
    case 'book-section': return p.book !== undefined && p.section !== undefined ? `b${ p.book }s${ p.section }` : null;
    case 'book-intro':   return p.book !== undefined && p.chapter === undefined ? `b${ p.book }` : null;
    case 'book':         return p.book === undefined ? null : `b${ p.book }`;
    case 'chapter':      return p.chapter === undefined ? null : `c${ p.chapter }`;
    case 'section':      return p.section === undefined ? null : `s${ p.section }`;
    case 'letter':       return p.letter === undefined ? null : `l${ p.letter }`;
    case 'sermon':       return p.sermon === undefined ? null : `r${ p.sermon }`;
    case 'psalm':        return p.psalm === undefined ? null : `p${ p.psalm }`;
    case 'psalm-part':   return p.psalm !== undefined && p.part !== undefined ? `p${ p.psalm }q${ p.part }` : null;
    case 'tractate':     return p.tractate === undefined ? null : `t${ p.tractate }`;
  }
};

// The scheme an English page is looked for by; a page of a chapter by
// `chapters` (its work's chapters may be the Latin's chapters or its numbered
// paragraphs); one of a book alone by the book's opening, when the work's
// other pages are its chapters
export const schemeOf = (p: Place, chapters: 'chapter' | 'section', inChapters: boolean): Scheme | null => {
  if (p.letter !== undefined) {
    return 'letter';
  }
  else if (p.sermon !== undefined) {
    return 'sermon';
  }
  else if (p.psalm !== undefined) {
    return p.part === undefined ? 'psalm' : 'psalm-part';
  }
  else if (p.tractate !== undefined) {
    return 'tractate';
  }
  else if (p.book !== undefined && p.chapter !== undefined) {
    return chapters === 'chapter' ? 'book-chapter' : 'book-section';
  }
  else if (p.book !== undefined) {
    return inChapters ? 'book-intro' : 'book';
  }
  else if (p.section !== undefined) {
    return 'section';
  }
  else if (p.chapter !== undefined) {
    return chapters;
  }
  else {
    return null;
  }
};

// The Latin blocks of each key of a scheme, by their indexes; a heading going
// with the text after it
export const latinGroups = (places: LatinPlace[], scheme: Scheme): Map<string, number[]> => {
  const keys = places.map((p) => keyOf(scheme, p.place));
  for (let i = keys.length - 2; i >= 0; i--) {
    // (a heading that doesn't begin a section of its own here)
    if (places[i]!.heading && keys[i + 1] !== keys[i] && (i === 0 || keys[i - 1] === keys[i])) {
      keys[i] = keys[i + 1]!;
    }
  }

  const groups = new Map<string, number[]>();
  const add    = (k: string, i: number) => groups.set(k, [...(groups.get(k) ?? []), i]);
  keys.forEach((k, i) => {
    if (k !== null) {
      add(k, i);
    }
    // (beside the paragraphs begun within it too)
    places[i]!.within.forEach((section) => {
      const also = keyOf(scheme, { ...places[i]!.place, section });
      if (also !== null && also !== k && (scheme === 'section' || scheme === 'book-section')) {
        add(also, i);
      }
    });
  });
  return groups;
};

// An English page: its number, its place, and the positions of its blocks of
// text (the Latin stands beside them all)
export type EnglishPage = { pageNumber: number, place: Place | null, from: number, to: number };

export type Alignment = { placed: PlacedBlock[], pages: number, keyed: number, latinUsed: number };

// The Latin blocks put beside the English pages of the same sections; the
// English work's pages of chapters alone matched by the Latin's chapters or
// numbered paragraphs, whichever finds more of them
export const alignSections = (english: EnglishPage[], latin: { place: LatinPlace, html: string }[]): Alignment => {
  const places     = latin.map((l) => l.place);
  const inChapters = english.some((e) => e.place?.book !== undefined && e.place.chapter !== undefined);
  const attempt    = (chapters: 'chapter' | 'section'): Alignment => {
    const groups  = new Map<Scheme, Map<string, number[]>>();
    const groupOf = (s: Scheme) => {
      if (!groups.has(s)) {
        groups.set(s, latinGroups(places, s));
      }
      return groups.get(s)!;
    };
    const placed: PlacedBlock[] = [];
    const used  = new Set<number>();
    let pages = 0, keyed = 0;

    for (const page of english) {
      const scheme = page.place === null ? null : schemeOf(page.place, chapters, inChapters);
      // (its chapter taken as a numbered paragraph, when looked for as one)
      const place  = page.place !== null && page.place.section === undefined
        && (scheme === 'section' || scheme === 'book-section')
        ? { ...page.place, section: page.place.chapter! }
        : page.place;
      const key    = scheme === null ? null : keyOf(scheme, place!);
      const found  = scheme === null || key === null ? [] : groupOf(scheme).get(key) ?? [];

      keyed += key === null ? 0 : 1;
      pages += found.length > 0 ? 1 : 0;
      found.forEach((i, position) => {
        used.add(i);
        placed.push({
          pageNumber: page.pageNumber, position, html: latin[i]!.html, fromPosition: page.from, toPosition: page.to,
        });
      });
    }

    return { placed, pages, keyed, latinUsed: used.size };
  };

  const byChapters = attempt('chapter');
  const bySections = attempt('section');
  return bySections.pages > byChapters.pages ? bySections : byChapters;
};
