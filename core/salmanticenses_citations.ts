// Linking citations of the Salmanticenses' Cursus Theologicus to it as held
// (see core/salmanticenses_works.ts), by the places its pages are given
// (see core/salmanticenses_pages.ts): by treatise, disputation, dubium (or
// chapter) and paragraph ("Salmanticenses, tr. 22, disp. 8, dub. 1, n. 8",
// "Salmant. Scholast. tr. 13. d. 10. n. 193", "Salmanticenses, De Spe
// theol., disp. 1, dub. 3, n. 51", "Carmelitani tractatu de Trinitate,
// disp. xv, dub. iv"), the treatise by its title where one is given (the
// first editions numbered them otherwise: "tract. VI de Angelis"), or by
// Palmé's tome and page ("Cursus Theologicus (Paris, 1878), V, 309").
//
// Not theirs: their Cursus Theologiae Moralis, cited by treatise, chapter
// and point ("Salm. de Leg. c. 3. n. 64", "de matr. c. 10. dub. 2", "Mor.
// tr. 20. cap. 14"; where one names both, "Salm. Schol. tr. 13. D. 13. Dub.
// 1. et Mor. tr. 20. cap. 14.", what follows "Mor." is left), Liguori's "d."
// being "dicto" ("Salm. d. c. 3. n. 52"); the Complutenses' (the
// Carmelites of Alcalá's) Cursus Philosophicus, by disputation and question
// ("Carmelitani hic disp. XX, quæst. II"); and books printed at Salamanca
// ("Salmant. 1611"). Pure functions; core/citation_relinking.ts links them.
import type { CitationPart } from './summa_thml.ts';
import { SALMANTICENSES_ID } from './salmanticenses_works.ts';

type Cited = { author: string, title: string, location: string, raw: string };

// The Salmanticenses ("Salmanticenses", "Salmant.", "Salm.", OCR's "Sahm.",
// "Salmaticenses", "Carmelitani")
export const SALMANTICENSES_AUTHOR = /\bsal?h?m(?:ant\w*|atic\w*)?\b\.?|\bcarmelit|\bcarm\./i;

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const value = (n: string): number | undefined => {
  const w = n.toLowerCase().replace(/\.$/, '');
  if (/^\d+$/.test(w)) {
    return Number(w);
  }
  else if (/^unic/.test(w)) {
    return 1;
  }
  else if (/^[ivxlc]+$/.test(w)) {
    return [...w].reduce((sum, ch, k, all) => {
      const v = ROMAN[ch]!;
      return sum + (v < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -v : v);
    }, 0);
  }
  else {
    return undefined;
  }
};

const N = String.raw`([ivxlc]{1,9}|\d{1,3})`;

const find = (pattern: RegExp, text: string): number | undefined => {
  const m = pattern.exec(text);
  return m === null ? undefined : value(m[1]!);
};

// The treatises as their titles are cited, abbreviated too ("De Incarn.",
// "De. Car.", "De Euch. sacr."), the commonest first
const TITLES: { treatise: number, pattern: RegExp }[] = [
  { treatise: 1, pattern: /individua/i },
  { treatise: 2, pattern: /de\s+visione/i },
  { treatise: 3, pattern: /de\s+scientia\s+dei/i },
  { treatise: 4, pattern: /de\s+voluntate\s+dei/i },
  { treatise: 5, pattern: /pr(?:ae|æ|e)destin/i },
  { treatise: 6, pattern: /trinit/i },
  { treatise: 7, pattern: /de\s+angel/i },
  { treatise: 8, pattern: /de\s+ultimo\s+fine/i },
  { treatise: 9, pattern: /de\s+beatitud/i },
  { treatise: 10, pattern: /de\s+voluntari/i },
  { treatise: 13, pattern: /de\s+vitiis|de\s+peccatis/i },
  { treatise: 14, pattern: /de\s+gratia/i },
  { treatise: 15, pattern: /de\s+justific/i },
  { treatise: 16, pattern: /de\s+merit/i },
  { treatise: 17, pattern: /de\s+fide\b/i },
  { treatise: 18, pattern: /de\s+spe\b/i },
  { treatise: 19, pattern: /de\.?\s+(?:charit|carit|car\.)/i },
  { treatise: 20, pattern: /statu\s+relig/i },
  { treatise: 21, pattern: /de\s+incarn/i },
  { treatise: 22, pattern: /sacram\w*\s+in\s+comm/i },
  { treatise: 23, pattern: /eucharist|de\s+euch/i },
  { treatise: 24, pattern: /de\s+p(?:oe|œ|æ|ae|e)nit/i },
];

// Where a citation goes on to the Moralis: "et Mor. tr. 20"
const MORALIS_NAMED = /\bmor(?:al\w*)?\b\.?\s*(?:tr|tract|de\b)/i;

// Where a book was printed at Salamanca ("Salmant. 1611", "Salmanticae,
// 1585"): not theirs
const PRINTED = /\bsalmant\w*\.?\s*,?\s*1[5-7]\d\d\b/gi;

// Their part of a citation's raw text: from where it names them to the next
// semicolon (not another's after them: "Salmanticenses, Tr. VIII, Disp. IV;
// Gonet, De Vitiis et Peccatis"), up to where it goes on to the Moralis
const rawOf = (c: Cited): string => {
  const raw  = c.raw.replace(PRINTED, ' ');
  const at   = raw.search(SALMANTICENSES_AUTHOR);
  const from = at < 0 ? raw : raw.slice(at);
  const end  = from.indexOf(';');
  const part = end < 0 ? from : from.slice(0, end);
  const mor  = part.search(MORALIS_NAMED);
  return mor < 0 ? part : part.slice(0, mor);
};

// The text of a citation of the Cursus Theologicus: their part of its raw
// text, and its location (not where the raw text names the Moralis too:
// the location runs both together)
const textOf = (c: Cited): string => (
  MORALIS_NAMED.test(c.raw) ? rawOf(c) : `${ rawOf(c) } ; ${ c.location }`
);

const titled = (text: string): number | undefined => TITLES.find((t) => t.pattern.test(text))?.treatise;

// a disputation: "disp. 8", "Disputatio II", "disput. vi", or "d. 10" (not
// Liguori's "d. c.", "d. n.": "dicto")
const DISPUTATION = new RegExp(String.raw`\b(?:disp|disput\w*)\.?\s*${ N }\b|\bd\.\s*(\d{1,3}|[ivxl]{1,6})\b`, 'i');

const TREATISE = new RegExp(String.raw`\btr(?:ac|act\w*)?\.?\s*${ N }\b`, 'i');

// The Moralis's treatises and divisions
const MORAL = /\bmor(?:al\w*)?\b|de\s+(?:matr|leg(?:\b|ib)|rest|contr|cens|just(?!if)|hor\w*\s+can|sacrif|bapt|praec|jur)|\bpunct|\bapud\b/i;

// The Complutenses' Cursus Philosophicus: a disputation and its question,
// or a book of Aristotle's
const PHILOSOPHY = new RegExp(String.raw`\b(?:disp|disput)\w*\.?\s*${ N }\b[^;]{0,20}?\b(?:q|qu|quæ|quæst\w*|quaest\w*)\.?\s*[ivxlc\d]|\bphys|\bde\s+anima|\blogic|\buniv|\bde\s+gen\b|\bmetaph`, 'i');

// Palmé's edition: printed at Paris (and Brussels) in 1870-1883
const PALME = /palm|paris|187\d|188[0-3]/i;

// A tome and page of Palmé's: "V, 309", "t. 12, p. 321", "VI, 450"
const TOME_PAGE = /\b(?:t|tom|vol)?\.?\s*([ivx]{1,5}|\d{1,2})\s*,\s*(?:p\.\s*)?(\d{1,4})\b/i;

// Whether a citation is of the Salmanticenses' Cursus Theologicus (see the
// top): of theirs (by its author, or its text where it has none), by its
// disputation or its title, not of the Moralis or the Complutenses
export const isSalmanticensesCitation = (c: Cited): boolean => {
  const who  = c.author.trim().length > 0 ? c.author : c.raw.replace(PRINTED, ' ');
  const text = `${ textOf(c) } ; ${ c.title }`;
  const disp = /\b(?:disp|disput\w*)\.?\s*[ivxlc\d]/i.test(text) || (TREATISE.test(text) && DISPUTATION.test(text));
  return SALMANTICENSES_AUTHOR.test(who) && !/complut/i.test(who)
    && !MORAL.test(textOf(c)) && !(MORAL.test(c.title) && !/\bschol/i.test(c.raw)) && !PHILOSOPHY.test(text)
    && !/\bin\s+(?:paul|rom|epist)|ad\s+rom/i.test(text)
    && (disp || /\bschol\w*|curs\w*\.?\s*theol(?:og)?(?:icus|\.)?(?!\w*\s*mor)/i.test(text));
};

// The places a citation of the Cursus Theologicus cites, as groups of parts
// in the order its pages' places are: [treatise, disputation, dubium (or
// chapter), position], the paragraph or dubium left out where it isn't
// given; and [volume, page] of Palmé's; [] for none read
export const salmanticensesPlaces = (c: Cited): CitationPart[][] => {
  const text = textOf(c);
  // (the title its text gives first, then the number, then the title the
  // extraction gave it)
  const treatise    = titled(text) ?? find(TREATISE, text) ?? titled(c.title);
  const m           = DISPUTATION.exec(text);
  const disputation = m === null ? undefined : value(m[1] ?? m[2]!);
  const dubium      = find(/\bdub(?:ium|io)?\.?\s*([ivxlc]{1,9}|\d{1,3}|unic\w*)\b/i, text);
  const chapter     = dubium === undefined
    ? find(new RegExp(String.raw`\b(?:c|cap|caput)\.?\s*${ N }\b`, 'i'), text)
    : undefined;
  const number      = find(/\b(?:n|nn|num|no)\.?\s*(\d{1,4}|[ivxlc]{1,9})\b/i, text);
  const tomePage    = disputation === undefined && PALME.test(`${ text } ${ c.title }`) ? TOME_PAGE.exec(text) : null;
  const tome        = tomePage === null ? undefined : value(tomePage[1]!);

  if (treatise !== undefined && disputation !== undefined) {
    return [[
      { type: 'treatise', value: treatise },
      { type: 'disputation', value: disputation },
      ...(dubium === undefined ? [] : [{ type: 'dubium', value: dubium }]),
      ...(chapter === undefined ? [] : [{ type: 'chapter', value: chapter }]),
      ...(number === undefined ? [] : [{ type: 'position', value: number }]),
    ]];
  }
  else if (tome !== undefined && tome >= 1 && tome <= 20) {
    return [[{ type: 'volume', value: tome }, { type: 'page', value: Number(tomePage![2]) }]];
  }
  else {
    return [];
  }
};

// The book a citation of theirs is pointed at, when held: the Cursus
// Theologicus's
export const salmanticensesWork = (c: Cited, held: Set<string>): string | undefined => (
  held.has(SALMANTICENSES_ID) && isSalmanticensesCitation(c) ? SALMANTICENSES_ID : undefined
);
