// Correcting an OCR'd text's misread words ("nee" for "nec", "seliccet" for
// "scilicet", "omituit" for "omisit"), by the words of a reference text,
// clean (for Latin, Aquinas's works: core/aquinas_latin.ts), and those of the
// OCR'd texts themselves (a series' volumes): a word they read often is
// right, though the reference hasn't it (an abbreviation: "codd.", "Vat.").
//
// A word neither has (not a word, then) is corrected to a known word an edit
// from it (two, for a long word: OCR_DISTANCE; an edit being a letter OCR
// confuses with another, by shape, see editDistance) when that one is far
// more frequent (NONWORD_RATIO) and no other as near comes close to it; for
// two edits, a short word or a name (capitalized), only when a word beside it
// goes with the correction. A word that is a word but far less frequent than
// one an edit from it ("es" for "ex") is corrected only when the words on
// both sides are much likelier with the other (CONTEXT_RATIO: "ex mss.", not
// "es mss."), and the reference has it rarely (REAL_WORD_KEPT: not "ei" for
// "et", "uti" for "ut", "dicetur" for "dicitur"). A word isn't corrected to one a few words from it (a
// footnote's variant reading: "receptabilis pro receptibilis"), nor when
// it's in capitals (codices' sigla: "ACDEKR") or touches a digit, nor the
// end of a word broken at a line's end ("alio- rum"), nor an abbreviation to
// its word ("opusc." to "opus"). Pure functions.
import { wordsOf } from './parallel_alignment.ts';

// Words' counts, and those of pairs of words one after the other ("a b")
export type WordCounts = { words: Map<string, number>, pairs: Map<string, number> };

export const emptyCounts = (): WordCounts => ({ words: new Map(), pairs: new Map() });

const add = (counts: Map<string, number>, key: string, by = 1): void => {
  counts.set(key, (counts.get(key) ?? 0) + by);
};

// Counts a text's words into `counts` (a passage: pairs don't run across two)
export const countWords = (counts: WordCounts, text: string): void => {
  const words = wordsOf(text);
  words.forEach((w, i) => {
    add(counts.words, w);
    if (i > 0) {
      add(counts.pairs, `${ words[i - 1] } ${ w }`);
    }
  });
};

// How often the OCR'd texts must read a word the reference hasn't for it to
// be taken as right
const MIN_CORPUS = 20;

// How often, for a word the reference hasn't to be one a word is corrected to
const MIN_TARGET = 50;

// The shortest word corrected without words beside it going with the
// correction (shorter ones being most often words, if rare: "vol.", "max")
const SHORT = 4;

// How much more frequent a known word must be than a word that isn't one, to
// correct it: a letter from it, and two
const NONWORD_RATIO = [0, 30, 100];

// How much more frequent the word corrected to must be than the next likeliest
const UNAMBIGUOUS = 3;

// How much more frequent a word must be than a word a letter from it, to
// look at the words around that one ("es" for "ex")
const REALWORD_RATIO = 50;

// How much likelier the words around a word must be with the other, and how
// often they must occur with it
const CONTEXT_RATIO = 20;
const CONTEXT_MIN   = 5;

// How often the reference must have a word for it never to be corrected as
// a word misread (a word used, the words around it notwithstanding: "est ei
// ab", "verax es, et")
const REAL_WORD_KEPT = 20;

// How many words either side another reading of a word may be, for it not
// to be corrected to that reading
const NEARBY = 4;

// How many letters a word of a length may be from the word it's corrected to
const OCR_DISTANCE = (length: number): number => (
  length >= 7 ? 2 : length >= 2 ? 1 : 0
);

// The words known (those corrections may be to): the reference's, and those
// the OCR'd texts read often; and, of each, the strings left with a letter or
// two taken out (two only for words of 6 letters or more), for finding them
// near a word misread (symmetric deletion)
// (near: each word's near words, kept as they're found; forms: a language's
// words in all their forms, from a dictionary, known though neither text has
// them, see Lexicon)
// (kept: words never corrected, as spelled (see spelled); see keptWords)
export type OcrModel = {
  reference: WordCounts, corpus: WordCounts, deletions: Map<string, string[]>,
  near: Map<string, NearWord[]>, forms: Lexicon, kept?: Set<string>,
};

// A dictionary's words in all their forms, as matched (lower case, no
// accents), and those that are only names ("Sixto"), known only capitalized.
// Not corrected to (a dictionary tells nothing of how often a word is used),
// but not corrected as words that are none.
export type Lexicon = { words: Set<string>, names: Set<string> };

export const NO_LEXICON: Lexicon = { words: new Set(), names: new Set() };

export type NearWord = { word: string, distance: number };

// The strings `word` leaves with up to `most` letters taken out, itself too
const deletionsOf = (word: string, most: number): Set<string> => {
  let level = new Set([word]);
  const all = new Set([word]);

  for (let d = 0; d < most; d++) {
    const next = new Set<string>();
    for (const w of level) {
      for (let i = 0; i < w.length; i++) {
        next.add(w.slice(0, i) + w.slice(i + 1));
      }
    }
    next.forEach((w) => all.add(w));
    level = next;
  }

  return all;
};

const frequency = (model: OcrModel, word: string): number => (
  (model.reference.words.get(word) ?? 0) + (model.corpus.words.get(word) ?? 0)
);

const isKnown = (model: OcrModel, word: string, capitalized: boolean): boolean => (
  (model.reference.words.get(word) ?? 0) > 0 || (model.corpus.words.get(word) ?? 0) >= MIN_CORPUS
  || model.forms.words.has(word) || capitalized && model.forms.names.has(word)
);

// Indexes words' deletions (see OcrModel)
const indexWords = (deletions: Map<string, string[]>, words: Iterable<string>): void => {
  for (const word of words) {
    for (const d of deletionsOf(word, word.length >= 6 ? 2 : 1)) {
      const found = deletions.get(d);
      if (found === undefined) {
        deletions.set(d, [word]);
      }
      else {
        found.push(word);
      }
    }
  }
};

// A word spelled as Latin dictionaries spell it, for comparing spellings:
// "æ" and "œ" as "ae" and "oe", "j" as "i", "v" as "u"
export const spelled = (word: string): string => (
  word.replace(/æ/g, 'ae').replace(/œ/g, 'oe').replace(/j/g, 'i').replace(/v/g, 'u')
);

// Short Latin words, kept by keptWords (the dictionaries' others this short
// are mostly misreads: "it", "el", "iu" for "et", "in")
const SHORT_WORDS = new Set([
  'a', 'ab', 'ac', 'ad', 'aer', 'aes', 'ait', 'an', 'ars', 'at', 'aut', 'cor', 'cui', 'cum', 'da',
  'de', 'dei', 'deo', 'des', 'dic', 'do', 'dos', 'duc', 'dum', 'duo', 'e', 'ea', 'eam', 'eas',
  'eat', 'ego', 'ei', 'eis', 'en', 'eo', 'eos', 'es', 'est', 'et', 'eum', 'ex', 'fac', 'fas',
  'fer', 'fit', 'hac', 'has', 'hec', 'hic', 'his', 'hoc', 'huc', 'i', 'iam', 'ibi', 'id', 'ii',
  'iis', 'in', 'ira', 'ire', 'is', 'ita', 'ius', 'lex', 'lux', 'me', 'mea', 'mei',
  'meo', 'mos', 'ne', 'nec', 'nil', 'nos', 'nox', 'o', 'ob', 'ope', 'os', 'pax', 'per',
  'pes', 'pre', 'pro', 'qua', 'que', 'qui', 'quo', 're', 'rei', 'rem', 'res', 'rex', 'se', 'sed',
  'sem', 'si', 'sic', 'sit', 'sol', 'spe', 'sua', 'sub', 'sui', 'sum', 'suo', 'tam', 'te', 'tot',
  'tu', 'tua', 'tui', 'tuo', 'ubi', 'ut', 'uae', 'uel', 'ui', 'uir', 'uis', 'uos', 'uox',
].map(spelled));

// Misreads that are a dictionary's words too, or medieval spellings of them,
// still corrected ("robis" for "nobis", "esi" for "est")
const MISREADS = new Set(['robis', 'cjus', 'esi', 'eliam', 'lesus', 'eti', 'eni', 'jd', 'sj'].map(spelled));

// How often a word must be read for one spelling it the medieval way to be kept
const MEDIEVAL_MIN = 20;

// The spellings a word may stand for, written the medieval way: "e" for "ae"
// or "oe" ("hec": "haec", "menibus": "moenibus"), "ci" for "ti"
// ("sentencia"), "michi" and "nichil"
const classical = (word: string): string[] => [
  word.replace('michi', 'mihi').replace('nichil', 'nihil'),
  word.replace(/ci(?=[aeiou])/g, 'ti'),
  ...[...word].flatMap((ch, i) => (
    ch === 'e' ? [word.slice(0, i) + 'ae' + word.slice(i + 1), word.slice(0, i) + 'oe' + word.slice(i + 1)] : []
  )),
].filter((w) => w !== word);

// The words never corrected (see correction), as spelled: a dictionary's
// forms of four letters or more, the short Latin words (SHORT_WORDS), and the
// texts' words that spell a form the medieval way when the form is read often
// (MEDIEVAL_MIN: "hec", "precessit", "menibus"); but not misreads that are
// words too (MISREADS). For texts in a medieval Latin, whose real words OCR
// rarely misreads as others: correcting them by their context ("hec" to
// "hoc", "precessit" to "processit") is more often wrong than right.
export const keptWords = (forms: Lexicon, texts: WordCounts): Set<string> => {
  const known = new Set([...forms.words].map(spelled));
  const read  = new Map<string, number>();
  texts.words.forEach((count, word) => read.set(spelled(word), (read.get(spelled(word)) ?? 0) + count));
  const medieval = [...read.keys()].filter((word) => classical(word).some((c) => (
    known.has(c) && (read.get(c) ?? 0) >= MEDIEVAL_MIN
  )));

  return new Set([
    ...[...known].filter((w) => w.length >= 4), ...SHORT_WORDS, ...medieval,
  ].filter((w) => !MISREADS.has(w)));
};

// Words corrections may be to: the reference's, and those the OCR'd texts
// read often, but not those an edit from a word of the reference far more
// frequent (a misread made often: "antem" for "autem")
export const ocrModel = (
  reference: WordCounts, corpus: WordCounts, forms: Lexicon = NO_LEXICON,
): OcrModel => {
  const deletions = new Map<string, string[]>();
  const indexable = (w: string): boolean => w.length >= 2 && !/\d/.test(w);
  indexWords(deletions, [...reference.words.keys()].filter(indexable));

  const model      = { reference, corpus, deletions, near: new Map(), forms };
  const ownWords   = [...corpus.words].filter(([w, count]) => (
    count >= MIN_TARGET && indexable(w) && !reference.words.has(w)
  ));
  const notMisread = ownWords.filter(([w, count]) => !nearWords(model, w).some((n) => (
    n.distance === 1 && (reference.words.get(n.word) ?? 0) >= NONWORD_RATIO[1]! * count
  )));
  indexWords(deletions, notMisread.map(([w]) => w));
  model.near.clear();

  return model;
};

// Letters OCR reads one for the other, by their shapes; and those it reads
// where there are none, or misses (with any doubled)
const CONFUSED = new Set([
  'ce', 'ec', 'eo', 'oe', 'co', 'oc', 'nu', 'un', 'il', 'li', 'lt', 'tl', 'it', 'ti', 'ij', 'ji',
  'mn', 'nm', 'hb', 'bh', 'ao', 'oa', 'ei', 'ie', 'qg', 'gq', 'ft', 'tf', 'fs', 'sf',
  'vy', 'yv', 'rt', 'tr', 'nr', 'rn', 'ri', 'ir', 'ad', 'da', 'cr', 'rc', 'sx', 'xs',
]);
const SLIGHT   = new Set(['i', 'l', 'r', 't', 'n', 'u', 'm', 'c', 'e']);

// The edits from one word to another, weighted: one for letters OCR confuses
// (CONFUSED, SLIGHT, a letter doubled or not, "e" and "ae"), two for others
// or a swap of two next to each other (optimal string alignment)
export const editDistance = (a: string, b: string): number => {
  const rows  = Array.from({ length: a.length + 1 }, () => Array<number>(b.length + 1).fill(0));
  const indel = (w: string, i: number): number => (
    SLIGHT.has(w[i]!) || w[i] === w[i - 1] || w[i] === w[i + 1] ? 1 : 2
  );
  for (let i = 1; i <= a.length; i++) {
    rows[i]![0] = rows[i - 1]![0]! + indel(a, i - 1);
  }
  for (let j = 1; j <= b.length; j++) {
    rows[0]![j] = rows[0]![j - 1]! + indel(b, j - 1);
  }

  for (let i = 1; i <= a.length; i++) {
    for (let j = 1; j <= b.length; j++) {
      const x    = a[i - 1]!;
      const y    = b[j - 1]!;
      const cost = x === y ? 0 : CONFUSED.has(x + y) ? 1 : 2;
      let best   = Math.min(
        rows[i - 1]![j]! + indel(a, i - 1), rows[i]![j - 1]! + indel(b, j - 1),
        rows[i - 1]![j - 1]! + cost,
      );
      if (i > 1 && j > 1 && x === b[j - 2] && a[i - 2] === y) {
        best = Math.min(best, rows[i - 2]![j - 2]! + 2);
      }
      // "e" for "ae", "ae" for "e" (the diphthong printed as one letter)
      if (j > 1 && x === 'e' && b.slice(j - 2, j) === 'ae') {
        best = Math.min(best, rows[i - 1]![j - 2]! + 1);
      }
      if (i > 1 && y === 'e' && a.slice(i - 2, i) === 'ae') {
        best = Math.min(best, rows[i - 2]![j - 1]! + 1);
      }
      rows[i]![j] = best;
    }
  }

  return rows[a.length]![b.length]!;
};

// The known words near a word, by how near (1 or 2 letters), most frequent
// first
export const nearWords = (model: OcrModel, word: string): NearWord[] => {
  const kept = model.near.get(word);
  if (kept !== undefined) {
    return kept;
  }

  const most  = OCR_DISTANCE(word.length);
  const found = new Map<string, number>();

  for (const d of deletionsOf(word, most)) {
    for (const near of model.deletions.get(d) ?? []) {
      if (near !== word && !found.has(near)) {
        const distance = editDistance(word, near);
        if (distance <= most) {
          found.set(near, distance);
        }
      }
    }
  }

  const near = [...found]
    .map(([w, distance]) => ({ word: w, distance }))
    .sort((a, b) => a.distance - b.distance || frequency(model, b.word) - frequency(model, a.word));
  model.near.set(word, near);
  return near;
};

// How often the words beside a word go with it
const besides = (model: OcrModel, context: WordContext, word: string): number => (
  pairCount(model, context.before, word) + pairCount(model, word, context.after)
);

const pairCount = (model: OcrModel, a: string | null, b: string | null): number => {
  if (a === null || b === null) {
    return 0;
  }
  else {
    const pair = `${ a } ${ b }`;
    return (model.reference.pairs.get(pair) ?? 0) + (model.corpus.pairs.get(pair) ?? 0);
  }
};

// The words around a word, as matched, and those a few words from it
// (capitalized: a name, perhaps)
export type WordContext = {
  before: string | null, after: string | null, nearby: Set<string>, capitalized: boolean,
};

// The word a word (matched: lower case, no accents) was misread for, or null
export const correction = (model: OcrModel, word: string, context: WordContext): string | null => {
  const own  = frequency(model, word);
  const near = nearWords(model, word).filter((n) => !context.nearby.has(n.word));

  if (word.length < 2 || near.length === 0 || model.kept?.has(spelled(word)) === true) {
    return null;
  }
  else if (!isKnown(model, word, context.capitalized)) {
    // not a word: the most frequent of those nearest, far more frequent than
    // it and than the next; two edits from it, or for a short word or one
    // capitalized, only with a word beside it that goes with it
    const nearest = near.filter((n) => n.distance === near[0]!.distance);
    const best    = nearest[0]!;
    const second  = nearest[1] === undefined ? 0 : frequency(model, nearest[1].word);
    const enough  = frequency(model, best.word) >= NONWORD_RATIO[best.distance]! * Math.max(own, 1)
      && frequency(model, best.word) >= UNAMBIGUOUS * second
      && (best.distance === 1 && word.length > SHORT && !context.capitalized
        || besides(model, context, best.word) > 0);

    return enough ? best.word : null;
  }
  else {
    // a word: one an edit from it, far more frequent, that the words on both
    // sides of it go with far more often
    const likelier = (w: string, a: string | null, b: string | null): boolean => {
      const own   = pairCount(model, a, word) + pairCount(model, word, b);
      const other = pairCount(model, a, w) + pairCount(model, w, b);
      return other >= CONTEXT_MIN && other >= CONTEXT_RATIO * (own + 1);
    };
    const used   = (model.reference.words.get(word) ?? 0) >= REAL_WORD_KEPT;
    const better = used ? undefined : near.find((n) => (
      n.distance === 1 && frequency(model, n.word) >= REALWORD_RATIO * Math.max(own, 1)
      && context.before !== null && context.after !== null
      && likelier(n.word, context.before, null) && likelier(n.word, null, context.after)
    ));

    return better === undefined ? null : better.word;
  }
};

// A word as matched: lower case, accents gone
const matched = (word: string): string => (
  word.normalize('NFKD').replace(/[̀-ͯ]/g, '').toLowerCase()
);

// `to` written as `from` was: capitalized, or not; and capitalized for an
// "l" read for the capital "I" of a name ("lesu" for "Iesu")
const cased = (model: OcrModel, from: string, to: string): string => (
  /^\p{Lu}/u.test(from) || from.startsWith('l') && to.startsWith('i') && model.forms.names.has(to)
    ? to[0]!.toUpperCase() + to.slice(1)
    : to
);

// An HTML text's parts: tags, entities, words and what's between
const PARTS = /<[^>]*>|&[#a-zA-Z0-9]+;|[\p{L}\p{M}]+|[^<&\p{L}\p{M}]+|[<&]/gu;

export type OcrChange = { from: string, to: string };

// An OCR'd block's HTML with its misread words corrected, and those changed
export const correctedHtml = (model: OcrModel, html: string): { html: string, changes: OcrChange[] } => {
  const parts                = html.match(PARTS) ?? [];
  const words                = parts
    .map((part, i) => ({ part, i }))
    .filter(({ part }) => /^[\p{L}\p{M}]/u.test(part));
  const plain                = words.map(({ part }) => matched(part));
  const changes: OcrChange[] = [];

  words.forEach(({ part, i }, k) => {
    const before  = parts[i - 1] ?? '';
    const after   = parts[i + 1] ?? '';
    const capital = part.length > 1 && part === part.toUpperCase();
    const digit   = /\d$/.test(before) || /^\d/.test(after);
    // the end of a word broken at a line's end ("alio- rum"), not a word
    const broken  = /\p{L}-\s*$/u.test(parts.slice(Math.max(0, i - 4), i).join('').replace(/<[^>]*>/g, ''));

    if (!capital && !digit && !broken) {
      const nearby = new Set([
        ...plain.slice(Math.max(0, k - NEARBY), k), ...plain.slice(k + 1, k + 1 + NEARBY),
      ]);
      const to     = correction(model, plain[k]!, {
        before:      plain[k - 1] ?? null,
        after:       plain[k + 1] ?? null,
        nearby,
        capitalized: /^\p{Lu}/u.test(part) && k > 0,
      });
      // an abbreviation ("opusc.", "Spirit.") isn't corrected to its word
      const abbreviated = to !== null && after.startsWith('.') && (to.startsWith(plain[k]!)
        || plain[k]!.startsWith(to));
      if (to !== null && !abbreviated) {
        parts[i] = cased(model, part, to);
        changes.push({ from: part, to: parts[i]! });
      }
    }
  });

  return { html: parts.join(''), changes };
};

// Words common in Italian or French and not Latin, by which a page in either
// is told from Latin (a Latin edition's catechism, its translations)
const VERNACULAR = new Set([
  'il', 'lo', 'gli', 'della', 'delle', 'del', 'dei', 'degli', 'nella', 'nel', 'alla', 'alle', 'ai',
  'dalla', 'dal', 'che', 'è', 'perché', 'sono', 'questo', 'questa', 'quello', 'quella', 'anche',
  'più', 'hanno', 'les', 'des', 'du', 'une', 'dans', 'pour', 'avec', 'sont', 'cette', 'été',
]);
// The share of a text's words that must be VERNACULAR, and how many at least
const VERNACULAR_SHARE = 0.06;
const VERNACULAR_MIN   = 3;

// Whether a text (a page's) is Italian or French, not Latin: its words not
// to be corrected by Latin's
export const isVernacular = (text: string): boolean => {
  const words = text.replace(/<[^>]*>/g, ' ').toLowerCase().match(/[\p{L}\p{M}]+/gu) ?? [];
  const found = words.filter((w) => VERNACULAR.has(w)).length;
  return found >= VERNACULAR_MIN && found >= VERNACULAR_SHARE * words.length;
};
