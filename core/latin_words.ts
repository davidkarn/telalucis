// The words of Latin texts (a Latin book's pages, a Latin parallel text) and
// what the Latin dictionaries say of them (see
// migrations/0042_create_latin_dictionary.ts): their forms normalized for
// lookup, a page's words found in its HTML, and each word read as the
// dictionary word it most likely is, with the others it may be. Shared by the
// API (api/latin.service.ts), which reads a page's words, and the reader
// (web/src/components/latin_words.ts), which marks them for clicking: both
// find the same words in the same HTML. Pure functions, no Node dependencies.
// Ported from learnlatin (src/api/latin.ts, src/endpoints/texts.ts).

export type InflectedForm = { form: string, tags: string[] };

// A Wiktionary entry (via kaikki.org): its id `${key}:${pos}:${etymology}`
// ("amo:verb:1"), its headword with macrons, and all its inflected forms
export type WiktionaryEntry = {
  id: string,
  canonical: string,
  pos: string,
  // the headword line ("amō (present infinitive amāre, ...); first conjugation")
  head?: string,
  etymologyNumber?: string,
  etymology?: string,
  principalParts: InflectedForm[],
  forms: InflectedForm[],
  senses: { glosses: string[], tags?: string[] }[],
  ipa?: string[],
  // a spelling of these headwords (conpellō: ["compellō"])
  altOf?: string[],
};

export type LsSense = {
  label?: string,
  level: number,
  definition: string,
  glosses?: string[],
  examples?: { latin: string, ref?: string, urn?: string }[],
  senses?: LsSense[],
};

// A Lewis & Short entry (Perseus): its key there ("acer2")
export type LewisShortEntry = {
  key: string,
  headword: string,
  homograph?: number | string,
  itype?: string,
  gender?: string[],
  partOfSpeech?: string,
  conjugation?: number,
  etymology?: string,
  senses: LsSense[],
};

// An entry of Deferrari's Lexicon of St. Thomas Aquinas, OCR'd: its fields
// vary from entry to entry
export type LexiconEntry = {
  headword: string,
  grammar?: string,
  partOfSpeech?: string[],
  gender?: string[],
  conjugation?: number,
  definition?: string,
  senses?: unknown[],
  examples?: { latin: string, ref?: string, work?: string }[],
};

// Enough of a dictionary word to show it at a glance (GET /latin/words/{key}
// has its entries): its headword, part of speech, principal parts (the
// headword, a noun's genitive, a verb's infinitive, perfect and supine), and
// its meaning in brief, from Lewis & Short, else Wiktionary
export type WordSummary = {
  id: string,
  // its lookup key, for its entries
  key: string,
  lemma: string,
  pos: string,
  head?: string,
  // "first declension", "third conjugation", "irregular"
  inflectionClass?: string,
  gender?: string[],
  principalParts: InflectedForm[],
  // the Lewis & Short entry that's this word, and its meaning in brief
  lewisShort?: { key: string, definition?: string },
  gloss?: string,
  altOf?: { lemma: string }[],
};

// A word a form may be, and the parts of its paradigm the form fills
// (["ablative", "singular"])
export type WordReading = { wordId: string, analyses: string[][] };

// A word of a text as read: its lookup key (an enclitic split off: "dixit"
// for "dixitque"), the enclitic, and the dictionary words it may be, the
// likeliest first (none when no dictionary has it)
export type TokenReading = { form: string, enclitic?: string, readings: WordReading[] };

// GET .../words: a page's words, by their lookup keys whole (see
// tokenKey), and the dictionary words they may be
export type PageWords = {
  tokens: Record<string, TokenReading>,
  words: Record<string, WordSummary>,
};

// GET /latin/words/{key}: every dictionary's entries for a lookup key
export type DictionaryWord = {
  key: string,
  wiktionary: WiktionaryEntry[],
  lewisShort: LewisShortEntry[],
  lexicon: LexiconEntry[],
};

// A form one of the dictionaries has: a word it may be
export type FormHit = { wordId: string, lemma: string, pos: string, analyses: string[][] };

// A form as looked up: diacritics (macrons, breves) gone, lower case, j as i,
// æ and œ as ae and oe; u and v kept apart, as the dictionaries keep them
export const lookupKey = (s: string): string => (
  s.normalize('NFD')
    .replace(/\p{M}/gu, '')
    .toLowerCase()
    .replace(/j/g, 'i')
    .replace(/æ/g, 'ae')
    .replace(/œ/g, 'oe')
    .replace(/[ˈ'’]/g, '')
    .trim()
);

const ENCLITICS = ['que', 'ne', 've', 'ce'] as const;

// The lookup keys to try for a word of a text, the word whole first:
// "Dixitque": ["dixitque", "dixit"]. A word ending so of itself ("quoque",
// "bene") is found whole, so the first found is the one.
export const lookupCandidates = (token: string): string[] => {
  const key = lookupKey(token).replace(/[^\p{L}-]/gu, '');

  return [key, ...ENCLITICS
    .filter((e) => key.length > e.length + 1 && key.endsWith(e))
    .map((e) => key.slice(0, -e.length))];
};

// A word's lookup key whole: what a page's words are keyed by (PageWords)
export const tokenKey = (token: string): string => lookupCandidates(token)[0]!;

// A word: a run of letters (with their accents)
const WORD = /[\p{L}\p{M}]+/gu;

// The elements whose text isn't the page's Latin to read: links (a
// footnote's marker, a citation), superscripts, notes, and code
const SKIPPED = new Set(['a', 'sup', 'note', 'script', 'style', 'math']);

// An HTML text's pieces: its tags, its character references (&amp;), and
// its text, each with whether it's within an element skipped (SKIPPED)
const htmlPieces = (html: string): { piece: string, isText: boolean, skipped: boolean }[] => {
  const pieces: { piece: string, isText: boolean, skipped: boolean }[] = [];
  let depth = 0;

  for (const piece of html.split(/(<[^>]*>|&#?\w+;)/)) {
    const tag = piece.match(/^<(\/?)([a-zA-Z][\w-]*)[^>]*?(\/?)>$/);

    if (tag !== null) {
      const name = tag[2]!.toLowerCase();
      if (SKIPPED.has(name) && tag[3] !== '/') {
        depth = Math.max(0, depth + (tag[1] === '/' ? -1 : 1));
      }
      pieces.push({ piece, isText: false, skipped: depth > 0 });
    }
    else {
      const isText = piece.length > 0 && !piece.startsWith('<') && !/^&#?\w+;$/.test(piece);
      pieces.push({ piece, isText, skipped: depth > 0 });
    }
  }

  return pieces;
};

// The words of an HTML text, as written, in order: those in its text, not
// its tags, character references or skipped elements (SKIPPED)
export const wordsOfHtml = (html: string): string[] => (
  htmlPieces(html)
    .filter((p) => p.isText && !p.skipped)
    .flatMap((p) => p.piece.match(WORD) ?? [])
);

// The class of a word marked in a page's HTML (markWords)
export const WORD_CLASS = 'latin-word';

// An HTML text with its words (as wordsOfHtml finds them) each in a span of
// WORD_CLASS, its lookup key whole (tokenKey) as its data-word
export const markWords = (html: string): string => (
  htmlPieces(html)
    .map(({ piece, isText, skipped }) => (
      isText && !skipped
        ? piece.replace(WORD, (word) => `<span class="${ WORD_CLASS }" data-word="${ tokenKey(word) }">${ word }</span>`)
        : piece
    ))
    .join('')
);

// How likely each part of speech is in running text: affixes and phrases
// hardly ever, proper names less than others
const POS_PRIOR: Record<string, number> = {
  verb: 1, noun: 1, adj: 1, adv: 1, participle: 0.9, num: 1, conj: 1.2, prep: 1.2, pron: 1.1,
  det: 1.1, name: 0.6, intj: 0.5,
};

// The other words a form may be that are kept, besides the likeliest
const MAX_ALTERNATIVES = 5;

// A word of a text, looked up: the first of its lookup keys found
// (lookupCandidates), the enclitic split off for it, and the words it may be
const lookUp = (
  token: string, hits: Map<string, FormHit[]>,
): { form: string, enclitic?: string, hits: FormHit[] } => {
  const candidates = lookupCandidates(token);
  const found      = candidates.find((c) => (hits.get(c) ?? []).length > 0);

  if (found === undefined) {
    return { form: candidates[0]!, hits: [] };
  }
  else if (found === candidates[0]) {
    return { form: found, hits: hits.get(found)! };
  }
  else {
    return { form: found, enclitic: candidates[0]!.slice(found.length), hits: hits.get(found)! };
  }
};

// The lookup keys a text's words may be found by (see lookupCandidates)
export const candidateForms = (tokens: string[]): string[] => (
  [...new Set(tokens.flatMap(lookupCandidates))]
);

// Each of a text's words (by tokenKey) read: the words its form may be, the
// likeliest first. Which is likeliest is guessed ("regis": rēx or regō?):
// - from the text: a word another of its forms can only be counts for much,
//   one others may be for a little
// - by part of speech (POS_PRIOR)
// - by how common the word is: its Lewis & Short entry's citations (weights)
// - a form that's the word's headword (inanis: inānis, not inaniō "you
//   empty") counts double; one only of the second person or the imperative,
//   or an adjective's only as its adverb, for less
export const readTokens = (
  tokens: string[],
  hits: Map<string, FormHit[]>,
  summaries: Map<string, WordSummary>,
  weights: Map<string, number>,
): Record<string, TokenReading> => {
  const looked = new Map(tokens.map((t) => [tokenKey(t), lookUp(t, hits)]));
  const only   = new Map<string, number>();
  const seen   = new Map<string, number>();

  for (const t of tokens) {
    const found = looked.get(tokenKey(t))!.hits;
    if (found.length === 1) {
      only.set(found[0]!.wordId, (only.get(found[0]!.wordId) ?? 0) + 1);
    }
    for (const h of found) {
      seen.set(h.wordId, (seen.get(h.wordId) ?? 0) + 1);
    }
  }

  const score = (h: FormHit, form: string): number => {
    const summary  = summaries.get(h.wordId);
    const named    = summary !== undefined && /^\p{Lu}/u.test(summary.lemma);
    const headword = h.analyses.some((a) => a.includes('canonical'))
      || (summary !== undefined && lookupKey(summary.lemma) === h.lemma && h.lemma === form);
    const second   = h.analyses.length > 0
      && h.analyses.every((a) => a.includes('second-person') || a.includes('imperative'));
    const adverb   = h.analyses.length > 0 && h.analyses.every((a) => a.length === 1 && a[0] === 'adverb');
    const prior    = (POS_PRIOR[h.pos] ?? 0.05) * (named ? 0.3 : 1)
      * (1 + Math.log1p(weights.get(h.wordId) ?? 0) / 2)
      * (h.analyses.length > 0 ? 1.2 : 1)
      * (headword ? 2 : 1)
      * (second ? 0.4 : 1)
      * (adverb ? 0.3 : 1);

    return prior * (1 + 3 * (only.get(h.wordId) ?? 0) + (seen.get(h.wordId) ?? 0));
  };

  return Object.fromEntries([...looked].map(([key, { form, enclitic, hits: found }]) => {
    const ranked = [...found]
      .map((h) => ({ h, s: score(h, form) }))
      .sort((a, b) => b.s - a.s)
      .slice(0, MAX_ALTERNATIVES + 1)
      .map(({ h }) => ({ wordId: h.wordId, analyses: dropSubsets(h.analyses) }));

    return [key, { form, ...(enclitic === undefined ? {} : { enclitic }), readings: ranked }];
  }));
};

// A form's analyses without those another says more than: a headword line's
// (["genitive"]) beside its table's (["genitive", "singular"])
export const dropSubsets = (analyses: string[][]): string[][] => (
  analyses.filter((a, i) => (
    !analyses.some((b, j) => j !== i && b.length > a.length && a.every((t) => b.includes(t)))
  ))
);
