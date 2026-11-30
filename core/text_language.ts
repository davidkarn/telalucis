// A book's language, told from its text: Latin when its words are a Latin
// text's, not a modern one's quoting Latin. Recorded on a book whose
// importer doesn't know it (see model/books.ts saveBook), so its Latin words
// can be looked up in the reader (see core/latin_words.ts). Pure functions.

// Words found often in Latin and hardly in English, French, German, Italian or
// Spanish (not "de", "in", "qui", "per", which they share)
const LATIN = new Set([
  'et', 'est', 'non', 'quod', 'ad', 'ut', 'cum', 'sed', 'enim', 'autem', 'quae', 'sunt', 'esse',
  'vel', 'etiam', 'atque', 'nec', 'sicut', 'igitur', 'ergo', 'eius', 'hoc', 'ex', 'ab', 'quam',
  'quia', 'sive', 'seu', 'tamen', 'nisi', 'quoque', 'inter', 'ipse', 'ipsa', 'quidem', 'haec',
  'eorum', 'ille', 'illa', 'quo', 'qua', 'quibus', 'apud', 'vero', 'secundum', 'unde',
]);

// Words found often in those modern languages and hardly in Latin
const MODERN = new Set([
  // English
  'the', 'and', 'of', 'to', 'is', 'that', 'which', 'was', 'be', 'with', 'this', 'are', 'for',
  'it', 'from', 'by', 'have', 'not', 'his', 'they',
  // French
  'le', 'la', 'les', 'des', 'du', 'une', 'dans', 'pour', 'pas', 'avec', 'au', 'aux', 'sur',
  // German
  'der', 'die', 'das', 'und', 'ist', 'nicht', 'mit', 'von', 'zu', 'den', 'dem', 'sich', 'auch',
  'ein', 'eine',
  // Italian, Spanish
  'il', 'della', 'che', 'di', 'gli', 'del', 'una', 'sono', 'el', 'los', 'las', 'que', 'por',
]);

// A text is Latin when there's enough of it to tell (MIN_LATIN of its words
// LATIN's), they're nearly all of its words either list has (LATIN_SHARE),
// and they're as common as in running Latin (LATIN_DENSITY of its words; a
// list of names, an index, has few)
const MIN_LATIN     = 25;
const LATIN_SHARE   = 0.9;
const LATIN_DENSITY = 0.06;

export type LanguageCounts = { latin: number, modern: number, words: number };

// How many of a text's words are LATIN's, MODERN's, and in all
export const languageCounts = (text: string): LanguageCounts => {
  const words = text.toLowerCase().match(/\p{L}+/gu) ?? [];

  return {
    latin:  words.filter((w) => LATIN.has(w)).length,
    modern: words.filter((w) => MODERN.has(w)).length,
    words:  words.length,
  };
};

export const addCounts = (a: LanguageCounts, b: LanguageCounts): LanguageCounts => ({
  latin: a.latin + b.latin, modern: a.modern + b.modern, words: a.words + b.words,
});

// 'la' for a Latin text's counts; null when it's another language's, or
// mixed, or too short to tell
export const languageOfCounts = ({ latin, modern, words }: LanguageCounts): 'la' | null => {
  if (latin < MIN_LATIN || words === 0) {
    return null;
  }
  else if (latin / (latin + modern) >= LATIN_SHARE && latin / words >= LATIN_DENSITY) {
    return 'la';
  }
  else {
    return null;
  }
};

// The labels of the blocks that are a book's own text: not its running
// heads, nor its footnotes (which may cite Latin in a modern book)
const BODY_LABELS = new Set(['Text', 'SectionHeader', 'ListItem']);

// A book's language by its blocks' text ('la'), null when not Latin
export const languageOfBlocks = (blocks: { label: string, html: string }[]): 'la' | null => (
  languageOfCounts(
    blocks
      .filter((b) => BODY_LABELS.has(b.label))
      .map((b) => languageCounts(b.html.replace(/<[^>]*>/g, ' ').replace(/&#?\w+;/g, ' ')))
      .reduce(addCounts, { latin: 0, modern: 0, words: 0 }),
  )
);
