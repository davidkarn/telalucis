// What the word popup (components/word_popup.ts) shows of a Latin word, worked
// out from the dictionaries' data: its parse in words ("ablative singular"),
// parts of speech and enclitics named, and which of the dictionaries'
// entries are the word's. Pure functions, ported from learnlatin
// (web/src/grammar.ts, web/src/WordPopup.tsx).
import type {
  DictionaryWord, LewisShortEntry, LexiconEntry, LsSense, WiktionaryEntry, WordSummary,
} from '../../../core/latin_words';
import { hasInflections } from './inflections';

// The order a parse's tags are named in
const ORDER = [
  'first-person', 'second-person', 'third-person',
  'nominative', 'genitive', 'dative', 'accusative', 'ablative', 'vocative', 'locative',
  'masculine', 'feminine', 'neuter', 'common',
  'singular', 'plural',
  'present', 'imperfect', 'future', 'perfect', 'pluperfect', 'future-perfect',
  'active', 'passive',
  'indicative', 'subjunctive', 'imperative', 'infinitive', 'participle', 'gerund', 'gerundive', 'supine',
];

const LABEL: Record<string, string> = {
  'first-person': '1st person', 'second-person': '2nd person', 'third-person': '3rd person',
  'future-perfect': 'future perfect',
};

// Tags that say nothing of the form itself
const HIDDEN = new Set([
  'alternative', 'Latin', 'Old-Latin', 'Medieval-Latin', 'Late-Latin', 'archaic', 'especially',
  'sigmatic', 'aorist', 'one-termination', 'noun-from-verb', 'with-accusative', 'with-ablative', 'apocopic',
]);

// A parse in words: "3rd person singular perfect active indicative"
export const describeAnalysis = (tags: string[]): string => {
  if (tags.includes('canonical')) {
    return 'dictionary form';
  }
  else {
    const known = tags.filter((t) => ORDER.includes(t)).sort((a, b) => ORDER.indexOf(a) - ORDER.indexOf(b));
    const other = tags.filter((t) => !ORDER.includes(t) && !HIDDEN.has(t));
    return [...known, ...other].map((t) => LABEL[t] ?? t.replace(/-/g, ' ')).join(' ');
  }
};

// A form's parses in words, each once; "dictionary form" only when it's the
// only one
export const describeAnalyses = (analyses: string[][]): string[] => {
  const all = [...new Set(analyses.map(describeAnalysis).filter((a) => a.length > 0))];
  return all.length > 1 ? all.filter((a) => a !== 'dictionary form') : all;
};

export const POS_LABEL: Record<string, string> = {
  noun: 'noun', verb: 'verb', adj: 'adjective', adv: 'adverb', prep: 'preposition', conj: 'conjunction',
  pron: 'pronoun', det: 'determiner', num: 'numeral', name: 'proper noun', intj: 'interjection',
  participle: 'participle', particle: 'particle', suffix: 'suffix', prefix: 'prefix', phrase: 'phrase',
};

export const ENCLITIC: Record<string, string> = {
  que: 'and', ne: 'question marker', ve: 'or', ce: 'emphatic (here, this)',
};

// A word's principal parts as printed ("dīcō, dīcere, dīxī, dictum"), and
// its class and gender ("third conjugation", "feminine")
export const principalParts = (summary: WordSummary): { parts: string[], extra: string } => ({
  parts: summary.principalParts
    .filter((p) => !p.tags.some((t) => t === 'alternative' || t === 'Old-Latin'))
    .map((p) => p.form)
    .filter((form, i, all) => all.indexOf(form) === i),
  extra: [summary.inflectionClass, summary.gender?.join(' / ')]
    .filter((s): s is string => s !== undefined && s.length > 0).join(', '),
});

// The entries of a word the popup shows: its Wiktionary entry, the one whose
// forms make its inflection table (its own, or for a spelling of another
// word, that word's), and its Lewis & Short and Lexicon entries (a
// spelling's from the word it spells when it has none of its own), the one
// matched to it first
export type WordEntries = {
  wiktionary?: WiktionaryEntry,
  paradigm?: WiktionaryEntry,
  lewisShort: LewisShortEntry[],
  lexicon: LexiconEntry[],
};

const CONJUGATIONS: Record<string, number> = { first: 1, second: 2, third: 3, fourth: 4 };

// A word's conjugation, by its class ("third conjugation": 3)
const conjugationOf = (inflectionClass?: string): number | undefined => {
  const m = /\b(first|second|third|fourth) conjugation/.exec(inflectionClass ?? '');
  return m === null ? undefined : CONJUGATIONS[m[1]!];
};

// The entries of a word (its summary) among its key's (word), and the key's
// of the word it's a spelling of (spelled; null when it's none, or they
// aren't loaded)
export const wordEntries = (
  summary: WordSummary, word: DictionaryWord, spelled: DictionaryWord | null,
): WordEntries => {
  const wiktionary = word.wiktionary.find((e) => e.id === summary.id);
  const own        = hasInflections(wiktionary) ? wiktionary : undefined;
  const paradigm   = own ?? spelled?.wiktionary.find(hasInflections);
  const lsKey      = summary.lewisShort?.key;
  const lewisShort = word.lewisShort.length > 0 || spelled === null ? word.lewisShort : spelled.lewisShort;
  const lexicon    = word.lexicon.length > 0 || spelled === null ? word.lexicon : spelled.lexicon;
  const conj       = conjugationOf(summary.inflectionClass);

  return {
    ...(wiktionary !== undefined ? { wiktionary } : {}),
    ...(paradigm !== undefined ? { paradigm } : {}),
    // dīcō 3 "say", not dicō 1 "dedicate", when both say their conjugation
    lexicon:    lexicon.filter((e) => conj === undefined || e.conjugation === undefined || e.conjugation === conj),
    lewisShort: [...lewisShort].sort((a, b) => Number(b.key === lsKey) - Number(a.key === lsKey)),
  };
};

// Perseus' Lewis & Short has lost its quotations, leaving runs of ": : :"
export const tidy = (s: string): string => (
  s.replace(/\s*([:;])(\s*[:;,])+/g, '$1')
    .replace(/,(\s*,)+/g, ',')
    .replace(/\(\s*[,;:]?\s*\)/g, '')
    .replace(/\s+([,.;:])/g, '$1')
    .replace(/^[\s:;,.—-]+/, '')
    .replace(/\s{2,}/g, ' ')
    .trim()
);

// A Lewis & Short entry's senses, and theirs, in order
export const flattenSenses = (senses: LsSense[]): LsSense[] => (
  senses.flatMap((s) => [s, ...flattenSenses(s.senses ?? [])])
);

// The English meanings Lewis & Short gives a sense in italics, not its
// italic labels ("gen.", "Lit."); a whole ("emptyhanded, without presents")
// and not its parts too
export const meanings = (s: LsSense): string[] => {
  const all = (s.glosses ?? [])
    .map((g) => g.replace(/\s+/g, ' ').trim())
    .filter((t) => t.length >= 3 && !/\.$/.test(t) && !/^[([]|[)\]]$/.test(t) && !/\b[A-Za-z]{1,4}\.\s/.test(t))
    .filter((t, i, ts) => ts.indexOf(t) === i);

  return all.filter((t) => !all.some((u) => u !== t && u.split(/,\s*/).includes(t)));
};

// A Wiktionary sense's labels worth showing (figurative, Late Latin), not its
// paradigm's bookkeeping
export const senseTags = (tags?: string[]): string[] => (
  (tags ?? [])
    .filter((t) => !/^(conjugation|declension)-|^(form-of|irregular|no-gloss|alt-of)$/.test(t))
    .map((t) => t.replace(/-/g, ' '))
);

// A headword without its marks, for Wiktionary's page of it
export const plainHeadword = (s: string): string => s.normalize('NFD').replace(/[̀-ͯ]/g, '');
