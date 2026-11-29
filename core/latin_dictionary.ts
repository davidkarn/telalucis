// The Latin dictionaries as learnlatin's converters leave them
// (learnlatin/resources/dictionaries, see its scripts/convert_*.py):
// Wiktionary's Latin entries (via kaikki.org), Lewis & Short (Perseus), and
// Deferrari's Lexicon of St. Thomas Aquinas, made into entries (see
// core/latin_words.ts) and summaries of each Wiktionary word, with its Lewis
// & Short entry matched to it and its meaning in brief.
// cli/commands/import_latin_dictionary.command.ts reads the files and saves
// them. Pure functions, ported from learnlatin (src/sources/index.ts,
// src/endpoints/words.ts).
import { match, P } from 'ts-pattern';
import {
  lookupKey, type InflectedForm, type LewisShortEntry, type LexiconEntry, type LsSense,
  type WiktionaryEntry, type WordSummary,
} from './latin_words.ts';

// ---------- the converters' shapes ----------

export type RawWiktionary = {
  word: string, canonical: string, pos: string, head?: string,
  etymology_number?: string, etymology?: string,
  principal_parts: InflectedForm[],
  forms: InflectedForm[],
  senses: { glosses: string[], tags?: string[] }[],
  ipa?: string[],
  alt_of?: string[],
};

type RawLsSense = {
  label?: string, level: number, definition: string, glosses?: string[],
  examples?: { latin: string, ref?: string, urn?: string }[],
  senses?: RawLsSense[],
};

export type RawLewisShort = {
  key: string, headword: string, homograph?: number | string,
  itype?: string, gender?: string[], part_of_speech?: string, conjugation?: number,
  etymology?: string, senses?: RawLsSense[],
};

// A Wiktionary word's id, `${key}:${pos}:${etymology}`, made unique with a
// number when two would share it ("Abel" and "abel")
export const wiktionaryId = (e: RawWiktionary, taken: Set<string>): string => {
  const base = `${ lookupKey(e.word) }:${ e.pos }:${ e.etymology_number ?? 1 }`;
  let id     = base;
  for (let n = 2; taken.has(id); n++) {
    id = `${ base }~${ n }`;
  }
  return id;
};

export const wiktionaryEntry = (e: RawWiktionary, id: string): WiktionaryEntry => ({
  id,
  canonical:      e.canonical,
  pos:            e.pos,
  ...(e.head ? { head: e.head } : {}),
  ...(e.etymology_number ? { etymologyNumber: e.etymology_number } : {}),
  ...(e.etymology ? { etymology: e.etymology } : {}),
  principalParts: e.principal_parts,
  forms:          e.forms,
  senses:         e.senses.map((s) => ({ glosses: s.glosses, ...((s.tags ?? []).length > 0 ? { tags: s.tags } : {}) })),
  ...(e.ipa ? { ipa: e.ipa } : {}),
  ...(e.alt_of ? { altOf: e.alt_of } : {}),
});

const lsSense = (s: RawLsSense): LsSense => ({
  ...(s.label ? { label: s.label } : {}),
  level:      s.level,
  definition: s.definition,
  ...(s.glosses ? { glosses: s.glosses } : {}),
  ...(s.examples ? { examples: s.examples.map((x) => ({
    latin: x.latin, ...(x.ref ? { ref: x.ref } : {}), ...(x.urn ? { urn: x.urn } : {}),
  })) } : {}),
  ...(s.senses ? { senses: s.senses.map(lsSense) } : {}),
});

export const lewisShortEntry = (e: RawLewisShort): LewisShortEntry => ({
  key:      e.key,
  headword: e.headword,
  ...(e.homograph !== undefined ? { homograph: e.homograph } : {}),
  ...(e.itype ? { itype: e.itype } : {}),
  ...(e.gender ? { gender: e.gender } : {}),
  ...(e.part_of_speech ? { partOfSpeech: e.part_of_speech } : {}),
  ...(e.conjugation ? { conjugation: e.conjugation } : {}),
  ...(e.etymology ? { etymology: e.etymology } : {}),
  senses:   (e.senses ?? []).map(lsSense),
});

// The OCR's bookkeeping, left out of a Lexicon entry
const LEXICON_DROPPED = new Set(['page', 'pdf_page', 'text', 'reference_count', 'part_of_speech']);

// A Lexicon of St. Thomas entry: its fields but the OCR's bookkeeping
export const lexiconEntry = (e: Record<string, unknown>): LexiconEntry => ({
  ...Object.fromEntries(Object.entries(e).filter(([k, v]) => !LEXICON_DROPPED.has(k) && v !== null && v !== undefined)),
  ...(e.part_of_speech ? { partOfSpeech: e.part_of_speech } : {}),
}) as LexiconEntry;

// A printed dictionary's headword's lookup key: its compounds without the
// hyphen it writes them with ("tam-quam"), as Wiktionary writes them
export const printedKey = (headword: string): string => (
  lookupKey(headword).replace(/(?<=\p{L})-(?=\p{L})/gu, '')
);

// A Wiktionary word's cells of its paradigm (its headword, principal parts
// and forms), each a form it's found by, but those made of several words
// ("amātus + present active indicative of sum")
export const paradigmCells = (e: WiktionaryEntry): InflectedForm[] => (
  [{ form: e.canonical, tags: ['canonical'] }, ...e.principalParts, ...e.forms]
    .filter((c) => !c.form.includes('+'))
);

// ---------- summaries ----------

// The Lewis & Short labels of each Wiktionary part of speech
const LS_POS: Record<string, string[]> = {
  noun: ['noun'], name: ['noun'], verb: ['verb', 'v.'], adj: ['adjective', 'adj', 'participle'],
  participle: ['participle'], adv: ['adverb', 'adv'], conj: ['conjunction', 'conj'], prep: ['prep'],
  pron: ['pronoun', 'pron'], intj: ['interjection'], num: ['num'], det: ['pronoun', 'pron', 'adj'],
};

// Italic in Lewis & Short, but grammar's abbreviations, not meanings
const LS_ABBR = new Set(('gen dat acc abl voc nom sing plur pl pers indic subj subst pres praes imperf '
  + 'perf pluperf fut futur imper imp inf part partt pass act dep conj init fin adv adj comp sup neutr '
  + 'masc fem lit prop transf trop poet absol tempp perff supine freq inch esp cf id ib ii iii ellipt al '
  + 'gr sc etc sync syncop praet contr orig pron praep prep advv dem demonstr demonstratives med neg rel '
  + 'interrog indef num interj sq sqq lat sanscr dub etym v n m f a p clause object impers irr irreg comm '
  + 'dim dimin poss foll art lu posit superl').split(' '));

// Italic in Lewis & Short, but Latin showing a construction ("ut, ne")
const LS_LATIN = new Set(('ad ut ne cum de ab ex e per sub super inter atque ac et sed is ea id ce cine '
  + 'quantus tantus alicui aliquid aliquem aliquis aliqua alicujus quod quia si num an ui non qui quae '
  + 'quis quam ubi aut vel neque nec se sibi suus esse est sum habere re rem contra adversus erga apud '
  + 'pro prae ob propter quando ubi quo unde').split(' '));

const EN_FUNCTION = new Set('of the to a an and or with by in on at for from'.split(' '));

// Two letters, but English that can be a meaning
const EN2 = new Set('to be go do in on at by up so no of or as if it he we me my us'.split(' '));

// Whether an italic run of Lewis & Short is a meaning: a word that's none of
// grammar's abbreviations, Latin or English's little words
const isGloss = (g: string): boolean => {
  const t     = g.trim().replace(/[\s.,;:]+$/, '');
  const words = t.normalize('NFD').replace(/\p{M}/gu, '').split(/[\s.,;:()\d—–-]+/)
    .filter((w) => w.length > 0).map((w) => w.toLowerCase());

  if ((t.match(/\(/g) ?? []).length !== (t.match(/\)/g) ?? []).length) {
    return false;
  }
  else if (/(^|\s)\p{L}{1,7}\.\s/u.test(t) || /-(clause|sentence)$/.test(t)) {
    return false;
  }
  else if (words.length === 1 && words[0]!.length <= 2 && !EN2.has(words[0]!)) {
    return false;
  }
  else {
    return words.some((w) => w.length > 1 && !LS_ABBR.has(w) && !LS_LATIN.has(w) && !EN_FUNCTION.has(w));
  }
};

// A meaning without the labels Lewis & Short runs into it: "Act., to move"
const stripLabels = (g: string): string => {
  let t = g.trim().replace(/^[—–-]+\s*/, '');
  for (let m = /^(\p{L}{1,8})\.[\s,—–-]*/u.exec(t); m !== null && LS_ABBR.has(m[1]!.toLowerCase());
    m = /^(\p{L}{1,8})\.[\s,—–-]*/u.exec(t)) {
    t = t.slice(m[0].length);
  }
  return t.replace(/[\s.,;:]+$/, '');
};

const STOP = new Set(('with from that this which into upon about other their them have been make made '
  + 'also used').split(' '));

// The words of meanings that tell them apart, to match homographs across
// dictionaries
const glossWords = (glosses: string[]): Set<string> => (
  new Set(glosses.flatMap((g) => g.toLowerCase().match(/[a-z]{4,}/g) ?? []).filter((w) => !STOP.has(w)))
);

// A Lewis & Short entry's meanings, of its senses and theirs
const lsGlosses = (senses: LsSense[], depth = 0): string[] => (
  senses.flatMap((s) => [
    ...(s.glosses ?? []).filter(isGloss),
    ...(s.senses !== undefined && depth < 1 ? lsGlosses(s.senses, depth + 1) : []),
  ])
);

// A Lewis & Short entry's citations: how common the word is, more or less
export const lsWeight = (e: LewisShortEntry): number => {
  const count = (senses: LsSense[]): number => (
    senses.reduce((n, s) => n + (s.examples?.length ?? 0) + count(s.senses ?? []), 0)
  );
  return count(e.senses);
};

// The first sense with meanings, as a short definition: "to love, to like"
export const shortDefinition = (senses: LsSense[]): string | undefined => {
  const walk = (ss: LsSense[]): LsSense | undefined => {
    for (const s of ss) {
      const found = (s.glosses ?? []).some(isGloss) ? s : walk(s.senses ?? []);
      if (found !== undefined) {
        return found;
      }
    }
    return undefined;
  };
  const sense = walk(senses);

  if (sense === undefined) {
    // the first sense's text, when it reads as a plain definition ("to stink"), not a note ("fin.")
    const text = senses[0]?.definition?.trim().replace(/[\s.,;:—-]+$/, '');
    return text !== undefined && text.length > 0 && text.length <= 120 && !/\p{L}{1,7}\.(\s|,|$)/u.test(text)
      && isGloss(text) ? text : undefined;
  }
  else {
    const raw              = sense.glosses!.map(stripLabels);
    const glosses: string[] = [];
    for (let i = 0; i < raw.length; i++) {
      let g = raw[i]!;
      // "of or belonging to", its "or" in roman, is italic in two
      if (/^of$/i.test(g) && raw[i + 1] !== undefined && isGloss(raw[i + 1]!)) {
        g = `${ g } or ${ raw[++i] }`;
      }
      if (g.length > 1 && isGloss(g) && !glosses.includes(g)) {
        glosses.push(g);
      }
    }
    // "easily appeased, placable" says "placable" already
    const whole = glosses.filter((g) => !glosses.some((u) => u !== g && u.split(/[,;]\s*/).includes(g)));
    return whole.length > 0 ? whole.slice(0, 5).join(', ') : undefined;
  }
};

// Of the Lewis & Short entries of a Wiktionary word's key, the one that's
// the word: dīcō, dīcere (dico2) and not dĭcō, dicāre (dico1). By its part of
// speech, conjugation, principal parts, the marks on its headword, and the
// meanings the two share.
export const pickLewisShort = (
  entries: LewisShortEntry[], e: WiktionaryEntry,
): LewisShortEntry | undefined => {
  const want   = LS_POS[e.pos] ?? [e.pos];
  const tags   = new Set(e.senses.flatMap((s) => s.tags ?? []));
  const conj   = [...tags].map((t) => t.match(/^conjugation-(\d)/)?.[1]).find((c) => c !== undefined);
  const parts  = e.principalParts.map((p) => lookupKey(p.form));
  const marks  = (s: string) => s.normalize('NFC').replace(/[ōŏ]$/, 'o').replace(/ŭs$/, 'us');
  const wikt   = glossWords(e.senses.slice(0, 4).flatMap((s) => s.glosses));
  const isNoun = e.pos === 'noun' || e.pos === 'name';

  const scored = entries.map((ls) => {
    const first  = ls.itype !== undefined ? lookupKey(ls.itype.split(/[,\s]+/)[0]!) : '';
    const shared = [...glossWords(lsGlosses(ls.senses))].filter((w) => wikt.has(w)).length;
    const pos    = ls.partOfSpeech !== undefined
      ? want.some((w) => ls.partOfSpeech!.includes(w))
      : isNoun === (ls.gender !== undefined);

    return {
      ls,
      score: (pos ? 2 : 0)
        + (conj !== undefined && ls.conjugation === Number(conj) ? 3 : 0)
        + (first.length > 0 && parts.some((p) => p.endsWith(first)) ? 2 : 0)
        + (marks(ls.headword).replace(/[^\p{L}]/gu, '') === marks(e.canonical) ? 1 : 0)
        + (shared > 0 ? 3 + Math.min(shared, 3) : 0),
    };
  });
  const best = scored.reduce<{ ls: LewisShortEntry, score: number } | null>((b, s) => (
    b === null || s.score > b.score ? s : b
  ), null);

  return best !== null && (best.score > 0 || entries.length === 1) ? best.ls : undefined;
};

const GENDERS   = ['masculine', 'feminine', 'neuter'];
const CLASS_TAG = /^(declension|conjugation)-(\d|irreg)/;
const ORDINAL: Record<string, string> = { 1: 'first', 2: 'second', 3: 'third', 4: 'fourth', 5: 'fifth' };

// A Wiktionary word in brief (WordSummary), with the Lewis & Short entry
// that's it of those of its key, and how common it is (lsWeight)
export const summarize = (
  e: WiktionaryEntry, key: string, lewisShort: LewisShortEntry[],
): { summary: WordSummary, weight: number } => {
  const tags     = new Set(e.senses.flatMap((s) => s.tags ?? []));
  const gender   = GENDERS.filter((g) => tags.has(g));
  const classTag = [...tags].map((t) => t.match(CLASS_TAG)).find((m) => m !== null);
  const fromHead = e.head?.split(';').slice(1).join(';').trim();
  const inflectionClass = match({ fromHead, classTag })
    .with({ fromHead: P.string.minLength(1) }, ({ fromHead }) => fromHead)
    .with({ classTag: [P._, P._, 'irreg'] }, () => 'irregular')
    .with({ classTag: P.nonNullable }, ({ classTag }) => `${ ORDINAL[classTag[2]!] ?? classTag[2] } ${ classTag[1] }`)
    .otherwise(() => undefined);
  const ls       = pickLewisShort(lewisShort, e);
  const lsDef    = ls === undefined ? undefined : shortDefinition(ls.senses);
  const gloss    = e.senses[0]?.glosses[0];

  return {
    summary: {
      id:             e.id,
      key,
      lemma:          e.canonical,
      pos:            e.pos,
      ...(e.head ? { head: e.head } : {}),
      ...(inflectionClass !== undefined ? { inflectionClass } : {}),
      ...(gender.length > 0 ? { gender } : {}),
      principalParts: [{ form: e.canonical, tags: ['canonical'] }, ...e.principalParts],
      ...(ls !== undefined
        ? { lewisShort: { key: ls.key, ...(lsDef !== undefined ? { definition: lsDef } : {}) } }
        : {}),
      ...(gloss !== undefined ? { gloss } : {}),
      ...(e.altOf !== undefined ? { altOf: e.altOf.map((lemma) => ({ lemma })) } : {}),
    },
    weight: ls === undefined ? 0 : lsWeight(ls),
  };
};
