// A Latin word's paradigm as tables, from its Wiktionary entry's inflected
// forms: a noun's declension, an adjective's (or pronoun's, participle's) by
// gender, a verb's conjugation; each cell's forms, with the rows and columns
// with none left out. Shown by components/inflections.ts. Pure functions,
// ported from learnlatin (web/src/Inflections.tsx).
import type { InflectedForm, WiktionaryEntry } from '../../../core/latin_words';

const CASES   = ['nominative', 'genitive', 'dative', 'accusative', 'ablative', 'vocative', 'locative'];
const NUMBERS = ['singular', 'plural'];
const GENDERS = ['masculine', 'feminine', 'neuter'];
const PERSONS: [string, string][] = [
  ['first-person singular', '1st sg.'], ['second-person singular', '2nd sg.'], ['third-person singular', '3rd sg.'],
  ['first-person plural', '1st pl.'], ['second-person plural', '2nd pl.'], ['third-person plural', '3rd pl.'],
];

// The tags that place a form in its paradigm; others (archaic, poetic,
// alternative) mark a variant of a cell
const GRAMMAR = new Set([
  ...CASES, ...NUMBERS, 'first-person', 'second-person', 'third-person',
  'present', 'imperfect', 'future', 'perfect', 'pluperfect', 'active', 'passive',
  'indicative', 'subjunctive', 'imperative', 'infinitive', 'participle', 'gerund', 'supine', 'noun-from-verb',
  'sigmatic', 'aorist', 'potential', 'comparative', 'superlative',
]);

// A cell, by its tags, and for an adjective's its gender
type Spec = { tags: string[], gender?: string };

export type Table = {
  title: string,
  rows: { label: string, spec: Spec }[],
  cols: { label: string, spec: Spec }[],
  // periphrastic forms of no person ("creātus + present active indicative of sum"), under the table
  notes?: { label: string, spec: Spec }[],
};

// A table filled: each cell's forms (grid[row][col]), the rows and columns
// with forms, and its periphrastic forms
export type FilledTable = {
  table: Table,
  grid: string[][][],
  rows: number[],
  cols: number[],
  notes: { label: string, form: string }[],
};

const matches = (f: InflectedForm, spec: Spec): boolean => {
  const grammar = f.tags.filter((t) => GRAMMAR.has(t));
  const genders = f.tags.filter((t) => GENDERS.includes(t));

  if (grammar.length !== spec.tags.length || !spec.tags.every((t) => grammar.includes(t))) {
    return false;
  }
  else {
    // "bonīs" is tagged with all three genders at once
    return spec.gender === undefined || genders.length === 0 || genders.includes(spec.gender);
  }
};

const tagsOf = (...parts: string[]): string[] => parts.join(' ').split(' ').filter((t) => t.length > 0);

const nounTables = (): Table[] => [{
  title: 'Declension',
  rows:  CASES.map((c) => ({ label: c, spec: { tags: [c] } })),
  cols:  NUMBERS.map((n) => ({ label: n, spec: { tags: [n] } })),
}];

const adjectiveTables = (): Table[] => NUMBERS.map((n) => ({
  title: n === 'singular' ? 'Singular' : 'Plural',
  rows:  CASES.map((c) => ({ label: c, spec: { tags: [c, n] } })),
  cols:  GENDERS.map((g) => ({ label: g, spec: { tags: [], gender: g } })),
}));

const verbTables = (): Table[] => {
  const personRows = PERSONS.map(([tags, label]) => ({ label, spec: { tags: tagsOf(tags) } }));
  const tenses     = (mood: string, voice: string, ts: [string, string][]) => ts.map(([t, label]) => (
    { label, spec: { tags: tagsOf(t, mood, voice) } }
  ));
  const finite     = (mood: string, voice: string, title: string, ts: [string, string][]): Table => ({
    title, rows: personRows, cols: tenses(mood, voice, ts), notes: tenses(mood, voice, ts),
  });
  const voice      = (v: string) => ({ label: v, spec: { tags: [v] } });
  const indicative: [string, string][] = [['present', 'present'], ['imperfect', 'imperfect'], ['future', 'future'],
    ['perfect', 'perfect'], ['pluperfect', 'pluperfect'], ['future perfect', 'future perfect']];
  const subjunctive: [string, string][] = [['present', 'present'], ['imperfect', 'imperfect'],
    ['perfect', 'perfect'], ['pluperfect', 'pluperfect']];

  return [
    finite('indicative', 'active', 'Indicative active', indicative.slice(0, 3)),
    finite('indicative', 'active', 'Indicative active (perfect system)', indicative.slice(3)),
    finite('subjunctive', 'active', 'Subjunctive active', subjunctive),
    finite('indicative', 'passive', 'Indicative passive', indicative.slice(0, 3)),
    finite('indicative', 'passive', 'Indicative passive (perfect system)', indicative.slice(3)),
    finite('subjunctive', 'passive', 'Subjunctive passive', subjunctive),
    {
      title: 'Imperative',
      rows:  personRows,
      cols:  [['present', 'active'], ['future', 'active'], ['present', 'passive'], ['future', 'passive']]
        .map(([t, v]) => ({ label: `${t} ${v}`, spec: { tags: [t!, v!, 'imperative'] } })),
    },
    {
      title: 'Infinitives',
      rows:  ['present', 'perfect', 'future'].map((t) => ({ label: t, spec: { tags: [t, 'infinitive'] } })),
      cols:  [voice('active'), voice('passive')],
    },
    {
      title: 'Participles',
      rows:  ['present', 'perfect', 'future'].map((t) => ({ label: t, spec: { tags: [t, 'participle'] } })),
      cols:  [voice('active'), voice('passive')],
    },
    {
      title: 'Gerund and supine',
      rows:  ['genitive', 'dative', 'accusative', 'ablative'].map((c) => (
        { label: c, spec: { tags: [c, 'noun-from-verb'] } }
      )),
      cols:  [{ label: 'gerund', spec: { tags: ['gerund'] } }, { label: 'supine', spec: { tags: ['supine'] } }],
    },
  ];
};

// The tables of a word's paradigm, by the forms it has: a verb's, an
// adjective's, a noun's; none for a word that doesn't inflect
const tablesFor = (entry: WiktionaryEntry): Table[] => {
  const forms = entry.forms;

  if (forms.some((f) => f.tags.includes('indicative') || f.tags.includes('infinitive'))) {
    return verbTables();
  }
  else if (forms.some((f) => f.tags.some((t) => GENDERS.includes(t)))) {
    return adjectiveTables();
  }
  else if (forms.some((f) => f.tags.some((t) => CASES.includes(t)))) {
    return nounTables();
  }
  else {
    return [];
  }
};

const merge = (a: Spec, b: Spec): Spec => ({
  tags: [...a.tags, ...b.tags],
  ...(a.gender !== undefined || b.gender !== undefined ? { gender: a.gender ?? b.gender } : {}),
});

const fill = (table: Table, forms: InflectedForm[]): FilledTable => {
  const grid = table.rows.map((r) => table.cols.map((c) => (
    forms.filter((f) => matches(f, merge(r.spec, c.spec))).map((f) => f.form)
  )));
  const rows = table.rows.map((_, i) => i).filter((i) => grid[i]!.some((c) => c.length > 0));
  const cols = table.cols.map((_, j) => j).filter((j) => rows.some((i) => grid[i]![j]!.length > 0));

  return {
    table, grid, rows, cols,
    notes: (table.notes ?? []).flatMap((n) => (
      forms.filter((f) => matches(f, n.spec)).map((f) => ({ label: n.label, form: f.form }))
    )),
  };
};

// A word's paradigm's tables, filled, those with forms
export const paradigmTables = (entry: WiktionaryEntry): FilledTable[] => (
  tablesFor(entry).map((t) => fill(t, entry.forms)).filter((t) => t.rows.length > 0 || t.notes.length > 0)
);

// Whether a word has a paradigm to show
export const hasInflections = (entry: WiktionaryEntry | undefined): entry is WiktionaryEntry => (
  entry !== undefined && paradigmTables(entry).length > 0
);

// A word's comparative, superlative and adverb
export const comparison = (entry: WiktionaryEntry): { label: string, form: string }[] => (
  entry.principalParts.flatMap((p) => {
    const label = p.tags.find((t) => t === 'comparative' || t === 'superlative' || t === 'adverb');
    return label === undefined ? [] : [{ label, form: p.form }];
  })
);
