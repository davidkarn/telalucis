import { describe, expect, it } from '@jest/globals';
import {
  candidateForms, lookupCandidates, lookupKey, markWords, readTokens, wordsOfHtml,
  type FormHit, type WordSummary,
} from './latin_words.ts';

describe('lookupKey', () => {
  it('drops marks and folds j, æ and œ, keeping u and v apart', () => {
    expect(lookupKey('Amō')).toBe('amo');
    expect(lookupKey('Jesus')).toBe('iesus');
    expect(lookupKey('cælum')).toBe('caelum');
    expect(lookupKey('vult')).toBe('vult');
  });
});

describe('lookupCandidates', () => {
  it('tries a word whole, then without an enclitic', () => {
    expect(lookupCandidates('Dixitque')).toEqual(['dixitque', 'dixit']);
    expect(lookupCandidates('est')).toEqual(['est']);
  });
});

describe('wordsOfHtml', () => {
  it('finds the words of the text, not of tags, references, links or notes', () => {
    const html = '<p class="x">Videtur quod&nbsp;sacra<sup>1</sup> <a href="#n">ibid</a> doctrina<note>Cf. Aug.</note> sit.</p>';

    expect(wordsOfHtml(html)).toEqual(['Videtur', 'quod', 'sacra', 'doctrina', 'sit']);
  });
});

describe('markWords', () => {
  it('puts each word in a span keyed by its lookup key, leaving the rest as it was', () => {
    expect(markWords('<i>Dixitque</i> Deus&amp;<sup>2</sup>')).toBe(
      '<i><span class="latin-word" data-word="dixitque">Dixitque</span></i> '
      + '<span class="latin-word" data-word="deus">Deus</span>&amp;<sup>2</sup>',
    );
  });

  it('marks the words wordsOfHtml finds, and no others', () => {
    const html   = '<p>Respondeo dicendum <a href="#">quod</a> sacra doctrina.</p>';
    const marked = [...markWords(html).matchAll(/data-word="([^"]+)"/g)].map((m) => m[1]);

    expect(marked).toEqual(wordsOfHtml(html).map((w) => lookupKey(w)));
  });
});

const summary = (id: string, lemma: string, pos: string): WordSummary => ({
  id, key: lookupKey(lemma), lemma, pos, principalParts: [],
});

describe('readTokens', () => {
  const hit = (wordId: string, lemma: string, pos: string, analyses: string[][]): FormHit => (
    { wordId, lemma, pos, analyses }
  );
  const summaries = new Map([
    ['rex:noun:1', summary('rex:noun:1', 'rēx', 'noun')],
    ['rego:verb:1', summary('rego:verb:1', 'regō', 'verb')],
    ['dico:verb:1', summary('dico:verb:1', 'dīcō', 'verb')],
  ]);
  const hits = new Map([
    ['regis', [
      hit('rego:verb:1', 'rego', 'verb', [['present', 'second-person', 'singular', 'active', 'indicative']]),
      hit('rex:noun:1', 'rex', 'noun', [['genitive', 'singular']]),
    ]],
    ['rex', [hit('rex:noun:1', 'rex', 'noun', [['canonical'], ['nominative', 'singular']])]],
    ['dixit', [hit('dico:verb:1', 'dico', 'verb', [['perfect', 'third-person', 'singular']])]],
  ]);

  it('reads a form as the word another form of the text can only be, before one less likely', () => {
    const tokens = ['Rex', 'regis'];
    const read   = readTokens(tokens, hits, summaries, new Map());

    expect(read.regis!.readings.map((r) => r.wordId)).toEqual(['rex:noun:1', 'rego:verb:1']);
    expect(read.rex!.readings.map((r) => r.wordId)).toEqual(['rex:noun:1']);
  });

  it('splits an enclitic off a word found without it, and reads a word no dictionary has as none', () => {
    const read = readTokens(['dixitque', 'Abimelech'], hits, summaries, new Map());

    expect(read.dixitque).toEqual({
      form: 'dixit', enclitic: 'que', readings: [{ wordId: 'dico:verb:1', analyses: [['perfect', 'third-person', 'singular']] }],
    });
    expect(read.abimelech).toEqual({ form: 'abimelech', readings: [] });
  });

  it('looks a text\'s words up by each of their candidates, once', () => {
    expect(candidateForms(['Dixitque', 'dixitque', 'est']).sort()).toEqual(['dixit', 'dixitque', 'est']);
  });
});
