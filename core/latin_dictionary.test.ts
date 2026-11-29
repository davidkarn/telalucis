import { describe, expect, it } from '@jest/globals';
import { pickLewisShort, printedKey, shortDefinition, summarize, wiktionaryEntry, wiktionaryId } from './latin_dictionary.ts';
import type { LewisShortEntry, WiktionaryEntry } from './latin_words.ts';

const ls = (key: string, over: Partial<LewisShortEntry> = {}): LewisShortEntry => ({
  key, headword: 'dico', senses: [], ...over,
});

const dico: WiktionaryEntry = {
  id:             'dico:verb:1',
  canonical:      'dīcō',
  pos:            'verb',
  head:           'dīcō (present infinitive dīcere, perfect active dīxī, supine dictum); third conjugation',
  principalParts: [{ form: 'dīxī', tags: ['perfect'] }, { form: 'dictum', tags: ['supine'] }],
  forms:          [],
  senses:         [{ glosses: ['to say, tell'], tags: ['conjugation-3'] }],
};

describe('wiktionaryId', () => {
  it('names a word by its key, part of speech and etymology, numbered when taken', () => {
    const raw = { word: 'Abel', canonical: 'Abel', pos: 'name', principal_parts: [], forms: [], senses: [] };

    expect(wiktionaryId(raw, new Set())).toBe('abel:name:1');
    expect(wiktionaryId(raw, new Set(['abel:name:1']))).toBe('abel:name:1~2');
  });

  it('keeps an entry\'s sense tags only when it has some', () => {
    const entry = wiktionaryEntry({
      word: 'a', canonical: 'a', pos: 'prep', principal_parts: [], forms: [],
      senses: [{ glosses: ['from'], tags: [] }],
    }, 'a:prep:1');

    expect(entry.senses).toEqual([{ glosses: ['from'] }]);
  });
});

describe('printedKey', () => {
  it('joins a compound a printed dictionary writes with a hyphen', () => {
    expect(printedKey('tam-quam')).toBe('tamquam');
  });
});

describe('shortDefinition', () => {
  it('gives the first sense\'s meanings without the grammar labels run into them', () => {
    expect(shortDefinition([
      { level: 1, definition: 'Lit.', glosses: ['Lit.'] },
      { level: 1, definition: '...', glosses: ['Act., to say', 'tell', 'to say'] },
    ])).toBe('to say, tell');
  });
});

describe('pickLewisShort', () => {
  it('picks the homograph of the word\'s conjugation and principal parts', () => {
    const dedicate = ls('dico1', { itype: 'āvi, ātum, 1', conjugation: 1, partOfSpeech: 'verb' });
    const say      = ls('dico2', { itype: 'xi, ctum, 3', conjugation: 3, partOfSpeech: 'verb' });

    expect(pickLewisShort([dedicate, say], dico)?.key).toBe('dico2');
  });
});

describe('summarize', () => {
  it('summarizes a word with its class, principal parts and Lewis & Short meaning', () => {
    const say = ls('dico2', {
      itype: 'xi, ctum, 3', conjugation: 3, partOfSpeech: 'verb',
      senses: [{ level: 1, definition: '', glosses: ['to say'], examples: [{ latin: 'a' }, { latin: 'b' }] }],
    });
    const { summary, weight } = summarize(dico, 'dico', [say]);

    expect(summary).toMatchObject({
      id:              'dico:verb:1',
      key:             'dico',
      lemma:           'dīcō',
      inflectionClass: 'third conjugation',
      lewisShort:      { key: 'dico2', definition: 'to say' },
      gloss:           'to say, tell',
    });
    expect(summary.principalParts[0]).toEqual({ form: 'dīcō', tags: ['canonical'] });
    expect(weight).toBe(2);
  });
});
