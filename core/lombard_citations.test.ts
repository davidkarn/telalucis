import { describe, expect, it } from '@jest/globals';
import { commentedPlace, isSentencesCitation, sentencesCitationPlace } from './lombard_citations.ts';

const at = (book: number, distinction: number, chapter?: number) => [
  { type: 'book', value: book }, { type: 'distinction', value: distinction },
  ...(chapter === undefined ? [] : [{ type: 'chapter', value: chapter }]),
];

// a commentary's page 26 (book 1, distinction 1, article 1, question 2)
const ROWS = [
  { pageId: 25, parts: [{ type: 'book', value: 1 }, { type: 'prologue', value: 2 }] },
  { pageId: 26, parts: [...at(1, 1), { type: 'article', value: 1 }, { type: 'question', value: 2 }] },
];

describe('commentedPlace', () => {
  it('gives the book and distinction a page comments on', () => {
    expect(commentedPlace(ROWS, 26)).toEqual(at(1, 1));
    expect(commentedPlace(ROWS, 25)).toBeUndefined();
  });
});

describe('isSentencesCitation', () => {
  it('knows Lombard\'s Sentences', () => {
    expect(isSentencesCitation({ author: 'Peter Lombard', title: 'Sentences' })).toBe(true);
    expect(isSentencesCitation({ author: 'P. Lomb.', title: 'I Sent.' })).toBe(true);
    expect(isSentencesCitation({ author: 'Peter Lombard', title: 'Collectanea in Epist. Pauli' })).toBe(false);
  });
});

describe('sentencesCitationPlace', () => {
  const commented = at(1, 1);

  it('reads its labelled book, distinction and chapter', () => {
    expect(sentencesCitationPlace({ title: 'II Sent.', location: 'd. 3. c. 2', raw: '' }, undefined)).toEqual(at(2, 3, 2));
    expect(sentencesCitationPlace({ title: 'Sentences', location: 'Dist. 26. c. 2. seq.', raw: '' }, commented))
      .toEqual(at(1, 26, 2));
  });

  it('in a commentary, takes what it leaves out from the distinction commented on', () => {
    expect(sentencesCitationPlace({ title: 'Sentences', location: '', raw: 'Vide hic lit. Magistri' }, commented))
      .toEqual(at(1, 1));
    expect(sentencesCitationPlace({ title: 'Sentences', location: 'c. 9', raw: 'Vide hic in lib. Magistri, c. 9.' }, commented))
      .toEqual(at(1, 1, 9));
    expect(sentencesCitationPlace({ title: 'Sentences', location: 'd. XXIV.', raw: 'Cfr. infra d. XXIV.' }, commented))
      .toEqual(at(1, 24));
  });

  it('reads none it would have to guess, or a commentary\'s place', () => {
    expect(sentencesCitationPlace({ title: 'Sentences', location: '', raw: 'Magister' }, undefined)).toEqual([]);
    expect(sentencesCitationPlace({ title: 'II Sent.', location: '', raw: 'II Sent.' }, commented)).toEqual([]);
    expect(sentencesCitationPlace({ title: 'Sentences', location: 'Dist. 27. p. i. q. 3', raw: '' }, commented)).toEqual([]);
    expect(sentencesCitationPlace({ title: 'Sentences', location: '3, 4', raw: '' }, commented)).toEqual([]);
  });
});

describe('sentencesCitationPlace, nearby distinctions', () => {
  it('reads the distinction before or after the one commented on', () => {
    const commented = at(1, 5);
    expect(sentencesCitationPlace({ title: 'Sentences', location: 'lit. Magistri dist. praeced. c. 3', raw: '' }, commented))
      .toEqual(at(1, 4, 3));
    expect(sentencesCitationPlace({ title: 'Sentences', location: 'dist. seq.', raw: '' }, commented)).toEqual(at(1, 6));
  });
});
