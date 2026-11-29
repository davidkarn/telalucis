import { describe, expect, it } from '@jest/globals';
import { aquinasSentencesPlaces, isAquinasSentencesCitation } from './aquinas_sentences_citations.ts';

const place = (...parts: [string, number][]) => parts.map(([type, value]) => ({ type, value }));
const read  = (title: string, location: string, raw = '') => aquinasSentencesPlaces({ title, location, raw });

describe('isAquinasSentencesCitation', () => {
  it('knows the commentary by its titles, cited as his', () => {
    const is = (author: string, title: string, raw = '') => isAquinasSentencesCitation({ author, title, location: '', raw });
    expect(is('St. Thomas', 'In I Sent.')).toBe(true);
    expect(is('S. Thom.', 'Scriptum super Sententiis')).toBe(true);
    expect(is('St. Thomas Aquinas', 'Commentary on I Sentences')).toBe(true);
    expect(is('Peter Lombard', 'Sentences')).toBe(false);
    expect(is('St. Thomas', 'Sent.', 'See IV Sent. 48. 2. 3. c. (IV. 993b).')).toBe(false);
  });
});

describe('aquinasSentencesPlaces', () => {
  it('reads labelled divisions, to the reply or body', () => {
    expect(read('In I Sent.', 'd. 3, q. 2, a. 3 ad 3')).toEqual([
      place(['book', 1], ['distinction', 3], ['question', 2], ['article', 3]),
    ]);
    expect(read('IV Sent.', 'd. 1, q. 1, a. 4, qua. 1')).toEqual([
      place(['book', 4], ['distinction', 1], ['question', 1], ['article', 4]),
    ]);
    expect(read('Sentences', 'd. XXXIX, q. 3, a. 1, Resp.', 'Cp. In II Sent., d. XXXIX, q. 3, a. 1, Resp.')).toEqual([
      place(['book', 2], ['distinction', 39], ['question', 3], ['article', 1]),
    ]);
  });

  it('reads bare numbers in order, and a leading book', () => {
    expect(read('Scriptum super Sententiis', 'I. Sent. 36. 2. 3 ad 2')).toEqual([
      place(['book', 1], ['distinction', 36], ['question', 2], ['article', 3]),
    ]);
    expect(read('Commentary on the Sentences', '2 d. 26 q. 1 a 5')).toEqual([
      place(['book', 2], ['distinction', 26], ['question', 1], ['article', 5]),
    ]);
    expect(read('Sentences', 'IV, d. 30, q. 1, a. 2, c.')).toEqual([
      place(['book', 4], ['distinction', 30], ['question', 1], ['article', 2]),
    ]);
    expect(read('In III Sent.', 'd. 26, 2. 1')).toEqual([
      place(['book', 3], ['distinction', 26], ['question', 2], ['article', 1]),
    ]);
  });

  it('reads the prologue, the first book\'s without its book', () => {
    expect(read('In I Sententiarum', 'Prol., q. 1, a. 4')).toEqual([place(['question', 1], ['article', 4])]);
  });

  it('takes what a place after a semicolon leaves out from the one before', () => {
    expect(read('IV Sent.', 'd. 8, a. 3, ad 9; a. 4, ad 5')).toEqual([
      place(['book', 4], ['distinction', 8], ['article', 3]),
      place(['book', 4], ['distinction', 8], ['article', 4]),
    ]);
  });

  it('reads none without a book or a division', () => {
    expect(read('Sentences', 'd. 3, q. 1')).toEqual([]);
    expect(read('In III Sent.', 'p. 389')).toEqual([]);
  });
});

describe('aquinasSentencesPlaces, books and distinctions', () => {
  it('reads a book given before the distinction in its text', () => {
    expect(read('Commentary on the Sentences', 'd. 19, 1. 1', 'In the Commentary on the Sentences (I, d. 19, 1. 1)')).toEqual([
      place(['book', 1], ['distinction', 19], ['question', 1], ['article', 1]),
    ]);
  });

  it('reads no question without its distinction, outside a prologue', () => {
    expect(read('In II Sent.', 'q. 4 (II, p. 601b)')).toEqual([]);
  });
});
