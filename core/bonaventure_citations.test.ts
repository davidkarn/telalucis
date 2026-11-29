import { describe, expect, it } from '@jest/globals';
import { bonaventurePlace, quaracchiPlace, sentencesBook, sentencesPlace } from './bonaventure_citations.ts';
import type { QuaracchiWork } from './quaracchi_works.ts';
import type { CitationPart } from './summa_thml.ts';

const parts = (...p: [string, number][]): CitationPart[] => p.map(([type, value]) => ({ type, value }));

// pages of book 1: distinction 3 has parts, distinction 37 doesn't
const rows = [
  { parts: parts(['book', 1], ['distinction', 3], ['part', 1], ['article', 1], ['question', 2]) },
  { parts: parts(['book', 1], ['distinction', 37], ['article', 1], ['question', 2]) },
  { parts: parts(['book', 1], ['distinction', 48], ['dubium', 4]) },
];

const sentences: QuaracchiWork = {
  id:        'in-i-sent',
  title:     'In Primum Librum Sententiarum',
  volume:    1,
  numbering: 'arabic',
  pages:     [1, 870],
  scans:     [],
  places:    { kind: 'sentences', book: 1 },
};

describe('quaracchiPlace', () => {
  it('reads a volume and page in brackets, with a column, or after "Op. Om." or "t."', () => {
    expect(quaracchiPlace('I Sent. 37. 1. 2. 1. ad 4 (I. 643b)')).toEqual({ volume: 1, page: 643 });
    expect(quaracchiPlace('II Sent. 23. 2. 3. c. (II. 544b—545a)')).toEqual({ volume: 2, page: 544 });
    expect(quaracchiPlace('I Sent., 17, 1, 4; I: 301 b.')).toEqual({ volume: 1, page: 301 });
    expect(quaracchiPlace('Coll. I, n. 17, Op. Om. V, 332')).toEqual({ volume: 5, page: 332 });
    expect(quaracchiPlace('d. 46, a. u., q. 4, t. 1, p. 828')).toEqual({ volume: 1, page: 828 });
    expect(quaracchiPlace('q. iv. (t. v., p. 17)')).toEqual({ volume: 5, page: 17 });
  });

  it('reads none in a place alone', () => {
    expect(quaracchiPlace('Itin. I, 1—8')).toBeUndefined();
    expect(quaracchiPlace('II Sent., d. 18, a. 2, q. 1')).toBeUndefined();
  });
});

describe('sentencesBook', () => {
  it('reads the book of the Sentences cited', () => {
    expect(sentencesBook('I Sent.', '')).toBe(1);
    expect(sentencesBook('In II Sententiarum', '')).toBe(2);
    expect(sentencesBook('Sentences', 'Sent. III, d. 3')).toBe(3);
    expect(sentencesBook('Sententiarum', 'Lib. IV, d. 1')).toBe(4);
    expect(sentencesBook('Breviloquium', 'Brevil. 5. 1')).toBeUndefined();
  });
});

describe('sentencesPlace', () => {
  it('reads labelled divisions, in their order, the only article when left out', () => {
    expect(sentencesPlace(1, 'd. 3, p. 1, q. 2, ad 4', rows))
      .toEqual([parts(['book', 1], ['distinction', 3], ['part', 1], ['article', 1], ['question', 2])]);
    expect(sentencesPlace(1, 'q. 2, dist. 37, art. 1', rows))
      .toEqual([parts(['book', 1], ['distinction', 37], ['article', 1], ['question', 2])]);
    expect(sentencesPlace(1, 'd. 48, ad Litt. dub. 4', rows)).toEqual([parts(['book', 1], ['distinction', 48], ['dubium', 4])]);
  });

  it('reads numbers in order as the distinction has its divisions', () => {
    expect(sentencesPlace(1, '3. 1. 1. 2, c.', rows))
      .toEqual([parts(['book', 1], ['distinction', 3], ['part', 1], ['article', 1], ['question', 2])]);
    expect(sentencesPlace(1, '37. i. 2. ad 4', rows)).toEqual([parts(['book', 1], ['distinction', 37], ['article', 1], ['question', 2])]);
  });

  it('keeps as much of a place as is on a page, and none when nothing is', () => {
    expect(sentencesPlace(1, 'd. 37, a. 1, q. 9', rows)).toEqual([parts(['book', 1], ['distinction', 37], ['article', 1])]);
    expect(sentencesPlace(1, 'd. 99', rows)).toEqual([]);
  });
});

describe('bonaventurePlace', () => {
  const citation = (author: string, title: string, raw: string) => ({ author, title, location: '', raw });

  it('points a citation by volume and page at the work there, at that page', () => {
    expect(bonaventurePlace(citation('St. Bonaventure', 'Scientia Christi', 'ad 3, (I. 69)'), [sentences], () => rows))
      .toEqual({ bookId: 'in-i-sent', places: [parts(['page', 69])] });
  });

  it('points a citation of the Sentences without a page at its book\'s place', () => {
    expect(bonaventurePlace(citation('S. Bonaventura', 'I Sent.', 'I Sent. d. 37, a. 1, q. 2'), [sentences], () => rows))
      .toEqual({ bookId: 'in-i-sent', places: [parts(['book', 1], ['distinction', 37], ['article', 1], ['question', 2])] });
  });

  it('leaves others\' citations, and those of works not held', () => {
    expect(bonaventurePlace(citation('Thomas Aquinas', 'I Sent.', 'I Sent. d. 37 (I. 643)'), [sentences], () => rows)).toBeUndefined();
    expect(bonaventurePlace(citation('Bonaventure', 'Breviloquium', 'Brevil. 5. 1 (V. 253a)'), [sentences], () => rows)).toBeUndefined();
    expect(bonaventurePlace(citation('Bonaventure', 'II Sent.', 'II Sent. d. 3'), [sentences], () => rows)).toBeUndefined();
  });
});
