import { describe, expect, it } from '@jest/globals';
import { isScotus, scotusPlace, scotusPlaceOf, scotusWork, vivesPlace } from './scotus_citations.ts';
import { SCOTUS_WORKS } from './scotus_works.ts';
import type { CitationPart } from './summa_thml.ts';

describe('isScotus', () => {
  it('knows Scotus, not Eriugena', () => {
    expect(isScotus('Duns Scotus')).toBe(true);
    expect(isScotus('Scot.')).toBe(true);
    expect(isScotus('John Duns Scotus')).toBe(true);
    expect(isScotus('Scot Erigène')).toBe(false);
    expect(isScotus('Prescott')).toBe(false);
  });
});

describe('vivesPlace', () => {
  it('reads the volume and page, however given', () => {
    expect(vivesPlace('Op. Ox., I, d. 3, q. 3, n. 24; IX, 148b')).toEqual({ volume: 9, page: 148 });
    expect(vivesPlace('Rep. Par., II, d. 12, qq. 5-7 (XXIII, 25 ff.)')).toEqual({ volume: 23, page: 25 });
    expect(vivesPlace('Book II, q. 3; Wadding-Vivès, VII, p. 111')).toEqual({ volume: 7, page: 111 });
    expect(vivesPlace('III Rep., d. 23, q. u., n. 6; t. 23, p. 436')).toEqual({ volume: 23, page: 436 });
    expect(vivesPlace('Opus Oxoniense, I, d. 3, q. 1; Vivès edition, IX, 8')).toEqual({ volume: 9, page: 8 });
  });

  it('takes no book and chapter for a volume and page', () => {
    expect(vivesPlace('Met. VI, 1, n. 8')).toBeUndefined();
    expect(vivesPlace('Op. Ox. II, d. 25, q. un, n. 2')).toBeUndefined();
  });
});

describe('scotusPlaceOf and scotusWork', () => {
  it('reads the place, labelled or not', () => {
    expect(scotusPlaceOf('II, d. 25, q. un, n. 2')).toEqual({ book: 2, distinction: 25, question: 1, paragraph: 2 });
    expect(scotusPlaceOf('I Op. Ox., 3, 1, 5')).toEqual({ book: 1, distinction: 3, question: 1, paragraph: 5 });
    expect(scotusPlaceOf('in II, dist. xxvii')).toEqual({ book: 2, distinction: 27 });
    expect(scotusPlaceOf('Prol., qu. I, art. 2, n. 14')).toEqual({ prologue: true, question: 1, paragraph: 14 });
    expect(scotusPlaceOf('VI, 1, n. 8', 12)).toEqual({ book: 6, distinction: 1, paragraph: 8 });
  });

  it('knows the work by its title', () => {
    expect(scotusWork('Reportata Parisiensia', 'IV, d. 49')).toBe('reportata');
    expect(scotusWork('Opus Oxoniense', '1, d. 3')).toBe('oxoniense');
    expect(scotusWork('Commentary on the Sentences', 'in II, dist. xxvii')).toBe('oxoniense');
    expect(scotusWork('Quodlibeta', 'q. 6')).toBe('quodlibeta');
    expect(scotusWork('Metaphysics', 'VI, 1, n. 8')).toBe('metaphysics');
  });
});

describe('scotusPlace', () => {
  // the works' pages, as their places read: Ox. I 3-13, and the Quodlibeta
  const rows: Record<string, { parts: CitationPart[] }[]> = {
    'scotus-opus-oxoniense-i-3-13': [
      { parts: [{ type: 'book', value: 1 }, { type: 'distinction', value: 3 }, { type: 'question', value: 3 }] },
    ],
    'scotus-quodlibeta-1-13': [{ parts: [{ type: 'question', value: 6 }] }],
  };
  const pagesOf = (id: string) => rows[id] ?? [];

  it('points a citation by its Vivès page at the work on it', () => {
    expect(scotusPlace({ author: 'Duns Scotus', title: 'Opus Oxoniense', location: 'I, d. 3, q. 3, n. 24; IX, 148b', raw: '' }, SCOTUS_WORKS, pagesOf))
      .toEqual({ bookId: 'scotus-opus-oxoniense-i-3-13', places: [[{ type: 'page', value: 148 }]] });
  });

  it('points one by its place at the volume with it', () => {
    expect(scotusPlace({ author: 'Duns Scotus', title: 'Opus Oxoniense', location: '1, d. 3, q. 3, n. 2', raw: '' }, SCOTUS_WORKS, pagesOf))
      .toEqual({
        bookId: 'scotus-opus-oxoniense-i-3-13',
        places: [[{ type: 'book', value: 1 }, { type: 'distinction', value: 3 }, { type: 'question', value: 3 }]],
      });
    expect(scotusPlace({ author: 'Scotus', title: 'Quodlibet', location: 'question 6', raw: '' }, SCOTUS_WORKS, pagesOf))
      .toEqual({ bookId: 'scotus-quodlibeta-1-13', places: [[{ type: 'question', value: 6 }]] });
  });

  it('points no citation of another Scot', () => {
    expect(scotusPlace({ author: 'Scot Erigène', title: '', location: 'col. 1129 A', raw: '' }, SCOTUS_WORKS, pagesOf)).toBeUndefined();
  });
});
