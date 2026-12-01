import { describe, expect, it } from '@jest/globals';
import { ALBERT_AUTHOR, albertPlace, borgnetPlace } from './albert_citations.ts';
import { ALBERT_WORKS } from './albert_works.ts';
import type { CitationPart } from './summa_thml.ts';

const at = (...values: [string, number][]): { parts: CitationPart[] } => ({
  parts: values.map(([type, value]) => ({ type, value })),
});

// The volumes' places: book 1's distinctions 1-25 and 26-48, book 3's
const PAGES: Record<string, { parts: CitationPart[] }[]> = {
  'albert-in-i-sententiarum-1-25':   [at(['book', 1], ['distinction', 3], ['article', 18])],
  'albert-in-i-sententiarum-26-48':  [at(['book', 1], ['distinction', 30], ['article', 4], ['quaestiuncula', 1])],
  'albert-in-iii-sententiarum-1-40': [
    at(['book', 3], ['distinction', 3], ['article', 4]), at(['book', 3], ['distinction', 26], ['article', 2]),
  ],
};

const place = (author: string, title: string, location: string, raw = '', commented?: CitationPart[]) => (
  albertPlace({ author, title, location, raw }, ALBERT_WORKS, (id) => PAGES[id] ?? [], commented)
);

describe('ALBERT_AUTHOR', () => {
  it('names Albert the Great as citations do, not Albert of Saxony', () => {
    ['B. Albert.', 'St. Albert the Great', 'Albertus Magnus', 'S. Alberti M.', 'B. Albertus', 'Albert']
      .forEach((name) => expect(ALBERT_AUTHOR.test(name)).toBe(true));
    ['Albert of Saxony', 'Albertus de Saxonia', 'Master Albert', 'Albert Einstein']
      .forEach((name) => expect(ALBERT_AUTHOR.test(name)).toBe(false));
  });
});

describe('borgnetPlace', () => {
  it('reads a volume and page of the edition', () => {
    expect(borgnetPlace('III Sent. 3. 4. arg. 3 (Op. omnia [ed. Borgnet] 28. 46b)')).toEqual({ volume: 28, page: 46 });
    expect(borgnetPlace('d. 24, F, a. 10, sol. (Borgnet edition: XXVII, 408)')).toEqual({ volume: 27, page: 408 });
    expect(borgnetPlace('III Sent. d. 3. a. 14')).toBeUndefined();
  });
});

describe('albertPlace', () => {
  it('points a volume and page at the work there', () => {
    expect(place('St. Albert the Great', 'III Sent.', '3. 4. arg. 3 (Op. omnia [ed. Borgnet] 28. 46b)')).toEqual({
      bookId: 'albert-in-iii-sententiarum-1-40', places: [[{ type: 'page', value: 46 }]],
    });
  });

  it('points a place in the Commentary at the volume with its distinction', () => {
    expect(place('B. Albert.', 'III. Sent.', 'd. 3. a. 4')?.bookId).toBe('albert-in-iii-sententiarum-1-40');
    expect(place('St. Albert', 'In I Sent.', 'd. 30, a. 4, quaestiunc. 1')).toEqual({
      bookId: 'albert-in-i-sententiarum-26-48',
      places: [[
        { type: 'book', value: 1 }, { type: 'distinction', value: 30 }, { type: 'article', value: 4 },
        { type: 'quaestiuncula', value: 1 },
      ]],
    });
  });

  it('reads "hic" as the distinction commented on where the footnote is', () => {
    const commented = [{ type: 'book', value: 1 }, { type: 'distinction', value: 3 }];
    expect(place('B. Albert.', 'Sentences', 'hic a. 18', 'B. Albert., hic a. 18', commented)?.places).toEqual([[
      { type: 'book', value: 1 }, { type: 'distinction', value: 3 }, { type: 'article', value: 18 },
    ]]);
  });

  it('leaves others\' citations, and his other works\' without volume and page', () => {
    expect(place('Albert of Saxony', 'In I Sent.', 'd. 3')).toBeUndefined();
    expect(place('St. Albert', 'Summa de Creaturis', 'q. 70 a. 5')).toBeUndefined();
  });
});
