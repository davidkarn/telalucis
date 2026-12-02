import { describe, expect, it } from '@jest/globals';
import { ALBERT_AUTHOR, albertPlace, borgnetPlace, philosophyParts, summaPlace } from './albert_citations.ts';
import type { DivisionType } from './quaracchi_divisions.ts';
import { ALBERT_WORKS } from './albert_works.ts';
import type { CitationPart } from './summa_thml.ts';

const at = (...values: [string, number][]): { parts: CitationPart[] } => ({
  parts: values.map(([type, value]) => ({ type, value })),
});

// The volumes' places: book 1's distinctions 1-25 and 26-48, book 3's
const PAGES: Record<string, { parts: CitationPart[] }[]> = {
  'albert-in-i-sententiarum-1-25':   [at(['book', 1], ['distinction', 3], ['article', 18])],
  'albert-in-i-sententiarum-26-48':  [at(['book', 1], ['distinction', 30], ['article', 4], ['quaestiuncula', 1])],
  'albert-summa-theologiae-ii-1-67': [
    at(['part', 2], ['question', 4], ['member', 2], ['article', 5]), at(['part', 2], ['question', 20], ['article', 1]),
  ],
  'albert-summa-theologiae-ii-68-141': [at(['part', 2], ['question', 70])],
  'albert-summa-de-creaturis-ii':      [at(['part', 2], ['question', 70], ['article', 5])],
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
    expect(borgnetPlace('II, tr. 4, c. 12, B5.315a')).toEqual({ volume: 5, page: 315 });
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

describe('summaPlace', () => {
  it('reads the part, then question, member, article and particula, the treatise passed over', () => {
    expect(summaPlace('II, tr. 1, q. 4, m. 2, a. 5, part 3')).toEqual({
      part:  2,
      parts: [
        { type: 'question', value: 4 }, { type: 'member', value: 2 }, { type: 'article', value: 5 },
        { type: 'particula', value: 3 },
      ],
    });
    expect(summaPlace('2a q. 70 a. 5')).toEqual({
      part: 2, parts: [{ type: 'question', value: 70 }, { type: 'article', value: 5 }],
    });
  });
});

describe('albertPlace, of the Summae', () => {
  it('points a citation at the volume of the part with the question', () => {
    expect(place('St. Albert the Great', 'Summa Theologiae', 'II, tr. 1, q. 4, m. 2, a. 5, part 3')).toEqual({
      bookId: 'albert-summa-theologiae-ii-1-67',
      places: [[
        { type: 'part', value: 2 }, { type: 'question', value: 4 }, { type: 'member', value: 2 },
        { type: 'article', value: 5 },
      ]],
    });
    expect(place('B. Albert.', 'Summa', 'II, q. 70')?.bookId).toBe('albert-summa-theologiae-ii-68-141');
    expect(place('St. Albert', 'Summa de Creaturis', '2a q. 70 a. 5')?.bookId).toBe('albert-summa-de-creaturis-ii');
  });
});

describe('philosophyParts', () => {
  const BOOKS = ['book', 'treatise', 'chapter'] as const;
  const read  = (title: string, location: string, levels: readonly string[] = BOOKS) => (
    philosophyParts([...levels] as DivisionType[], title, location).map((p) => `${ p.type } ${ p.value }`)
  );

  it('reads the book in the title or place, the treatise and chapter labelled or in order', () => {
    expect(read('Lib. XI Metaph.', 'tr. I, c. 13, ed. cit., VI, 604')).toEqual(['book 11', 'treatise 1', 'chapter 13']);
    expect(read('De Anima', 'II, tr. 4, c. 12, B5.315a')).toEqual(['book 2', 'treatise 4', 'chapter 12']);
    expect(read('De animalibus', 'l. xvi, tr. ii, cc. i, viii-xi')).toEqual(['book 16', 'treatise 2', 'chapter 1']);
    expect(read('De Somno et Vigilia', 'I, 1, 2, B9.125a')).toEqual(['book 1', 'treatise 1', 'chapter 2']);
    expect(read('Physics', 'lib. 2, tract 1, c. 8.')).toEqual(['book 2', 'treatise 1', 'chapter 8']);
    expect(read('De Sensu et Sensato', 'tr. 3, c. 6, B9.91b', ['treatise', 'chapter'])).toEqual(['treatise 3', 'chapter 6']);
    expect(read('Meteorologica', 'II. Meteor. c. 41')).toEqual(['book 2']);
  });
});

describe('albertPlace, of the commentaries on Aristotle', () => {
  const pages: Record<string, { parts: CitationPart[] }[]> = {
    'albert-metaphysica':              [at(['book', 11], ['treatise', 1], ['chapter', 13])],
    'albert-de-anima':                 [at(['book', 2], ['treatise', 4], ['chapter', 12])],
    'albert-de-animalibus-xiii-xxvi':  [at(['book', 16], ['treatise', 1], ['chapter', 6])],
    'albert-de-animalibus-i-xii':      [at(['book', 1], ['treatise', 1], ['chapter', 1])],
    'albert-de-natura-et-origine-animae': [at(['treatise', 1], ['chapter', 1])],
    'albert-in-matthaeum-xxi-xxviii':     [at(['chapter', 25])],
    'albert-in-lucam-i-ix':               [at(['chapter', 1])],
  };
  const where = (author: string, title: string, location: string) => (
    albertPlace({ author, title, location, raw: '' }, ALBERT_WORKS, (id) => pages[id] ?? [])
  );

  it('points a citation at the work its title names, and the volume with the book', () => {
    expect(where('St. Albert', 'Lib. XI Metaph.', 'tr. I, c. 13, ed. cit., VI, 604')).toEqual({
      bookId: 'albert-metaphysica',
      places: [[{ type: 'book', value: 11 }, { type: 'treatise', value: 1 }, { type: 'chapter', value: 13 }]],
    });
    expect(where('Albertus Magnus', 'De Animalibus', 'Lib. XVI, Tract. I, cap. 6 et seq.')?.bookId)
      .toBe('albert-de-animalibus-xiii-xxvi');
    expect(where('B. Albert.', 'Comment. super II. de Anima', 'tr. 4. c. 12')?.bookId).toBe('albert-de-anima');
    expect(where('B. Albert.', 'De natura et origine animae', 'tr. 1, c. 1')?.bookId)
      .toBe('albert-de-natura-et-origine-animae');
    expect(where('Albert of Saxony', 'Physica', 'I, tr. 1, c. 1')).toBeUndefined();
  });

  it('points a citation of his commentaries on Scripture at the volume with the chapter', () => {
    expect(where('B. Albert.', 'In Matth.', '25, 31')).toEqual({
      bookId: 'albert-in-matthaeum-xxi-xxviii', places: [[{ type: 'chapter', value: 25 }]],
    });
    expect(where('Albertus Magnus', 'In Lucam', 'c. 1, v. 28')?.bookId).toBe('albert-in-lucam-i-ix');
  });
});
