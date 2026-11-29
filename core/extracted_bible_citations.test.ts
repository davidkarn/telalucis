import { describe, expect, it } from '@jest/globals';
import { extractedBiblePlaces, isBibleCitation, namesBible, titleBook } from './extracted_bible_citations.ts';

// Matthew 5, 11 and 19 and Ezechiel 29 (books 47 and 31)
const ROWS = [[47, 5], [47, 11], [47, 19], [31, 29]].map(([book, chapter]) => ({
  parts: [{ type: 'book', value: book! }, { type: 'chapter', value: chapter! }],
}));

const at = (book: number, chapter: number, verse?: number) => [
  { type: 'book', value: book }, { type: 'chapter', value: chapter },
  ...(verse === undefined ? [] : [{ type: 'verse', value: verse }]),
];

describe('titleBook', () => {
  it('reads the book a title names in the Douay canon', () => {
    expect(titleBook('Matthew')).toBe(47);
    expect(titleBook('1 Corinthians')).toBe(53);
    expect(titleBook('Isaiah')).toBe(27);
    expect(titleBook('I John')).toBe(69);
    expect(titleBook('Gospel of St. John')).toBe(50);
    expect(titleBook('Bible reference')).toBeNull();
  });
});

describe('isBibleCitation', () => {
  it('knows the Bible by its names, not those of others', () => {
    expect(isBibleCitation('Bible')).toBe(true);
    expect(isBibleCitation('Holy Scripture')).toBe(true);
    expect(isBibleCitation('Anastasius Bibliothecarius')).toBe(false);
  });
});

describe('extractedBiblePlaces', () => {
  it('keeps the extraction\'s places when they\'re Douay places', () => {
    const groups = [at(31, 29, 6)];
    expect(extractedBiblePlaces({ title: 'Ezechiel', location: '29, 6', raw: 'Ezech., 29, 6', groups }, ROWS))
      .toEqual([{ raw: '29, 6', parts: at(31, 29, 6) }]);
  });

  it('reads them from the title and location when the extraction left out the book', () => {
    const groups = [[{ type: 'chapter', value: 11 }, { type: 'verse', value: 21 }]];
    expect(extractedBiblePlaces({ title: 'Matthew', location: 'xi. 21, 22', raw: '', groups }, ROWS)
      .map((g) => g.parts)).toEqual([at(47, 11, 21), at(47, 11, 22)]);
    expect(extractedBiblePlaces({ title: 'Matthew', location: '5:48', raw: '', groups: [] }, ROWS)
      .map((g) => g.parts)).toEqual([at(47, 5, 48)]);
    expect(extractedBiblePlaces({ title: 'Matthew', location: '19', raw: '', groups: [] }, ROWS)
      .map((g) => g.parts)).toEqual([at(47, 19)]);
  });

  it('reads none on no chapter of the Bible held, or with no book', () => {
    expect(extractedBiblePlaces({ title: 'Matthew', location: '40, 2', raw: '', groups: [] }, ROWS)).toEqual([]);
    expect(extractedBiblePlaces({ title: 'Bible reference', location: '32, 6', raw: '', groups: [] }, ROWS)).toEqual([]);
  });
});

describe('titleBook, other names', () => {
  it('reads the names the Douay canon gives otherwise', () => {
    expect(titleBook('Revelation')).toBe(73);
    expect(titleBook('Canticle of Canticles')).toBe(24);
    expect(titleBook('2 Maccabees')).toBe(46);
    expect(titleBook('1 Chronicles')).toBe(13);
    expect(titleBook('First Kings')).toBe(9);
  });
});

describe('namesBible', () => {
  it('knows the Bible and its books, not other works', () => {
    expect(namesBible('')).toBe(true);
    expect(namesBible('New Testament')).toBe(true);
    expect(namesBible('Psalms')).toBe(true);
    expect(namesBible('Chartul.')).toBe(false);
    expect(namesBible('Enchiridion Biblicum')).toBe(false);
  });
});
