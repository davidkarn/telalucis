import { describe, expect, it } from 'vitest';
import {
  alignSections, englishPlace, englishPlaces, latinGroups, latinPlaces, latinPsalm, numberOf, risingRun, romanValue,
} from './augustine_parallels.ts';

describe('romanValue and numberOf', () => {
  it('reads numerals, OCR\'s misreadings of them, and ordinals', () => {
    expect(romanValue('XLIV')).toBe(44);
    expect(romanValue('VH')).toBe(7);
    expect(romanValue('ab')).toBe(null);
    expect(numberOf('PRIMUM.')).toBe(1);
    expect(numberOf('DECIMUS TERTIUS')).toBe(13);
    expect(numberOf('12')).toBe(12);
  });
});

describe('latinPsalm', () => {
  it('numbers the English Bible\'s psalms as Augustine does', () => {
    expect(latinPsalm(2)).toBe(2);
    expect(latinPsalm(10)).toBe(9);
    expect(latinPsalm(37)).toBe(36);
    expect(latinPsalm(116)).toBe(114);
    expect(latinPsalm(150)).toBe(150);
  });
});

describe('risingRun', () => {
  it('leaves out numbers misread out of order', () => {
    expect(risingRun([8, 9, 10, 41, 12, 13, 46, 47, 48, 14, 15, 16, 17, 18])
      .map((i) => [8, 9, 10, 41, 12, 13, 46, 47, 48, 14, 15, 16, 17, 18][i]))
      .toEqual([8, 9, 10, 12, 13, 14, 15, 16, 17, 18]);
  });
});

describe('englishPlace', () => {
  it('reads a page\'s running heads', () => {
    expect(englishPlace(['Book I', 'Chapter 3'], '')).toEqual({ book: 1, chapter: 3 });
    expect(englishPlace(['Letter LXI'], '')).toEqual({ letter: 61 });
    expect(englishPlace(['Psalm XXXVII', 'Part 3'], '')).toEqual({ psalm: 36, part: 3 });
    expect(englishPlace(['Homily 3'], '')).toEqual({ tractate: 3 });
    expect(englishPlace([], 'title')).toBe(null);
  });

  it('numbers sermons as the Benedictines, after the one before when not given', () => {
    expect(englishPlaces([
      { heads: ['Sermon I'], text: '[LI. Ben.] Of the agreement' },
      { heads: ['Sermon II'], text: 'no number here' },
    ])).toEqual([{ sermon: 51 }, { sermon: 52 }]);
  });
});

describe('latinPlaces', () => {
  it('follows books, chapters and numbered paragraphs, misread numbers left out', () => {
    const places = latinPlaces([
      'LIBER PRIMUS.',
      'CAPUT PRIMUM. — 1. Præfatio. Quamvis in mediis',
      'tuis litteris intimasti. 2. Sed hoc dicunt',
      'CAPUT H. — 41. Objectio Pelagianorum',
      '3. Ac per hoc',
      'LIBER SECUNDUS.',
      'CAPUT PRIMUM. — 1. Quid hactenus',
    ]).map((p) => p.place);

    expect(places).toEqual([
      { book: 1 },
      { book: 1, chapter: 1, section: 1 },
      { book: 1, chapter: 1, section: 1 },
      { book: 1, chapter: 2, section: 2 },
      { book: 1, chapter: 2, section: 3 },
      { book: 2 },
      { book: 2, chapter: 1, section: 1 },
    ]);
  });

  it('numbers letters misread after the one before', () => {
    const letters = latinPlaces(['EPISTOLA XLV (a).', 'text', 'EPISTOLA XLVI.', 'EPISTOLA LXVII (a).', 'EPISTOLA XLVIII.'])
      .map((p) => p.place.letter);
    expect(letters).toEqual([45, 45, 46, 47, 48]);
  });
});

describe('alignSections', () => {
  const latin = latinPlaces([
    'CAPUT PRIMUM. — 1. Prima societas',
    'Quoniam unusquisque',
    'CAPUT II. — 2. De propagatione',
    '3. Illud nunc dicimus',
  ]).map((place, i) => ({ place, html: `<p>${ i }</p>` }));

  it('puts each section\'s Latin beside its English page', () => {
    const { placed, pages } = alignSections([
      { pageNumber: 2, place: { chapter: 1 }, from: 1, to: 3 },
      { pageNumber: 3, place: { chapter: 2 }, from: 1, to: 2 },
      { pageNumber: 4, place: { chapter: 3 }, from: 1, to: 2 },
    ], latin);

    // the English chapters are the Latin's numbered paragraphs: 3 found so
    expect(pages).toBe(3);
    expect(placed.map((p) => [p.pageNumber, p.position, p.html])).toEqual([
      [2, 0, '<p>0</p>'], [2, 1, '<p>1</p>'], [3, 0, '<p>2</p>'], [4, 0, '<p>3</p>'],
    ]);
    expect(placed[0]).toMatchObject({ fromPosition: 1, toPosition: 3 });
  });
});

describe('latinGroups', () => {
  it('leaves a chapter heading with its own text in its section, the next heading after it', () => {
    const places = latinPlaces([
      'SERMO XCVIII.',
      `CAPUT VII.— 7. Resurgendum celeriter a peccato. ${ 'Hæc ergo, charissimi, sic audiamus. '.repeat(8) }`,
      'SERMO XCIX.* (a).',
      'De verbis Evangelii Lucæ',
    ]);
    expect([...latinGroups(places, 'sermon').entries()]).toEqual([['r98', [0, 1]], ['r99', [2, 3]]]);
  });
});

describe('latinPlaces chapters', () => {
  it('numbers a chapter misread ahead of its place, and the chapters after it, as they are', () => {
    const chapters = latinPlaces(['CAPUT XLVI. — a', 'CAPUT XLVIII. — b', 'CAPUT XLVIII. — 14. c', 'CAPUT XLIX. — d'])
      .map((p) => p.place.chapter);
    expect(chapters).toEqual([46, 47, 48, 49]);
  });
});
