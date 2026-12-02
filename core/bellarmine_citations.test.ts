import { describe, expect, it } from '@jest/globals';
import { BELLARMINE_AUTHOR, bellarminePlace, bellarmineWorkNamed, bookAndChapter, naplesPlace } from './bellarmine_citations.ts';
import { BELLARMINE_WORKS } from './bellarmine_works.ts';
import type { CitationPart } from './summa_thml.ts';

const at = (...values: [string, number][]): { parts: CitationPart[] } => ({
  parts: values.map(([type, value]) => ({ type, value })),
});

// Each work's pages' places, a few of them
const PAGES: Record<string, { parts: CitationPart[] }[]> = {
  'bellarmine-de-eucharistia':          [at(['book', 4], ['chapter', 20]), at(['book', 6], ['chapter', 27])],
  'bellarmine-de-membris-ecclesiae':    [at(['book', 3], ['chapter', 5])],
  'bellarmine-de-justificatione':       [at(['book', 5], ['chapter', 7])],
  'bellarmine-de-poenitentia':          [at(['book', 4], ['chapter', 9])],
  'bellarmine-de-matrimonio':           [at(['chapter', 23]), at(['chapter', 14])],
  'bellarmine-de-amissione-gratiae':    [at(['book', 5], ['chapter', 1]), at(['book', 4], ['chapter', 3])],
  'bellarmine-de-ecclesia-triumphante': [at(['book', 2], ['chapter', 22])],
  'bellarmine-de-gratia-primi-hominis': [at(['chapter', 1])],
  'bellarmine-de-conciliis-et-ecclesia': [at(['book', 3], ['chapter', 2])],
};

const place = (author: string, title: string, location: string, raw = '') => (
  bellarminePlace({ author, title, location, raw }, BELLARMINE_WORKS, (id) => PAGES[id] ?? [])
);
const parts = (author: string, title: string, location: string, raw = '') => (
  place(author, title, location, raw)?.places[0]?.map((p) => `${ p.type } ${ p.value }`)
);

describe('BELLARMINE_AUTHOR', () => {
  it('names Bellarmine as citations do', () => {
    ['Bellarmine', 'Card. Bellarmine', 'S. Robertus Bellarminus', 'Bellarm.', 'Bellarmin']
      .forEach((name) => expect(BELLARMINE_AUTHOR.test(name)).toBe(true));
    expect(BELLARMINE_AUTHOR.test('Robert Grosseteste')).toBe(false);
  });
});

describe('naplesPlace', () => {
  it('reads a volume and page of the Naples edition, after its name', () => {
    expect(naplesPlace('De Controversiis, III, 2 (Opera Omnia Bellarmini [Neapoli, 1856], II, 75)'))
      .toEqual({ volume: 2, page: 75 });
    expect(naplesPlace('lib. III, q. IX. (Ed. of Naples, 1858), IV, pp. 132-133')).toEqual({ volume: 4, page: 132 });
    expect(naplesPlace('Concio XLIII (Opera Omnia [Parisiis, 1873], IX, 378-80)')).toBeUndefined();
    expect(naplesPlace('De Iustificatione, V, 7')).toBeUndefined();
  });
});

describe('bellarminePlace', () => {
  it('points a citation at the Controversy its title names, with its book and chapter', () => {
    expect(place('Bellarmine', 'De Iustificatione', 'V, 7')).toEqual({
      bookId: 'bellarmine-de-justificatione', places: [[{ type: 'book', value: 5 }, { type: 'chapter', value: 7 }]],
    });
    expect(parts('Bellarmine', 'Controversiæ ; De Sacr. Euch.', 'lib. iv., cap 20')).toEqual(['book 4', 'chapter 20']);
    // (its tome, not its book: no book, no place)
    expect(place('Bellarmin', 'Controversiae', 'tom. IV. De amiss. grat., cap. 11')).toBeUndefined();
    expect(parts('Bellarmin', 'De amiss. grat.', '1. 5, c. 1—3')).toEqual(['book 5', 'chapter 1']);
    expect(bookAndChapter('1, i, c. 4')).toEqual({ book: 1, chapter: 4 });
  });

  it('reads a book cited by its own title as that book of its Controversy', () => {
    expect(parts('Bellarm.', 'De Missa', '1. 2, c. 27')).toEqual(['book 6', 'chapter 27']);
    expect(place('Bellarmine', 'De Laicis', 'ch. 5')?.bookId).toBe('bellarmine-de-membris-ecclesiae');
    expect(parts('Bellarmine', 'De Laicis', 'ch. 5')).toEqual(['book 3', 'chapter 5']);
    expect(parts('Bellarmine', 'De Imag.', 'II, 22')).toEqual(['book 2', 'chapter 22']);
    expect(parts('Bellarmtnus', 'De ecclesia militante', 'c. 2')).toEqual(['book 3', 'chapter 2']);
    expect(place('Bellarmine', 'De Poenit.', 'IV, c. 9')?.bookId).toBe('bellarmine-de-poenitentia');
  });

  it('reads the chapter of a work in a single book, its book\'s numeral before it or not', () => {
    expect(parts('Bellarmine', 'De Matrimonio', 'I, 23')).toEqual(['chapter 23']);
    expect(parts('S. Robertus Bellarminus', 'Opera Omnia', 'III, De Matrimonio, c. 14 ad fm.')).toEqual(['chapter 14']);
    expect(parts('Bellarmin', 'Controversiae De gratia primi hominis', 'c. 1. 5. 6.')).toEqual(['chapter 1']);
  });

  it('points a page of the Naples edition at the work there', () => {
    expect(place('Bellarmine', 'De Controversiis Christianae Fidei', 'III, 2 (Opera Omnia, II, 75)',
      'De Controversiis Christianae Fidei, III, 2 (Opera Omnia Bellarmini [Neapoli, 1856], II, 75)')).toEqual({
      bookId: 'bellarmine-de-conciliis-et-ecclesia', places: [[{ type: 'page', value: 75 }]],
    });
  });

  it('leaves others\' citations, and those naming none of his works', () => {
    expect(place('Franzelin', 'De Sacramentis', 'II, 23')).toBeUndefined();
    expect(place('Bellarmine', 'In Psalmos', 'Ps. 21')).toBeUndefined();
    expect(place('Bellarmine', 'Concio XLIII, De Nativitate Beatae Mariae Virginis', 'IX, 378-80')).toBeUndefined();
  });
});

describe('bellarmineWorkNamed', () => {
  it('names the work a citation\'s title names, with no place given', () => {
    const named = (title: string, location = '') => (
      bellarmineWorkNamed({ author: 'Bellarmine', title, location, raw: '' }, BELLARMINE_WORKS)
    );
    expect(named('Controversiarum de membris ecclesiae')).toBe('bellarmine-de-membris-ecclesiae');
    expect(named('Controversiae', 'tom. IV. De amiss. grat., cap. 11')).toBe('bellarmine-de-amissione-gratiae');
    expect(named('Concio XLIII, De Nativitate Beatae Mariae Virginis')).toBeUndefined();
  });
});
