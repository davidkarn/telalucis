import { describe, expect, it } from 'vitest';
import { liguoriPlaces, liguoriWork } from './liguori_citations.ts';

const held = new Set(['liguori-theologia-moralis', 'liguori-praxis-confessarii']);

const cite = (c: Partial<{ author: string, title: string, location: string, raw: string }>) => ({
  author: '', title: '', location: '', raw: '', ...c,
});

describe('liguoriWork', () => {
  it('reads the work cited, the Theologia Moralis when untitled but by number', () => {
    expect(liguoriWork(cite({ author: 'St. Alphonsus', raw: 'St. Alphonsus, 3, n. 466.' }), held))
      .toBe('liguori-theologia-moralis');
    expect(liguoriWork(cite({ author: 'S. Alphonsus', title: 'Theol. Mor.', raw: 'S. Alph. Theol. Mor. l. 6, n. 432' }), held))
      .toBe('liguori-theologia-moralis');
    expect(liguoriWork(cite({ author: 'Liguori', title: 'Praxis Confessarii', raw: 'Praxis Conf. n. 12' }), held))
      .toBe('liguori-praxis-confessarii');
  });

  it('leaves his other works, and others\' citations', () => {
    expect(liguoriWork(cite({ author: 'St. Alphonsus', title: 'Glories of Mary', raw: 'Glories of Mary, p. 12' }), held))
      .toBeUndefined();
    expect(liguoriWork(cite({ author: 'Suarez', title: 'de Religione', raw: 'Suarez, de Religione, III, l. 1, c. 4, n. 10' }), held))
      .toBeUndefined();
  });
});

describe('liguoriPlaces', () => {
  it('reads a book and number, or a number', () => {
    expect(liguoriPlaces(cite({ location: '3, n. 484', raw: 'St. Alphonsus, Theol. Mor. 3, n. 484.' }), 'liguori-theologia-moralis'))
      .toEqual([[{ type: 'book', value: 3 }, { type: 'position', value: 484 }]]);
    expect(liguoriPlaces(cite({ raw: 'S. Alph. Theol. Mor. lib. VI, n. 432' }), 'liguori-theologia-moralis'))
      .toEqual([[{ type: 'book', value: 6 }, { type: 'position', value: 432 }]]);
    expect(liguoriPlaces(cite({ raw: 'Praxis Conf. n. 12' }), 'liguori-praxis-confessarii'))
      .toEqual([[{ type: 'position', value: 12 }]]);
    expect(liguoriPlaces(cite({ raw: 'St. Alphonsus, Moral Theology, Vol. VI, No. 326.' }), 'liguori-theologia-moralis'))
      .toEqual([[{ type: 'book', value: 6 }, { type: 'position', value: 326 }]]);
    expect(liguoriPlaces(cite({ raw: 'S. Alph., Lib. vi, 514.' }), 'liguori-theologia-moralis'))
      .toEqual([[{ type: 'book', value: 6 }, { type: 'position', value: 514 }]]);
  });

  it('reads a treatise cited by its title as its book', () => {
    const c = cite({ author: 'St. Alphonsus', title: 'de Poentitentia', raw: 'St. Alphonsus, de Poenitentia, n. 459.' });
    expect(liguoriWork(c, held)).toBe('liguori-theologia-moralis');
    expect(liguoriPlaces(c, 'liguori-theologia-moralis')).toEqual([[{ type: 'book', value: 6 }, { type: 'position', value: 459 }]]);
  });
});
