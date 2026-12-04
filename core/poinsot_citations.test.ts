import { describe, expect, it } from 'vitest';
import { poinsotPlaces, poinsotWork } from './poinsot_citations.ts';

const held = new Set(['poinsot-cursus-theologicus', 'poinsot-ars-logica', 'poinsot-naturalis-philosophia']);
const cite = (raw: string, location = '') => ({ author: 'John of St. Thomas', title: '', location, raw });
const T    = 'poinsot-cursus-theologicus';

describe('poinsotWork', () => {
  it('tells the works apart', () => {
    expect(poinsotWork(cite('John of St. Thomas, on Ia, q. 19, disp. 5, a. 6, n. 67'), held)).toBe(T);
    expect(poinsotWork(cite('John of St. Thomas, Curs. Phil., log. ii, P. q. 27, a. 1'), held)).toBe('poinsot-ars-logica');
    expect(poinsotWork(cite('John of St. Thomas, Phil. Nat., P. IV, q. 6, a. 4.'), held)).toBe('poinsot-naturalis-philosophia');
    expect(poinsotWork({ ...cite('Suarez, De legibus, l. 1, c. 2'), author: 'Suarez' }, held)).toBeUndefined();
  });
});

describe('poinsotPlaces', () => {
  it('reads the Cursus Theologicus by part, question, disputation, article and number', () => {
    expect(poinsotPlaces(cite('John of St. Thomas, on Ia, q. 19, disp. 5, a. 6, n. 67'), T)).toEqual([[
      { type: 'part', value: 1 }, { type: 'question', value: 19 }, { type: 'disputation', value: 5 },
      { type: 'article', value: 6 }, { type: 'position', value: 67 },
    ]]);
    expect(poinsotPlaces(cite('Joannes a S. Thoma 1. 2. q. 18. disp. II. art. 2.'), T)[0]).toEqual([
      { type: 'part', value: 2 }, { type: 'question', value: 18 }, { type: 'disputation', value: 2 },
      { type: 'article', value: 2 },
    ]);
    expect(poinsotPlaces(cite('Curs. theol., ii-ii, q. 1. disp. 2, a. 1, n. 24 (Vives, vol. vii).'), T)[0]![0])
      .toEqual({ type: 'part', value: 3 });
  });

  it('reads Vivès\'s tome and page', () => {
    expect(poinsotPlaces(cite('Cursus Theologicus, (edit. Vivès), T. VII, disp. 21, a. 1, p. 744b.'), T))
      .toContainEqual([{ type: 'volume', value: 7 }, { type: 'page', value: 744 }]);
    expect(poinsotPlaces(cite('Cursus Theol., ed. Vivès, op. cit., I-II, d. 5, a. 5; 5, 513'), T))
      .toContainEqual([{ type: 'volume', value: 5 }, { type: 'page', value: 513 }]);
  });

  it('reads the Cursus Philosophicus by part, question and article', () => {
    expect(poinsotPlaces(cite('John of St. Thomas, Phil. Nat., P. IV, q. 6, a. 4.'), 'poinsot-naturalis-philosophia')).toEqual([[
      { type: 'part', value: 4 }, { type: 'question', value: 6 }, { type: 'article', value: 4 },
    ]]);
  });
});
