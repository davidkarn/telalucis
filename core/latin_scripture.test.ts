import { describe, expect, it } from '@jest/globals';
import { scriptureCitations, scriptureReferences } from './latin_scripture.ts';

const read = (inner: string) => scriptureReferences(inner).map((r) => `${ r.book } ${ r.chapter }${ r.verses.length > 0 ? `:${ r.verses.join(',') }` : '' }`);

describe('scriptureReferences', () => {
  it('reads Migne\'s references: book, Roman chapter, verse', () => {
    expect(read('Gen. VII')).toEqual(['1 7']);
    expect(read('Psal. CXVIII, 105')).toEqual(['21 118:105']);
    expect(read('I Cor. XI, 3')).toEqual(['53 11:3']);
    expect(read('III Reg. XVII; Matth. V, 3-5')).toEqual(['11 17', '47 5:3,4,5']);
    expect(read('Joan. I')).toEqual(['50 1']);
  });

  it('leaves other works\' references alone', () => {
    expect(read('Ethic. II, 1')).toEqual([]);
    expect(read('lib. II, cap. 4')).toEqual([]);
    expect(read('Gen. VII; Aug. de Civ. Dei XV')).toEqual([]);
  });
});

describe('scriptureCitations', () => {
  it('reads a block\'s parentheses as citations of the Bible', () => {
    const cited = scriptureCitations('pl-175-29-x', 3, '<p>Tolles septena (Gen. VII.) Hic notat numerum.</p>');
    expect(cited.map((c) => [c.author, c.title, c.location, c.source.footnotePage])).toEqual([['Bible', 'Genesis', '7', 3]]);
  });
});
