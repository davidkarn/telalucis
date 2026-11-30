import { describe, expect, it } from '@jest/globals';
import { languageCounts, languageOfBlocks, languageOfCounts } from './text_language.ts';

const LATIN = 'Ad primum ergo dicendum quod non est in rebus, sed in intellectu; et ideo sic patet '
  + 'quod haec ratio non procedit, quia enim forma est actus materiae, ut dicitur in libro. ';
const ENGLISH = 'To the first, then, it must be said that it is not in things but in the intellect, '
  + 'and so it is clear that this argument does not follow, for the form is the act of matter. ';

const text = (html: string) => ({ label: 'Text', html });

describe('languageCounts', () => {
  it("counts a text's Latin and modern words", () => {
    expect(languageCounts('Et ideo the forma est')).toEqual({ latin: 2, modern: 1, words: 5 });
  });
});

describe('languageOfCounts', () => {
  it('tells nothing of too little text', () => {
    expect(languageOfCounts({ latin: 10, modern: 0, words: 40 })).toBeNull();
  });

  it('finds Latin only when nearly all its function words are', () => {
    expect(languageOfCounts({ latin: 95, modern: 5, words: 500 })).toBe('la');
    expect(languageOfCounts({ latin: 80, modern: 20, words: 500 })).toBeNull();
  });

  it('finds no Latin in a list with few of its words (an index)', () => {
    expect(languageOfCounts({ latin: 30, modern: 0, words: 2000 })).toBeNull();
  });
});

describe('languageOfBlocks', () => {
  it('finds a Latin text Latin', () => {
    expect(languageOfBlocks([text(`<p>${ LATIN.repeat(3) }</p>`)])).toBe('la');
  });

  it('finds no Latin in an English text quoting it, nor in a bilingual one', () => {
    expect(languageOfBlocks([text(ENGLISH.repeat(5)), text(LATIN)])).toBeNull();
    expect(languageOfBlocks([text(ENGLISH.repeat(3)), text(LATIN.repeat(3))])).toBeNull();
  });

  it('reads neither footnotes nor running heads', () => {
    expect(languageOfBlocks([
      text(LATIN.repeat(3)),
      { label: 'Footnote', html: ENGLISH.repeat(10) },
      { label: 'PageHeader', html: ENGLISH.repeat(10) },
    ])).toBe('la');
  });

  it('finds no Latin in French, which shares "et" and "est"', () => {
    const french = 'Il est clair que la forme est et demeure dans les choses, et pour cela on dit '
      + 'que le sens est dans la chose avec une raison. ';
    expect(languageOfBlocks([text(french.repeat(6))])).toBeNull();
  });
});
