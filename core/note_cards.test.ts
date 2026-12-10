import { describe, expect, it } from '@jest/globals';
import { cardInches, cardLabel, layCards, type CardMeasure } from './note_cards.ts';

// Blocks as words; a card holding `room` words, a picture ('[img]') 4
const measure = (room: number): CardMeasure<string> => {
  const size = (b: string) => (b === '[img]' ? 4 : b.split(' ').length);
  return {
    fits:      (blocks) => blocks.reduce((n, b) => n + size(b), 0) <= room,
    cut:       (b, n) => (b === '[img]' ? null : [b.split(' ').slice(0, n).join(' '), b.split(' ').slice(n).join(' ')]),
    wordCount: (b) => (b === '[img]' ? 1 : b.split(' ').length),
  };
};

describe('layCards', () => {
  it('lays blocks on one card while they fit', () => {
    expect(layCards(['a b', 'c d e'], measure(10))).toEqual([['a b', 'c d e']]);
  });

  it('cuts a block between words, carrying the rest to the next card', () => {
    expect(layCards(['a b c', 'd e f g h i'], measure(6))).toEqual([['a b c', 'd e f'], ['g h i']]);
  });

  it('cuts a block too long for any card over as many as it takes', () => {
    expect(layCards(['1 2 3 4 5 6 7'], measure(3))).toEqual([['1 2 3'], ['4 5 6'], ['7']]);
  });

  it('carries a block to the next card whole rather than end a card with a word or two of it', () => {
    expect(layCards(['a b c d', 'e f g h'], measure(5))).toEqual([['a b c d'], ['e f g h']]);
  });

  it('carries what can\'t be cut to the next card, and lays one too big for any card alone', () => {
    expect(layCards(['a b', '[img]'], measure(5))).toEqual([['a b'], ['[img]']]);
    expect(layCards(['[img]', 'a'], measure(3))).toEqual([['[img]'], ['a']]);
  });

  it('makes one card of a note with nothing in it', () => {
    expect(layCards([], measure(5))).toEqual([[]]);
  });
});

describe('cardInches', () => {
  it('gives a card\'s width and height, either way round', () => {
    expect(cardInches('3x5', 'landscape')).toEqual({ width: 5, height: 3 });
    expect(cardInches('4x6', 'portrait')).toEqual({ width: 4, height: 6 });
  });
});

describe('cardLabel', () => {
  it('numbers the cards of a note that takes more than one', () => {
    expect(cardLabel('THEO-14', 0, 1)).toBe('THEO-14');
    expect(cardLabel('THEO-14', 1, 3)).toBe('THEO-14 · 2/3');
  });
});
