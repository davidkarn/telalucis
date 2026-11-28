import { describe, expect, it } from '@jest/globals';
import { alignRows, longestChain, wordsOf, type PrimaryBlock } from './parallel_alignment.ts';

const block = (pageNumber: number, position: number, text: string): PrimaryBlock => ({ pageNumber, position, text });

const BLOCKS = [
  block(1, 0, 'Article One: Whether truth is found principally in the intellect'),
  block(1, 1, 'It would seem that truth is not principally in the intellect but in things.'),
  block(1, 2, 'For Augustine says that the true is that which is, and this is in things.'),
  block(2, 0, 'On the contrary, the Philosopher says that the true and the false are in the mind.'),
  block(2, 1, 'I answer that truth is the adequation of thing and intellect, as Isaac says.'),
];

describe('wordsOf', () => {
  it('lower-cases and drops accents and punctuation', () => {
    expect(wordsOf('“Ætérnum,” said he—twice.')).toEqual(['æternum', 'said', 'he', 'twice']);
  });
});

describe('longestChain', () => {
  it('keeps the longest run of rows whose starts are in order', () => {
    // row 2 matches far ahead (a contents entry), the others in order
    expect(longestChain([[10], [20], [900], [30], [40]])).toEqual([10, 20, null, 30, 40]);
  });

  it('takes at most one start a row, the one keeping the chain longest', () => {
    expect(longestChain([[5], [50, 8], [9]])).toEqual([5, 8, 9]);
  });
});

describe('alignRows', () => {
  it('places each row beside the blocks it starts in, up to the next row\'s', () => {
    const { placed, found } = alignRows([
      { paragraphs: ['Utrum veritas principaliter sit in intellectu'], primaryText: 'Whether truth is found principally in the intellect' },
      { paragraphs: ['Videtur quod non...', 'Dicit enim Augustinus...'], primaryText: 'It would seem that truth is not principally in the intellect but in things. For Augustine says that the true is that which is' },
      { paragraphs: ['Sed contra...'], primaryText: 'On the contrary, the Philosopher says that the true and the false are in the mind.' },
      { paragraphs: ['Respondeo...'], primaryText: 'I answer that truth is the adequation of thing and intellect' },
    ], BLOCKS);

    expect(found).toBe(4);
    expect(placed.map((p) => [p.pageNumber, p.position, p.fromPosition, p.toPosition, p.html])).toEqual([
      [1, 0, 0, 0, 'Utrum veritas principaliter sit in intellectu'],
      [1, 1, 1, 2, 'Videtur quod non...'],
      [1, 2, 1, 2, 'Dicit enim Augustinus...'],
      [2, 0, 0, 0, 'Sed contra...'],
      [2, 1, 1, 1, 'Respondeo...'],
    ]);
  });

  it('puts a row not found beside the blocks no row found reaches', () => {
    const { placed, found } = alignRows([
      { paragraphs: ['Videtur quod non'], primaryText: 'It would seem that truth is not principally in the intellect' },
      { paragraphs: ['(nota)'], primaryText: 'a note the English leaves out' },
      { paragraphs: ['Respondeo'], primaryText: 'I answer that truth is the adequation of thing and intellect' },
    ], BLOCKS);

    expect(found).toBe(2);
    expect(placed.map((p) => [p.pageNumber, p.fromPosition, p.html])).toEqual([
      // the row before reaches only its block: the next, Augustine's, has no row of its own
      [1, 1, 'Videtur quod non'], [1, 2, '(nota)'], [2, 1, 'Respondeo'],
    ]);
  });

  it('places nothing when no row is found', () => {
    expect(alignRows([{ paragraphs: ['x'], primaryText: 'nothing like any of the blocks at all here' }], BLOCKS).placed).toEqual([]);
  });
});

describe('alignRows, rows not found', () => {
  const blocks = [
    block(1, 0, 'Reply to the first objection: the soul is a form and yet subsists.'),
    block(1, 1, 'Reply to the second objection: being belongs to it through itself alone.'),
    block(2, 0, 'ARTICLE 2. Is the human soul separated from the body in its being?'),
    block(2, 1, 'It seems that the human soul is separated from the body in its being.'),
  ];

  it('places them beside the blocks between the rows found around them', () => {
    const { placed } = alignRows([
      { paragraphs: ['Ad secundum'], primaryText: 'Reply to the second objection: being belongs to it through itself alone.' },
      { paragraphs: ['Secundo quaeritur'], primaryText: 'Second article: whether the soul is separate' },
      { paragraphs: ['Et videtur'], primaryText: 'It seems that the human soul is separated from the body in its being.' },
    ], blocks);

    expect(placed.map((p) => [p.html, p.pageNumber, p.fromPosition, p.toPosition])).toEqual([
      ['Ad secundum', 1, 1, 1], ['Secundo quaeritur', 2, 0, 0], ['Et videtur', 2, 1, 1],
    ]);
  });

  it('gives them to the row after when it opens a page and nothing lies between', () => {
    const { placed } = alignRows([
      { paragraphs: ['Ad secundum'], primaryText: 'Reply to the second objection: being belongs to it through itself alone.' },
      { paragraphs: ['Secundo quaeritur'], primaryText: 'Second article: whether the soul is separate' },
      { paragraphs: ['Et videtur'], primaryText: 'ARTICLE 2. Is the human soul separated from the body in its being? It seems that the human soul' },
    ], blocks);

    expect(placed.map((p) => [p.html, p.pageNumber, p.fromPosition])).toEqual([
      ['Ad secundum', 1, 1], ['Secundo quaeritur', 2, 0], ['Et videtur', 2, 0],
    ]);
  });
});

describe('alignRows, a row opening otherwise than its block', () => {
  it('starts it in the block its words are found in, not the block before', () => {
    const blocks = [
      block(4, 7, 'Although the soul’s act of existing belongs in a certain measure to the body, the body does not share it.'),
      block(5, 1, 'ARTICLE 2'),
      block(5, 2, 'WHETHER THE HUMAN SOUL, SO FAR AS ITS ACT OF EXISTING IS CONCERNED, IS SEPARATED FROM THE BODY'),
    ];
    const { placed } = alignRows([
      { paragraphs: ['Ad decimumoctavum'], primaryText: 'Although the soul’s act of existing belongs in a certain measure to the body, the body does not share it.' },
      { paragraphs: ['Secundo quaeritur'], primaryText: 'In the second article we examine this question: Whether the human soul, so far as its act of existing is concerned, is separated from the body.' },
    ], blocks);

    expect(placed.map((p) => [p.html, p.pageNumber, p.fromPosition])).toEqual([
      ['Ad decimumoctavum', 4, 7], ['Secundo quaeritur', 5, 2],
    ]);
  });
});
