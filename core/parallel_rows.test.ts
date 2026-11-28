import { describe, expect, it } from '@jest/globals';
import { parallelRows } from './parallel_rows.ts';

const at = (html: string, from: number | null, to: number | null = from) => ({ html, fromPosition: from, toPosition: to });

describe('parallelRows', () => {
  it('puts each parallel block level with the blocks of its range', () => {
    expect(parallelRows([0, 1, 2, 3], [at('a', 0), at('b', 1, 2), at('c', 1, 2), at('d', 3)])).toEqual({
      rows: [
        { positions: [0], parallel: ['a'] },
        { positions: [1, 2], parallel: ['b', 'c'] },
        { positions: [3], parallel: ['d'] },
      ],
      unaligned: [],
    });
  });

  it('gives blocks no range covers rows of their own', () => {
    expect(parallelRows([0, 1, 2], [at('b', 1)]).rows).toEqual([
      { positions: [0], parallel: [] },
      { positions: [1], parallel: ['b'] },
      { positions: [2], parallel: [] },
    ]);
  });

  it('widens a row to the ranges overlapping it', () => {
    expect(parallelRows([0, 1, 2, 3], [at('a', 0, 1), at('b', 1, 2)]).rows).toEqual([
      { positions: [0, 1, 2], parallel: ['a', 'b'] },
      { positions: [3], parallel: [] },
    ]);
  });

  it('gives apart the blocks matched only to the page, or to blocks not shown', () => {
    expect(parallelRows([1, 2], [at('whole', null), at('header', 0), at('b', 1)])).toEqual({
      rows: [{ positions: [1], parallel: ['b'] }, { positions: [2], parallel: [] }],
      unaligned: ['whole', 'header'],
    });
  });
});
