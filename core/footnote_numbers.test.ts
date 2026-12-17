import { describe, expect, it } from '@jest/globals';
import type { SuryaPage } from '../types.ts';
import { articleRuns, correctedFootnoteNumbers, fitted, runStarts } from './footnote_numbers.ts';

const block = (label: string, html: string, reading_order: number) => ({
  label, html, reading_order, polygon: [], confidence: 1, raw_label: label, skipped: false,
  error: false, bbox: [0, 0, 0, 0],
}) as unknown as SuryaPage['blocks'][number];

// A page whose text has these markers and whose notes these numbers
const page = (n: number, markers: number[], notes: number[]): SuryaPage => ({
  page:       n,
  image_bbox: [0, 0, 0, 0],
  blocks:     [
    block('PageHeader', '<p>THE CATHOLIC HISTORICAL REVIEW <sup>7</sup></p>', 0),
    block('Text', `<p>${ markers.map((m) => `text<sup>${ m }</sup>`).join(' ') }</p>`, 1),
    ...notes.map((m, i) => block('Footnote', `<p><sup>${ m }</sup> Ibid., p. ${ i }.</p>`, 2 + i)),
  ],
});

const numbers = (p: SuryaPage) => ({
  markers: [...p.blocks[1]!.html.matchAll(/<sup>(\d+)<\/sup>/g)].map((m) => Number(m[1])),
  notes:   p.blocks.slice(2).map((b) => Number(/<sup>(\d+)<\/sup>/.exec(b.html)![1])),
});

// Pages whose notes and markers both read these numbers
const read = (...pages: number[][]) => pages.map((ns) => ({ notes: ns, markers: ns }));

describe('runStarts', () => {
  it('goes on from page to page', () => {
    expect(runStarts(read([30], [31, 32], [33]))).toEqual([30, 31, 33]);
  });

  it('goes on through numbers misread further back, a page or two of them', () => {
    expect(runStarts(read([27, 28, 29], [20], [21, 22, 23], [34, 35]))).toEqual([27, 30, 31, 34]);
    expect(runStarts(read([55, 56, 57], [55, 56, 50], [61]))).toEqual([55, 58, 61]);
  });

  it('starts again at 1, for a new article', () => {
    expect(runStarts(read([62, 63], [1], [2, 3]))).toEqual([62, 1, 2]);
  });

  it('jumps to a run the pages after it go on with, with notes missed before it', () => {
    expect(runStarts(read([10, 11], [12], [20, 21], [22, 23], [24]))).toEqual([10, 12, 20, 22, 24]);
  });

  it('starts again where an article\'s first notes are misread, from the pages after', () => {
    expect(runStarts(read([118, 119], [7, 2], [3, 4], [5]))).toEqual([118, 1, 3, 5]);
  });
});

describe('correctedFootnoteNumbers', () => {
  it('puts right the numbers misread in a run, in the notes and the text', () => {
    const { pages, corrected } = correctedFootnoteNumbers([
      page(1, [46, 47, 48], [46, 47, 48]),
      page(2, [40, 50, 57, 52, 53, 54], [40, 51, 52, 53, 54, 54]),
      page(3, [55, 56, 57], [55, 56, 57]),
      page(4, [55, 56, 50], [55, 56, 50]),
    ]);

    expect(pages.map(numbers)).toEqual([
      { markers: [46, 47, 48], notes: [46, 47, 48] },
      { markers: [49, 50, 51, 52, 53, 54], notes: [49, 50, 51, 52, 53, 54] },
      { markers: [55, 56, 57], notes: [55, 56, 57] },
      { markers: [58, 59, 60], notes: [58, 59, 60] },
    ]);
    // the notes renumbered, a note and its marker counting once
    expect(corrected).toBe(5 + 3);
  });

  it('leaves the running heads\' numbers, and the pages read right, as they are', () => {
    const pages = [page(1, [1, 2], [1, 2]), page(2, [3], [3])];
    const out   = correctedFootnoteNumbers(pages);

    expect(out.pages[0]).toBe(pages[0]);
    expect(out.pages[1]).toBe(pages[1]);
    expect(out.corrected).toBe(0);
  });

  it('leaves a page whose notes and markers don\'t come to as many, going on after it', () => {
    const { pages } = correctedFootnoteNumbers([
      page(1, [10, 11], [10, 11]),
      page(2, [12, 13], [12, 18, 14]),
      page(3, [20], [20]),
    ]);

    expect(numbers(pages[1]!)).toEqual({ markers: [12, 13], notes: [12, 18, 14] });
    expect(numbers(pages[2]!)).toEqual({ markers: [15], notes: [15] });
  });

  it('renumbers notes numbered without <sup>, and only their numbers', () => {
    const notes = (n: number) => ({
      page: 1, image_bbox: [0, 0, 0, 0] as [number, number, number, number],
      blocks: [
        block('Text', `<p>a<sup>${ n }</sup> b<sup>${ n + 1 }</sup></p>`, 0),
        block('Footnote', `<p>${ n } See p. 12.</p><p>${ n + 1 }) Ibid.</p>`, 1),
      ],
    });
    const { pages } = correctedFootnoteNumbers([page(0, [8], [8]), notes(20)]);

    expect(pages[1]!.blocks[0]!.html).toBe('<p>a<sup>9</sup> b<sup>10</sup></p>');
    expect(pages[1]!.blocks[1]!.html).toBe('<p>9 See p. 12.</p><p>10) Ibid.</p>');
  });
});

describe('articleRuns', () => {
  it('cuts a page\'s numbers where an article\'s start again at 1', () => {
    expect(articleRuns({ notes: [32, 33, 1, 2], markers: [32, 33, 1, 2] })).toEqual([
      { notes: [32, 33], markers: [32, 33] },
      { notes: [1, 2], markers: [1, 2] },
    ]);
  });

  it('keeps a page starting at 1 as one run', () => {
    expect(articleRuns({ notes: [1, 2], markers: [1, 2] })).toEqual([{ notes: [1, 2], markers: [1, 2] }]);
  });
});

describe('correctedFootnoteNumbers, with an article starting on a page', () => {
  it('leaves the new article\'s notes numbered from 1', () => {
    const { pages } = correctedFootnoteNumbers([
      page(1, [30, 31], [30, 31]), page(2, [32, 33, 1, 2], [32, 33, 1, 2]), page(3, [3], [8]),
    ]);

    expect(numbers(pages[1]!)).toEqual({ markers: [32, 33, 1, 2], notes: [32, 33, 1, 2] });
    expect(numbers(pages[2]!)).toEqual({ markers: [3], notes: [3] });
  });
});

describe('fitted', () => {
  it('numbers a run read in order in order, its misread numbers too', () => {
    expect(fitted([40, 50, 57, 52, 53, 54], [49, 50, 51, 52, 53, 54])).toEqual([49, 50, 51, 52, 53, 54]);
    expect(fitted([40, 51, 52, 53, 54, 54], [49, 50, 51, 52, 53, 54])).toEqual([49, 50, 51, 52, 53, 54]);
    expect(fitted([55, 56, 50], [58, 59, 60])).toEqual([58, 59, 60]);
    expect(fitted([8, 4, 5, 6, 7, 8], [3, 4, 5, 6, 7, 8])).toEqual([3, 4, 5, 6, 7, 8]);
    expect(fitted([18, 17, 18], [16, 17, 18])).toEqual([16, 17, 18]);
    expect(fitted([23, 24, 24, 25], [23, 24, 25, 26])).toEqual([23, 24, 25, 26]);
  });

  it('keeps the right numbers where they are, read out of order (two columns)', () => {
    expect(fitted([38, 42, 46, 39, 43, 47], [38, 39, 42, 43, 46, 47])).toEqual([38, 42, 46, 39, 43, 47]);
    expect(fitted([38, 42, 66, 39], [38, 39, 42, 46])).toEqual([38, 42, 46, 39]);
    expect(fitted([67, 68, 71, 73, 75, 68, 70, 72, 74, 76], [67, 68, 69, 70, 71, 72, 73, 74, 75, 76]))
      .toEqual([67, 68, 71, 73, 75, 69, 70, 72, 74, 76]);
  });
});

describe('correctedFootnoteNumbers, on two columns', () => {
  it('leaves the markers read a column at a time where they are', () => {
    const { pages, corrected } = correctedFootnoteNumbers([
      page(1, [36, 37], [36, 37]), page(2, [38, 40, 39, 41], [38, 39, 40, 41]),
    ]);

    expect(numbers(pages[1]!)).toEqual({ markers: [38, 40, 39, 41], notes: [38, 39, 40, 41] });
    expect(corrected).toBe(0);
  });
});
