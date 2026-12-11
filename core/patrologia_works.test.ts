import { describe, expect, it } from '@jest/globals';
import type { SuryaPage } from '../types.ts';
import type { ContentsEntry } from './patrologia_contents.ts';
import { patrologiaWorks, romanNumeral, uniqueWorkId, workId, type PatrologiaVolume } from './patrologia_works.ts';

const scan  = (page: number): SuryaPage => ({ page, blocks: [], image_bbox: [0, 0, 1000, 1500] });
const entry = (title: string, column: number | null, kind: ContentsEntry['kind'] = 'work', continued = false) => ({
  kind, heading: 'S. ANSELMUS', author: 'Anselm, Saint, 1033-1109', title, column, continued,
});

// A volume of pages numbered from `first`, two columns a page
const volume = (number: number, first: number, pages: number, entries: ContentsEntry[]): PatrologiaVolume => ({
  volume:    number,
  scans:     Array.from({ length: pages }, (_, i) => scan(i + 1)),
  pages:     Array.from({ length: pages }, (_, i) => ({ pageNumber: i + 1, printedPageNumber: '', blocks: [] })),
  columns:   Array.from({ length: pages }, (_, i) => first + 2 * i),
  entries,
  divisions: entries.map(() => []),
});

describe('patrologiaWorks', () => {
  it('makes a book of each work, from its column to the next one\'s, its pages numbered by columns', () => {
    const works = patrologiaWorks([volume(158, 1, 10, [
      entry('Monologium', 1), entry('Proslogion', 9), entry('Index', 17, 'index'),
    ])]);
    expect(works.map((w) => [w.id, w.pages.map((p) => p.printedPageNumber)])).toEqual([
      ['pl-158-1-monologium', ['1-2', '3-4', '5-6', '7-8']],
      ['pl-158-9-proslogion', ['9-10', '11-12', '13-14', '15-16']],
    ]);
    expect(works[1]!.places[0]).toEqual({
      pageNumber: 1, parts: [{ type: 'volume', value: 158 }, { type: 'page', value: 9 }],
    });
  });

  it('gives a work beginning where the next does that page alone', () => {
    const works = patrologiaWorks([volume(150, 1, 6, [entry('Adnotatiunculae', 5), entry('Decreta', 5)])]);
    expect(works.map((w) => w.pages.length)).toEqual([1, 4]);
  });

  it('carries on a work continued in the next volume in the same book', () => {
    const works = patrologiaWorks([
      volume(158, 1, 3, [entry('Monologium', 1), entry('Epistolae', 3)]),
      volume(159, 9, 3, [entry('Epistolae', 9, 'work', true), entry('Appendix', 13)]),
    ]);
    expect(works.map((w) => [w.title, w.firstVolume, w.lastVolume, w.pages.length])).toEqual([
      ['Monologium', 158, 158, 1], ['Epistolae', 158, 159, 4], ['Appendix', 159, 159, 1],
    ]);
    expect(works[1]!.pages.map((p) => p.printedPageNumber)).toEqual([
      'CLVIII, 3-4', 'CLVIII, 5-6', 'CLIX, 9-10', 'CLIX, 11-12',
    ]);
  });
});

describe('workId', () => {
  it('names a work by its volume, column and title', () => {
    expect(workId(150, 101, 'Commentarii in omnes Pauli Epistolas'))
      .toBe('pl-150-101-commentarii-in-omnes-pauli-epistolas');
    expect(romanNumeral(189)).toBe('CLXXXIX');
  });
});

describe('uniqueWorkId', () => {
  it('keeps an id no work before has, and numbers one that is taken', () => {
    expect(uniqueWorkId('pl-132-1063-notitia-historica', new Set())).toBe('pl-132-1063-notitia-historica');
    expect(uniqueWorkId('pl-132-1063-notitia-historica', new Set(['pl-132-1063-notitia-historica'])))
      .toBe('pl-132-1063-notitia-historica-2');
    expect(uniqueWorkId('pl-87-213-notitia-historica', new Set([
      'pl-87-213-notitia-historica', 'pl-87-213-notitia-historica-2',
    ]))).toBe('pl-87-213-notitia-historica-3');
  });
});
