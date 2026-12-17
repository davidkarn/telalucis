import { describe, expect, it } from '@jest/globals';
import { bookLayoutOf } from './book_layout.ts';

const cited = (pageId: number, ...pairs: [string, number][]) => ({
  pageId, parts: pairs.map(([type, value]) => ({ type, value })),
});
const pages = [1, 2, 3, 4].map((n) => ({ pageNumber: n, printedPageNumber: String(n + 10) }));

describe('bookLayoutOf', () => {
  it('names the volumes whose parts have names, and only those', () => {
    const layout = bookLayoutOf(
      pages,
      [cited(1, ['book', 1]), cited(3, ['book', 2])],
      [{ parts: [{ type: 'book', value: 1 }], name: 'Prima Pars' }],
    );

    expect(layout.volumes).toEqual([
      { number: 1, partType: 'book', partValue: 1, pageIds: [1, 2], label: 'Prima Pars' },
      { number: 2, partType: 'book', partValue: 2, pageIds: [3, 4] },
    ]);
  });

  it('makes the contents with the pages\' printed numbers and the parts\' names', () => {
    const layout = bookLayoutOf(
      pages,
      [cited(1, ['book', 1]), cited(2, ['book', 1], ['question', 2])],
      [{ parts: [{ type: 'book', value: 1 }, { type: 'question', value: 2 }], name: 'De Deo' }],
    );

    expect(layout.contents).toEqual([{
      partType:          'book',
      partValue:         '1',
      pageId:            1,
      printedPageNumber: '11',
      childEntries:      [{
        partType:          'question',
        partValue:         '2',
        pageId:            2,
        printedPageNumber: '12',
        label:             'De Deo',
        childEntries:      [],
      }],
    }]);
  });

  it('has no volumes or contents for a book cited by page number only', () => {
    expect(bookLayoutOf(pages, [], [])).toEqual({ volumes: [], contents: [], sections: [] });
  });

  it('keeps to JSON and back unchanged, as it is stored', () => {
    const layout = bookLayoutOf(pages, [cited(1, ['book', 1]), cited(3, ['book', 2])], []);
    expect(JSON.parse(JSON.stringify(layout))).toEqual(layout);
  });
});
