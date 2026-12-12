import { describe, expect, it } from '@jest/globals';
import { contentsOf, withoutPageAndParagraphLists, type ContentsEntry } from './contents.ts';

// pages numbered from 1 in the order given
const pages = (...paths: [string, string][][]) => paths.map((pairs, i) => ({
  pageId: i + 1,
  parts:  pairs.map(([type, value]) => ({ type, value: Number(value) })),
}));
const parts = (...pairs: [string, string][]) => pairs;
const show  = (entries: ContentsEntry[]): unknown[] => entries.map((e) => {
  const label = `${ e.partType } ${ e.partValue } p${ e.pageId }`;
  return e.childEntries.length > 0 ? [label, show(e.childEntries)] : label;
});

describe('contentsOf', () => {
  it('is empty for a book whose pages are not cited by parts', () => {
    expect(contentsOf([])).toEqual([]);
  });

  it('nests each page under the parts before its last, in page order', () => {
    expect(show(contentsOf(pages(
      parts(['book', '1']),
      parts(['book', '1'], ['question', '2']),
      parts(['book', '1'], ['question', '2'], ['article', '1']),
      parts(['book', '1'], ['question', '2'], ['article', '2']),
      parts(['book', '1'], ['question', '3']),
      parts(['book', '2'], ['question', '1'], ['article', '1']),
    )))).toEqual([
      ['book 1 p1', [['question 2 p2', ['article 1 p3', 'article 2 p4']], 'question 3 p5']],
      ['book 2 p6', [['question 1 p6', ['article 1 p6']]]],
    ]);
  });

  it('gives flat parts a flat table', () => {
    expect(show(contentsOf(pages(parts(['chapter', '1']), parts(['chapter', '2'])))))
      .toEqual(['chapter 1 p1', 'chapter 2 p2']);
  });

  it("goes to the page cited by an entry's own parts, even when a page under it comes first", () => {
    expect(show(contentsOf(pages(
      parts(['book', '1'], ['chapter', '1']),
      parts(['book', '1']),
      parts(['book', '1'], ['chapter', '2']),
    )))).toEqual([['book 1 p2', ['chapter 1 p1', 'chapter 2 p3']]]);
  });

  it("labels each entry with its page's printed number, '' when it has none", () => {
    const contents = contentsOf(
      pages(parts(['book', '1']), parts(['book', '1'], ['question', '1'])),
      new Map([[1, 'iv']]),
    );
    expect(contents[0]!.printedPageNumber).toBe('iv');
    expect(contents[0]!.childEntries[0]!.printedPageNumber).toBe('');
  });

  it('names the entries whose parts have names, by the parts down to them', () => {
    const contents = contentsOf(
      pages(parts(['book', '1'], ['question', '1']), parts(['book', '2'], ['question', '1'])),
      new Map(),
      (path) => path.map((p) => p.type + p.value).join(' ') === 'book1' ? 'Prima Pars' : undefined,
    );
    expect(contents.map((e) => e.label)).toEqual(['Prima Pars', undefined]);
    expect('label' in contents[0]!.childEntries[0]!).toBe(false);
  });
});

describe('withoutPageAndParagraphLists', () => {
  it('leaves out the sections made only of single pages', () => {
    const contents = contentsOf(pages(
      parts(['volume', '75'], ['page', '509']), parts(['volume', '75'], ['page', '510']),
      parts(['volume', '76'], ['page', '1']),
    ));
    expect(withoutPageAndParagraphLists(contents)).toEqual([]);
  });

  it('keeps the other sections, and the entries of those it leaves out the pages of', () => {
    const contents = contentsOf(pages(
      parts(['volume', '1'], ['page', '1']), parts(['volume', '1'], ['page', '2']),
      parts(['treatise', '1'], ['disputation', '1']), parts(['treatise', '1'], ['disputation', '2']),
      parts(['book', '1']),
    ));
    expect(show(withoutPageAndParagraphLists(contents))).toEqual([
      ['treatise 1 p3', ['disputation 1 p3', 'disputation 2 p4']], 'book 1 p5',
    ]);
  });

  it('leaves out the paragraphs of articles, disputations and dubia', () => {
    const contents = contentsOf(pages(
      parts(['article', '1'], ['position', '1']), parts(['article', '1'], ['position', '2']),
      parts(['disputation', '2'], ['dubium', '1'], ['position', '3']),
      parts(['disputation', '2'], ['position', '9']),
    ));
    expect(show(withoutPageAndParagraphLists(contents))).toEqual([
      'article 1 p1', ['disputation 2 p3', ['dubium 1 p3']],
    ]);
  });

  it('keeps the numbered letters and a chapter\'s sections', () => {
    const contents = contentsOf(pages(
      parts(['position', '1']), parts(['book', '1'], ['position', '2']),
      parts(['chapter', '1'], ['position', '1']),
    ));
    expect(show(withoutPageAndParagraphLists(contents))).toEqual([
      'position 1 p1', ['book 1 p2', ['position 2 p2']], ['chapter 1 p3', ['position 1 p3']],
    ]);
  });

  it('keeps a section with a page among other entries', () => {
    const contents = contentsOf(pages(
      parts(['book', '1'], ['page', '1']), parts(['book', '1'], ['chapter', '1']),
    ));
    expect(show(withoutPageAndParagraphLists(contents))).toEqual([
      ['book 1 p1', ['page 1 p1', 'chapter 1 p2']],
    ]);
  });
});
