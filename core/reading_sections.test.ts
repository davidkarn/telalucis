import { describe, expect, it } from '@jest/globals';
import type { ContentsEntry } from './contents.ts';
import { MAX_SECTION_TEXT, readingSectionsOf, type SectionHeading } from './reading_sections.ts';

// Pages 1 to n, each with this much text
const pages = (n: number, textLength = 3_000) => (
  Array.from({ length: n }, (_, i) => ({ pageNumber: i + 1, textLength }))
);

const heading = (pageNumber: number, html: string, first = true, afterHeading = false): SectionHeading => ({
  pageNumber, html, first, afterHeading,
});

const entry = (partType: string, partValue: number, pageId: number, childEntries: ContentsEntry[] = []): ContentsEntry => ({
  partType: partType as ContentsEntry['partType'], partValue: String(partValue), pageId, printedPageNumber: String(pageId), childEntries,
});

const spans = (sections: ReturnType<typeof readingSectionsOf>) => (
  sections.map((s) => [s.title, s.firstPageId, s.lastPageId, ...(s.part ? [`${ s.part.number }/${ s.part.of }`] : [])])
);

describe('readingSectionsOf, from headings', () => {
  it('makes a section of each chapter, from its heading to the next', () => {
    const sections = readingSectionsOf(pages(30), [], [], [
      heading(1, '<h2>Chapter I</h2>'), heading(11, '<h2>Chapter II</h2>'), heading(21, '<h2>Chapter III</h2>'),
    ]);

    expect(spans(sections)).toEqual([['Chapter I', 1, 10], ['Chapter II', 11, 20], ['Chapter III', 21, 30]]);
  });

  it('puts a page a chapter starts partway down in both, and what comes before the first in its own', () => {
    const sections = readingSectionsOf(pages(25), [], [], [
      heading(4, '<h2>Chapter I</h2>'), heading(14, '<h2>Chapter II</h2>', false),
    ]);

    expect(spans(sections)).toEqual([['', 1, 3], ['Chapter I', 4, 14], ['Chapter II', 14, 25]]);
  });

  it('goes down to the headings under a chapter too long, and cuts one too long even so', () => {
    const sections = readingSectionsOf(pages(60), [], [], [
      heading(1, '<h1>Part One</h1>'), heading(3, '<h2>Chapter I</h2>'), heading(13, '<h2>Chapter II</h2>'),
      heading(23, '<h1>Part Two</h1>'),
    ]);

    expect(spans(sections)).toEqual([
      ['Part One', 1, 12], ['Chapter II', 13, 22],
      ['Part Two', 23, 35, '1/3'], ['Part Two', 36, 47, '2/3'], ['Part Two', 48, 60, '3/3'],
    ]);
    expect(MAX_SECTION_TEXT).toBe(40_000);
  });

  it('runs short sections together, and adds a heading right after another to its title', () => {
    const sections = readingSectionsOf(pages(20), [], [], [
      heading(1, '<h2>CHAPTER I</h2>'), heading(1, '<h3>Of the Will</h3>', false, true),
      heading(10, '<h2>Note A</h2>'), heading(11, '<h2>Note B</h2>'), heading(12, '<h2>Chapter II</h2>'),
    ]);

    expect(spans(sections)).toEqual([['CHAPTER I — Of the Will', 1, 11], ['Chapter II', 12, 20]]);
  });

  it('leaves out running heads read as headings, and page numbers', () => {
    const sections = readingSectionsOf(pages(24), [], [], [
      heading(1, '<h2>Chapter I</h2>'), ...[5, 6, 7].map((p) => heading(p, '<h3>THE SUMMA</h3>')),
      heading(9, '<h3>xii</h3>'), heading(13, '<h2>Chapter II</h2>'),
    ]);

    expect(spans(sections)).toEqual([['Chapter I', 1, 12], ['Chapter II', 13, 24]]);
  });

  it('has none for a book with fewer than two sections', () => {
    expect(readingSectionsOf(pages(10), [], [], [heading(1, '<h1>Preface</h1>')])).toEqual([]);
    expect(readingSectionsOf(pages(10), [], [], [])).toEqual([]);
  });
});

describe('readingSectionsOf, from the contents', () => {
  const cited = (pageId: number, ...pairs: [string, number][]) => ({
    pageId, parts: pairs.map(([type, value]) => ({ type, value })),
  });

  it('names the parts, and starts a part at its page\'s top only when the page\'s first parts are its own', () => {
    const sections = readingSectionsOf(
      pages(30),
      [entry('question', 1, 1), entry('question', 2, 10), { ...entry('question', 3, 20), label: 'De Deo' }],
      [cited(1, ['question', 1]), cited(10, ['question', 1]), cited(10, ['question', 2]), cited(20, ['question', 3])],
      [],
    );

    expect(spans(sections)).toEqual([['Question 1', 1, 10], ['Question 2', 10, 19], ['De Deo', 20, 30]]);
  });

  it('doesn\'t run sections together across the start of a volume', () => {
    const sections = readingSectionsOf(
      pages(4),
      [entry('book', 1, 1, [entry('question', 1, 1)]), entry('book', 2, 3, [entry('question', 1, 3)])],
      [cited(1, ['book', 1], ['question', 1]), cited(3, ['book', 2], ['question', 1])],
      [], [1, 3],
    );

    expect(spans(sections)).toEqual([['Book 1', 1, 2], ['Book 2', 3, 4]]);
  });

  it('titles a part after those above it', () => {
    const sections = readingSectionsOf(
      pages(40),
      [entry('book', 1, 1, [entry('chapter', 1, 1), entry('chapter', 2, 11)]), entry('book', 2, 21, [entry('chapter', 1, 21), entry('chapter', 2, 31)])],
      [cited(1, ['book', 1], ['chapter', 1]), cited(11, ['book', 1], ['chapter', 2]), cited(21, ['book', 2], ['chapter', 1]), cited(31, ['book', 2], ['chapter', 2])],
      [], [1, 21],
    );

    expect(spans(sections)).toEqual([
      ['Book 1, Chapter 1', 1, 10], ['Book 1, Chapter 2', 11, 20], ['Book 2, Chapter 1', 21, 30], ['Book 2, Chapter 2', 31, 40],
    ]);
  });
});
