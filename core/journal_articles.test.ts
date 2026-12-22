import { describe, expect, it } from '@jest/globals';
import {
  articleBookId, articlePages, articleStart, checkedArticles, DEPARTMENT_AUTHOR, isArticleOf, isTitleHeading,
  issueOutline, pageOffset, renumberCitations, sharedPageMove, withSharedPages, type IssueArticle,
} from './journal_articles.ts';
import type { Page, PageBlock } from '../types.ts';

const block = (label: PageBlock['label'], text: string): PageBlock => ({ bbox: [0, 0, 0, 0], label, html: `<p>${ text }</p>`, citations: [] });
const page  = (scan: number, printed: string, ...blocks: PageBlock[]): Page => ({ pageNumber: scan, printedPageNumber: printed, blocks });
const issue = Array.from({ length: 12 }, (_, i) => page(i + 1, i + 1 > 2 ? String(i - 1) : ''));
const art   = (title: string, firstScan: number, lastScan: number, extra: Partial<IssueArticle> = {}): IssueArticle => ({
  title, author: 'A. Writer', firstScan, lastScan, department: false, ...extra,
});

describe('issueOutline', () => {
  it('gives each page\'s scan and printed numbers, running heads, headings and first text', () => {
    expect(issueOutline([
      page(8, '2', block('PageHeader', '2'), block('PageHeader', 'DAVID L. GREENSTOCK'), block('Text', 'been altogether happy')),
      page(22, '', block('SectionHeader', 'IDEALISM'), block('Text', 'WHEN Kant concludes')),
    ])).toBe(
      '[scan 8] printed 2 | heads: 2 / DAVID L. GREENSTOCK | text: been altogether happy\n'
      + '[scan 22] printed ? | headings: IDEALISM | text: WHEN Kant concludes'
    );
  });

  it('gives a table of contents in full', () => {
    const toc = page(3, 'iii', block('SectionHeader', 'TABLE OF CONTENTS'), block('Text', 'St. Thomas and Christian Perfection DAVID L. GREENSTOCK 1 '.repeat(3)));
    expect(issueOutline([toc])).toContain('contents: St. Thomas and Christian Perfection DAVID L. GREENSTOCK 1 St. Thomas');
  });
});

describe('checkedArticles', () => {
  it('orders the articles, runs each to the page before the next, and cleans titles', () => {
    expect(checkedArticles([
      art('Second', 7, 8), art('First — Continued', 3, 5), art('Book Reviews', 10, 40, { department: true, author: '' }),
    ], issue)).toEqual([
      art('First', 3, 6), art('Second', 7, 9), art('Book Reviews', 10, 12, { department: true, author: DEPARTMENT_AUTHOR }),
    ]);
  });

  it('drops untitled articles, those off the issue, and a second one on the same first page', () => {
    expect(checkedArticles([art('', 3, 4), art('Off', 30, 40), art('A', 5, 6), art('B', 5, 9)], issue))
      .toEqual([art('A', 5, 6)]);
  });
});

describe('articlePages', () => {
  it('numbers an article\'s pages as printed, a page misread or unnumbered as its neighbours say', () => {
    const pages = [page(7, ''), page(8, '6'), page(9, '9'), page(10, '8')];
    expect(pageOffset(pages, pages)).toBe(-2);
    expect(articlePages(art('A', 7, 10), pages).map((p) => [p.pageNumber, p.printedPageNumber]))
      .toEqual([[5, '5'], [6, '6'], [7, '7'], [8, '8']]);
  });

  it('takes the issue\'s offset when the article prints no number', () => {
    expect(pageOffset([page(5, ''), page(6, '')], issue)).toBe(-2);
  });
});

describe('withSharedPages', () => {
  // scan 9: the end of "The Mystic Rites", its byline and its footnote; then "Gregorian Chant",
  // and its footnote
  const shared   = page(
    9, '7',
    block('PageHeader', '7'),
    block('Text', 'pierce the sun. To be men as well as Christians.<sup>3</sup>'),
    block('Text', 'D. A. MERRICK, S. J.'),
    block('SectionHeader', 'THE RESTORATION OF GREGORIAN CHANT.'),
    block('Text', 'IN HIS letter dated the Feast<sup>1</sup>'),
    block('Footnote', '1 Motu proprio, 1903.'),
    block('Footnote', '3 Pausanias, 10, 31.'),
  );
  const pages    = [page(5, '3'), page(6, '4'), page(7, '5'), page(8, '6'), shared, page(10, '8')];
  const articles = [art('The Mystic Rites of Eleusis', 5, 8), art('The Restoration of Gregorian Chant', 9, 10)];

  it('finds the heading of an article starting partway down its first page', () => {
    expect(isTitleHeading('THE MYSTIC RITES OF ELEVSIS.', 'The Mystic Rites of Eleusis')).toBe(true);
    expect(isTitleHeading('THE RESTORATION', 'The Restoration of Gregorian Chant: a Study')).toBe(true);
    expect(isTitleHeading('Book Reviews', 'The Restoration of Gregorian Chant')).toBe(false);
    expect(articleStart(shared.blocks, 'The Restoration of Gregorian Chant')).toBe(3);
    // at the top of its page: no cut
    const atTop = page(5, '3', block('PageHeader', '3'), block('SectionHeader', 'THE MYSTIC RITES'), block('Text', 'IN many'));
    expect(articleStart(atTop.blocks, 'The Mystic Rites of Eleusis')).toBe(null);
    // a heading over its title starts it
    const numbered = page(
      9, '7', block('Text', 'the end.'), block('SectionHeader', 'II.'), block('SectionHeader', 'THE RESTORATION OF GREGORIAN CHANT'),
    );
    expect(articleStart(numbered.blocks, 'The Restoration of Gregorian Chant')).toBe(1);
  });

  it('gives the page to both, cut at the heading, each with its own footnotes', () => {
    const cut = withSharedPages(articles, pages);

    expect(cut.map((a) => [a.firstScan, a.startPosition ?? null, a.lastScan, a.endPosition ?? null]))
      .toEqual([[5, null, 9, 3], [9, 3, 10, null]]);

    const text = (a: Page) => a.blocks.map((b) => b.html.replace(/<[^>]*>/g, ''));
    expect(text(articlePages(cut[0]!, pages).at(-1)!)).toEqual([
      '7', 'pierce the sun. To be men as well as Christians.3', 'D. A. MERRICK, S. J.', '3 Pausanias, 10, 31.',
    ]);
    expect(text(articlePages(cut[1]!, pages)[0]!)).toEqual([
      '7', 'THE RESTORATION OF GREGORIAN CHANT.', 'IN HIS letter dated the Feast1', '1 Motu proprio, 1903.',
    ]);
  });

  it('moves the end of an article saved on the next one\'s first page onto a page of its own', () => {
    const blocks = shared.blocks.map((b, i) => ({ id: String(100 + i), label: b.label, html: b.html }));
    const before = { bookId: 'rites', title: 'The Mystic Rites of Eleusis', firstPage: 3, lastPage: 6 };
    const after  = { bookId: 'chant', title: 'The Restoration of Gregorian Chant', firstPage: 7, lastPage: 8 };

    expect(sharedPageMove(before, after, blocks, '7')).toEqual({
      fromBookId:        'chant',
      toBookId:          'rites',
      pageNumber:        7,
      printedPageNumber: '7',
      moved:             ['101', '102', '106'],
      copied:            ['100'],
      kept:              ['100', '103', '104', '105'],
    });
    // not when the article before doesn't end on the page before
    expect(sharedPageMove({ ...before, lastPage: 5 }, after, blocks, '7')).toBe(null);
  });

  it("leaves an article whose title isn't found on its first page as it was", () => {
    const untitled = [articles[0]!, art('Notes on Plainsong', 9, 10)];
    expect(withSharedPages(untitled, pages)).toEqual(untitled);
  });
});

describe('renumberCitations and article ids', () => {
  it('moves citations to the pages as numbered, and names an article by its issue and first page', () => {
    const citation = { source:          { bookId: 'b', footnoteIdentifier: '1', footnotePage: 9 },
                       referenceBookId: null,
                       author:          '',
                       title:           '',
                       location:        '',
                       raw:             '',
                       locationsCited:  [] };
    expect(renumberCitations([citation], -6)[0]!.source.footnotePage).toBe(3);
    expect(articleBookId('thomist_1950-01_13_1', 16)).toBe('thomist_1950-01_13_1_p16');
    expect([isArticleOf('thomist_1950-01_13_1_p16', 'thomist_1950-01_13_1'), isArticleOf('thomist_1950-01_13_1', 'thomist_1950-01_13_1')])
      .toEqual([true, false]);
  });
});
