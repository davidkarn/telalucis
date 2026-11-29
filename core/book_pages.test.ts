import { describe, expect, it } from '@jest/globals';
import { build_pages, with_page_number } from './book_pages.ts';
import type { PageBlock } from '../types.ts';

const block = (label: PageBlock['label'], html: string): PageBlock => (
  { bbox: [0, 0, 1, 1], label, html, citations: [] }
);

describe('with_page_number', () => {
  it('gives a header that is only a number misread the page\'s number', () => {
    expect(with_page_number(block('PageHeader', '343'), '345').html).toBe('345');
    expect(with_page_number(block('PageFooter', '— 12 —'), '13').html).toBe('— 13 —');
  });

  it('leaves other blocks, and pages without a number found, as they are', () => {
    expect(with_page_number(block('PageHeader', 'DIST. XIX. 343'), '345').html).toBe('DIST. XIX. 343');
    expect(with_page_number(block('Text', '343'), '345').html).toBe('343');
    expect(with_page_number(block('PageHeader', '343'), '').html).toBe('343');
    expect(with_page_number(block('PageHeader', '8'), '8-9').html).toBe('8');
  });
});

describe('build_pages', () => {
  it('corrects a misread page number in a header by the pages around it', () => {
    const header = (n: number) => ({ label: 'PageHeader', html: String(n), reading_order: 0, bbox: [0, 0, 1, 1] });
    const pages  = [100, 101, 102, 101, 104, 105].map((n, i) => ({
      page: i + 1, blocks: [header(n), { label: 'Text', html: '<p>x</p>', reading_order: 1, bbox: [0, 0, 1, 1] }],
    }));

    const built = build_pages(pages).pages;
    expect(built.map((p) => p.printedPageNumber)).toEqual(['100', '101', '102', '103', '104', '105']);
    expect(built[3]!.blocks[0]!.html).toBe('103');
  });
});
