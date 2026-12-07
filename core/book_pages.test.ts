import { describe, expect, it } from '@jest/globals';
import { build_pages, with_page_number, withoutModelTokens } from './book_pages.ts';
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

describe('withoutModelTokens', () => {
  it('ends a block\'s html at the first chat marker the model wrote out', () => {
    expect(withoutModelTokens('<p>et sæpe alias, nec-</p><|im_end|>\n<|im_start|>|im_end|>\n<|im_start|>|im'))
      .toBe('<p>et sæpe alias, nec-</p>');
    expect(withoutModelTokens('<p>fumi-</p>&lt;|im_end|&gt;\n&lt;|im_start|&gt;|im_end|&gt;'))
      .toBe('<p>fumi-</p>');
    expect(withoutModelTokens('<p>nam si illæ homiliæ Cæ-\n|im_end|>\n|im')).toBe('<p>nam si illæ homiliæ Cæ-');
  });

  it('takes out a region\'s label and box written out, keeping its text', () => {
    expect(withoutModelTokens('cla-</p><|Footnote<|88|><|895|><|275|><|909|><p><sup>1</sup> Sola.</p>'))
      .toBe('cla-</p><p><sup>1</sup> Sola.</p>');
    expect(withoutModelTokens('<|53|><|785|><p>quia</p>')).toBe('<p>quia</p>');
    expect(withoutModelTokens('<td>. &lt;|73|&gt;</td>')).toBe('<td>. </td>');
    expect(withoutModelTokens('tem-</p><|Section-Header|><|866|<h4>NOTÆ.</h4>')).toBe('tem-</p><h4>NOTÆ.</h4>');
    expect(withoutModelTokens('<|Text|><|615|||<p>Intellige</p>')).toBe('<p>Intellige</p>');
    expect(withoutModelTokens('fra-</p><|Footnote|><|118<p>Atticus</p>')).toBe('fra-</p><p>Atticus</p>');
    expect(withoutModelTokens('degra-</p><|Text|><||><p>A datus</p>')).toBe('degra-</p><p>A datus</p>');
    expect(withoutModelTokens('Ter-</p><|Page-Footer|><|V.')).toBe('Ter-</p>V.');
    expect(withoutModelTokens('<td>&lt;|Text|&gt;&lt;|Text|&gt;</td>')).toBe('<td></td>');
  });

  it('leaves html without them as it is', () => {
    expect(withoutModelTokens('<p>ut | in imagine, 3 &lt; 4, |12| <b>x</b></p>')).toBe('<p>ut | in imagine, 3 &lt; 4, |12| <b>x</b></p>');
  });

  it('is applied to the blocks of pages built', () => {
    const { pages } = build_pages([{
      page:   1,
      blocks: [{ label: 'Text', html: '<p>Deum.</p><|im_end|>\n<|im_start|>', reading_order: 0, bbox: [0, 0, 1, 1] }],
    }]);
    expect(pages[0]!.blocks[0]!.html).toBe('<p>Deum.</p>');
  });
});
