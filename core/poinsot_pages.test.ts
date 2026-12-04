import { describe, expect, it } from 'vitest';
import { headingReads, headReads, numeral, poinsotPages } from './poinsot_pages.ts';
import type { Page, PageBlock } from '../types.ts';

const block = (label: PageBlock['label'], html: string): PageBlock => ({ bbox: [0, 0, 1, 1], label, html, citations: [] });
const page  = (printed: string, ...blocks: PageBlock[]): Page => ({ pageNumber: 0, printedPageNumber: printed, blocks });

describe('numeral', () => {
  it('reads Roman numerals as OCR reads them, and ordinals', () => {
    expect(numeral('XXVII')).toBe(27);
    expect(numeral('XXVn')).toBe(27);
    expect(numeral('H')).toBe(2);
    expect(numeral('PRIMUS')).toBe(1);
  });
});

describe('headReads', () => {
  it('reads the theology\'s and philosophy\'s running heads', () => {
    expect(headReads('DISPUTATIO XII. ARTICULUS II.', 'theology')).toEqual([
      { type: 'disputation', value: 12, title: '' }, { type: 'article', value: 2, title: '' },
    ]);
    expect(headReads('LOG. II P. Q. XXIII. DE NOTITIIS, ETC. ART. I', 'philosophy').map((r) => [r.type, r.value]))
      .toEqual([['part', 2], ['question', 23], ['article', 1]]);
  });
});

describe('headingReads', () => {
  it('reads a heading and its title', () => {
    expect(headingReads('QUÆSTIO XII. DE COGNITIONE DEI.', 'theology')).toEqual([
      { type: 'question', value: 12, title: 'DE COGNITIONE DEI.' },
    ]);
  });
});

describe('poinsotPages', () => {
  it('places each page where it begins and at each heading, with its paragraphs, and Vivès\'s page', () => {
    const got = poinsotPages([{
      tome:  3,
      part:  1,
      pages: [
        page('245', block('PageHeader', 'QUÆSTIO XIX. DE VOLUNTATE DEI.'), block('PageHeader', 'DISPUTATIO V. ARTICULUS V.'),
          block('Text', '<p>XX. Et ita dicendum.</p>'), block('SectionHeader', 'ARTICULUS VI.'),
          block('SectionHeader', 'Utrum voluntas Dei sit causa rerum.'), block('Text', '<p>I. Supponendum est.</p>')),
      ],
    }], 'theology');

    const rows = got.places.map((p) => p.parts.map((x) => `${ x.type[0] }${ x.value }`).join(' '));
    expect(rows).toContain('p1 q19 d5 a5');
    expect(rows).toContain('p1 d5 a6');
    expect(rows).toContain('p1 q19 d5 a6 p1');
    expect(got.places).toContainEqual({ pageNumber: 1, parts: [{ type: 'volume', value: 3 }, { type: 'page', value: 245 }], edition: 'Vivès' });
    expect(got.pages[0]!.printedPageNumber).toBe('III, 245');
    expect(got.names).toContainEqual({
      parts: [{ type: 'part', value: 1 }, { type: 'question', value: 19 }, { type: 'disputation', value: 5 }, { type: 'article', value: 6 }],
      name:  'Utrum voluntas Dei sit causa rerum',
    });
  });
});
