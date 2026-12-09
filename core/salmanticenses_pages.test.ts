import { describe, expect, it } from '@jest/globals';
import { headingReads, headReads, ordinal, salmanticensesPages } from './salmanticenses_pages.ts';
import type { Page, PageBlock } from '../types.ts';

const block = (label: PageBlock['label'], html: string): PageBlock => ({ bbox: [0, 0, 1, 1], label, html, citations: [] });
const page  = (printed: string, ...blocks: PageBlock[]): Page => ({ pageNumber: 0, printedPageNumber: printed, blocks });
const head  = (html: string) => block('PageHeader', html);
const rows  = (got: ReturnType<typeof salmanticensesPages>, pageNumber: number) => got.places
  .filter((p) => p.pageNumber === pageNumber && p.edition === null)
  .map((p) => p.parts.map((x) => `${ x.type[0] }${ x.type === 'disputation' ? 'i' : '' }${ x.value }`).join(' '));

describe('ordinal', () => {
  it('reads numerals as OCR reads them, and ordinals, compound ones too', () => {
    expect(ordinal('XXVn')).toBe(27);
    expect(ordinal('DECIMUS TERTIUS')).toBe(13);
    expect(ordinal('VIGESIMUS PRIMUS')).toBe(21);
    expect(ordinal('QUARTUS.')).toBe(4);
    expect(ordinal('UNICUM')).toBe(1);
  });
});

describe('headReads', () => {
  it('reads the treatise, disputation, dubium or chapter, and St. Thomas\'s question and article', () => {
    const read = (h: string) => headReads(h).map((r) => `${ r.type } ${ r.value }`);
    expect(read('TRACT. II, DISP. III, DUB. II.')).toEqual(['treatise 2', 'disputation 3', 'dubium 2']);
    expect(read('DISP. V, DUB. UNICUM.')).toEqual(['disputation 5', 'dubium 1']);
    expect(read('DISP. I, CAP. I.')).toEqual(['disputation 1', 'chapter 1']);
    expect(read('QUÆST. XC, ART. II.')).toEqual(['question 90', 'article 2']);
    expect(read('DE SS. TRINITATIS MYSTERIO.')).toEqual([]);
  });
});

describe('headingReads', () => {
  it('reads a heading and its title', () => {
    expect(headingReads('TRACTATUS XXI. DE INCARNATIONE.')).toEqual([{ type: 'treatise', value: 21, title: 'DE INCARNATIONE' }]);
    expect(headingReads('TRACTATUS DECIMUS TERTIUS').map((r) => r.value)).toEqual([13]);
    expect(headingReads('DUBIUM UNICUM.').map((r) => r.value)).toEqual([1]);
  });
});

describe('salmanticensesPages', () => {
  it('places each page where it begins and at each heading, with its paragraphs, and Palmé\'s page', () => {
    const got = salmanticensesPages([{
      tome:     3,
      treatise: 6,
      pages:    [
        page('20', head('20'), head('DE SS. TRINITATIS MYSTERIO.'), block('SectionHeader', 'QUÆSTIO XXVII'),
             block('Text', '<p>Ad primum sic proceditur.</p>'), block('SectionHeader', 'DISPUTATIO I.'),
             block('SectionHeader', 'De processione divinarum personarum.'), block('SectionHeader', 'DUBIUM I.'),
             block('Text', '<p>1. Supponendum est.</p>')),
        page('21', head('DISP. I, DUB. I.'), head('21'), block('Text', '<p>2. Et ita.</p>'),
             block('SectionHeader', 'DUBIUM II.'), block('Text', '<p>3. Quæritur.</p>')),
      ],
    }]);

    expect(rows(got, 1)).toEqual(expect.arrayContaining(['t6 q27', 't6 di1 d1', 't6 di1', 't6 di1 d1 p1', 't6 di1 p1']));
    expect(rows(got, 2)).toEqual(expect.arrayContaining(['t6 di1 d1 p2', 't6 di1 d2 p3', 't6 di1 p3']));
    expect(got.places).toContainEqual({ pageNumber: 2, parts: [{ type: 'volume', value: 3 }, { type: 'page', value: 21 }], edition: 'Palmé' });
    expect(got.pages[1]!.printedPageNumber).toBe('III, 21');
    expect(got.names).toContainEqual({
      parts: [{ type: 'treatise', value: 6 }, { type: 'disputation', value: 1 }],
      name:  'De processione divinarum personarum',
    });
  });

  it('takes a head that jumps or goes back only when the next heads say the same, never back from a heading', () => {
    const pages = (...heads: string[]) => heads.map((h, i) => page(String(i + 2), head(h), block('Text', '<p>x</p>')));
    const got   = salmanticensesPages([{
      tome:     8,
      treatise: 13,
      pages:    [
        page('1', block('SectionHeader', 'DISPUTATIO XIX.'), block('SectionHeader', 'DUBIUM I.')),
        ...pages('DISP. XVIII, DUB. I.', 'DISP. XVIII, DUB. I.', 'DISP. XIX, DUB. L.', 'DISP. XIX, DUB. I.'),
      ],
    }]);

    expect(rows(got, 3)).toContain('t13 di19 d1');
    expect(got.doubtful).toEqual(expect.arrayContaining(['VIII, 2: disputation 18 after 19', 'VIII, 4: dubium 50 after 1']));
  });
});
