import { describe, expect, it } from 'vitest';
import {
  headingParts, misreadNear, paragraphNumber, repairedNumbers, sectionLabel, sectionPlaces, sections,
  textBlocks, type LiguoriScan, type TextBlock,
} from './liguori_sections.ts';

const block = (label: string, html: string, reading_order: number) => ({
  label, html, reading_order, bbox: [0, 0, 1, 1],
});

const text = (html: string, scan = 1): TextBlock => ({ scan, label: 'Text', html, bbox: [0, 0, 1, 1] });
const head = (html: string, scan = 1): TextBlock => ({ scan, label: 'SectionHeader', html, bbox: [0, 0, 1, 1] });

describe('textBlocks', () => {
  it('drops running heads and joins a paragraph a page breaks', () => {
    const scans: { scan: number, page: LiguoriScan }[] = [
      { scan: 1, page: { page: 1, blocks: [
        block('PageHeader', 'LIB. I. TRACT. I.', 0),
        block('Text', '<p>1. — Conscientia est judicium ani-</p>', 1),
      ] } },
      { scan: 2, page: { page: 2, blocks: [
        block('PageHeader', '2', 0),
        block('SectionHeader', '34 LIB. III. TRACT. II. DE SECUNDO', 1),
        block('Text', '<p>mae practicum.</p>', 2),
        block('Text', '<p>2. — Dividitur.</p>', 3),
      ] } },
    ];

    expect(textBlocks(scans).map((b) => [b.scan, b.html])).toEqual([
      [1, '<p>1. — Conscientia est judicium animae practicum.</p>'],
      [2, '<p>2. — Dividitur.</p>'],
    ]);
  });
});

describe('headingParts', () => {
  it('reads a book and treatise, a dubium, an article, a title', () => {
    expect(headingParts('LIBER PRIMUS. TRACTATUS PRIMUS. DE CONSCIENTIA.')).toEqual([
      { type: 'book', value: 1 }, { type: 'treatise', value: 1 },
    ]);
    expect(headingParts('LIBRI TERTII TRACTATUS SECUNDUS.')).toEqual([{ type: 'treatise', value: 2 }]);
    expect(headingParts('DUBIUM III.')).toEqual([{ type: 'dubium', value: 3 }]);
    expect(headingParts('DE SIMONIA. ARTICULUS I. Quid sit?')).toEqual([{ type: 'article', value: 1 }]);
    expect(headingParts('TRACTATUS PRÆAMBULUS.')).toEqual([{ type: 'section', value: null }]);
    expect(headingParts('Quid Conscientia, et quotuplex?')).toEqual([]);
  });
});

describe('paragraphNumber', () => {
  it('reads a paragraph number, but not a summary\'s', () => {
    expect(paragraphNumber('<p>136. — Quaeritur</p>')).toBe(136);
    expect(paragraphNumber('<p>2. 2. — Conscientia definitur</p>')).toBe(2);
    expect(paragraphNumber('<p>I. — DUPLEX est Regula</p>')).toBe(1);
    expect(paragraphNumber('<p>1. De Regula. — 2. De Conscientia. — 3. De Erronea.</p>')).toBeUndefined();
    expect(paragraphNumber('<p>Quaeritur hic tantum</p>')).toBeUndefined();
  });
});

describe('repairedNumbers', () => {
  it('reads misread numbers as the run they make, and keeps a jump the reads confirm', () => {
    expect(repairedNumbers([14, 18, 16, 47, 48, 19], 14)).toEqual([14, 15, 16, 17, 18, 19]);
    expect(repairedNumbers([52, 53, 90, 91, 92], 52)).toEqual([52, 53, 90, 91, 92]);
    expect(repairedNumbers([undefined, 2, 3])).toEqual([1, 2, 3]);
  });

  it('does not jump to a run of numbers misread alike', () => {
    expect(repairedNumbers([529, 530, 831, 832, 833, 834], 529)).toEqual([529, 530, 531, 532, 533, 534]);
    expect(misreadNear(837, 506)).toBe(false);
    expect(misreadNear(837, 530)).toBe(true);
  });
});

describe('sections', () => {
  it('cuts at dubia, carries a chapter summary into its first, and places them', () => {
    const got = sections([
      head('CAPUT II.'),
      head('DE SUBJECTO PRAECEPTI.'),
      text('<p>1. De personis. — 2. De peregrinis. — 3. De vagis.</p>'),
      head('DUBIUM I.'),
      text('<p>153. — Quaeritur.</p>'),
      text('<p>154. — Resp.</p>'),
      head('DUBIUM II.'),
      text('<p>188. — An peregrini.</p>'),
      head('INDEX CAPITUM'),
      text('<p>1. — not of the text</p>'),
    ], { book: 1, treatise: 2, number: 153 });

    expect(got.map((s) => sectionLabel(s))).toEqual([
      'Lib. I, tr. 2, c. 2, dub. 1 (nn. 153–154)', 'Lib. I, tr. 2, c. 2, dub. 2 (n. 155)',
    ]);
    expect(got[0]!.title).toBe('DE SUBJECTO PRAECEPTI.');
    expect(sectionPlaces(got[1]!)).toEqual([
      [{ type: 'book', value: 1 }, { type: 'treatise', value: 2 }, { type: 'chapter', value: 2 },
        { type: 'dubium', value: 2 }],
      [{ type: 'book', value: 1 }, { type: 'position', value: 155 }],
    ]);
  });
});
