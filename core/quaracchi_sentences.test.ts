import { describe, expect, it } from '@jest/globals';
import { headingOf, headPlace, romanValue, sentencesPlaces } from './quaracchi_sentences.ts';
import type { Page, PageBlock } from '../types.ts';

const block   = (label: PageBlock['label'], text: string, width = 300): PageBlock => (
  { bbox: [50, 0, 50 + width, 10], label, html: `<p>${ text }</p>`, citations: [] }
);
const heading = (text: string) => block('SectionHeader', text, 100);
const text    = (t = 'Respondeo: dicendum quod ...') => block('Text', t);
const page    = (n: number, ...blocks: PageBlock[]): Page => ({ pageNumber: n, printedPageNumber: String(n), blocks });

const placesOf = (pages: Page[]) => {
  const { rows } = sentencesPlaces(1, pages);
  return rows.map((r) => `${ r.pageNumber }: ${ r.parts.slice(1).map((p) => `${ p.type } ${ p.value }`).join(', ') }`);
};

describe('headingOf', () => {
  it('reads headings as OCR reads them', () => {
    expect(headingOf(heading('QUÆSTIO IV.'))).toEqual({ kind: 'question', only: false, read: 4 });
    expect(headingOf(heading('ARTICULUS UNICUS.'))).toMatchObject({ kind: 'article', only: true });
    expect(headingOf(heading('DCB. III.'))).toMatchObject({ kind: 'dubium', read: 3 });
    expect(headingOf(heading('DISTINCTO V.'))).toMatchObject({ kind: 'distinction', read: 5 });
    expect(headingOf(heading('COMMENTARIUS IN DISTINCTIONEM IX.'))).toEqual({ kind: 'commentary' });
  });

  it('passes over notes in the margin and long text', () => {
    expect(headingOf(block('Text', 'Distinctio.'))).toBeUndefined();
    expect(headingOf(block('Text', 'Quaestio I. ' + 'x'.repeat(80)))).toBeUndefined();
  });
});

describe('sentencesPlaces', () => {
  it('reads the places of the Master\'s text, the Commentary and its doubts, by counting', () => {
    const pages = [
      page(1, heading('DISTINCTIO I.'), heading('CAP. I.'), text(), heading('CAP. II.'), text()),
      page(2, text(), heading('COMMENTARIUS IN DISTINCTIONEM I.'), heading('DIVISIO TEXTUS.'), text()),
      page(3, heading('ARTICULUS I.'), heading('QUAESTIO I.'), text(), heading('QUESTIO LI.'), text()),
      page(4, text(), heading('DUBIA CIRCA LITTERAM MAGISTRI.'), heading('DUB. I.'), text(), heading('Dra. II.'), text()),
      page(5, heading('DISTINCTIO II.'), text()),
    ];

    expect(placesOf(pages)).toEqual([
      '1: distinction 1', '1: distinction 1, chapter 1', '1: distinction 1, chapter 2',
      '2: distinction 1', '2: distinction 1, chapter 2',
      '3: distinction 1, article 1, question 1', '3: distinction 1, article 1, question 2',
      '4: distinction 1, article 1, question 2', '4: distinction 1, dubium 1', '4: distinction 1, dubium 2',
      '5: distinction 2',
    ]);
  });

  it('counts a heading repeated once, and takes a numeral a little past the count', () => {
    const pages = [
      page(1, heading('DISTINCTIO VI.'), text(), heading('COMMENTARIUS IN DISTINCTIONEM VI.'), heading('ARTICULUS UNICUS.'),
           heading('QUAESTIO I.'), text(), heading('QUAESTIO III.'), text()),
    ];

    expect(placesOf(pages)).toEqual([
      '1: distinction 1', '1: distinction 1, article 1, question 1', '1: distinction 1, article 1, question 3',
    ]);
  });

  it('begins the Commentary at its first article, question or textual division', () => {
    const pages = [page(1, heading('DISTINCTIO I.'), heading('CAP. I.'), text(), heading('QUAESTIO I.'), text())];

    expect(placesOf(pages)).toEqual([
      '1: distinction 1', '1: distinction 1, chapter 1', '1: distinction 1, article 1, question 1',
    ]);
  });

  it('reads the proem and the Master\'s prologue, passing over the list of chapters and the index', () => {
    const pages = [
      page(1, heading('PROOEMIUM SANCTI BONAVENTURAE'), text(), heading('QUAESTIO I.'), text()),
      page(2, heading('PROLOGUS MAGISTRI'), text(), heading('INCIPIUNT CAPITULA PRIMI LIBRI'), heading('DISTINCTIO I.'), text()),
      page(3, heading('COMMENTARIUS IN PROLOGUM MAGISTRI.'), heading('DUB. I.'), text()),
      page(4, heading('INDEX QUAESTIONUM'), heading('DISTINCTIO I.'), text()),
    ];

    expect(placesOf(pages)).toEqual([
      '1: prologue 1', '1: prologue 1, question 1', '2: prologue 2', '3: prologue 2, dubium 1',
    ]);
  });

  it('reports running heads naming another distinction or question, not those misread by a letter', () => {
    const pages             = [
      page(1, heading('DISTINCTIO VIII.'), text()),
      page(2, block('PageHeader', 'DIST. VII. DIVISIO TEXTUS.'), text()),
      page(3, block('PageHeader', 'DIST. XL. DUBIA.'), text()),
    ];
    const { disagreements } = sentencesPlaces(1, [page(0, ...Array.from({ length: 7 }, (_, i) => heading(`DISTINCTIO ${ i + 1 }.`))), ...pages]);

    expect(disagreements.map((d) => d.pageNumber)).toEqual([3]);
  });
});

describe('headPlace and romanValue', () => {
  it('reads a running head\'s numerals', () => {
    expect(headPlace('DIST. XIX. P. I. ART. UNICUS QUAEST. II.')).toEqual({ distinction: 'XIX', question: 'II' });
    expect(headPlace('SENTENTIARUM LIB. I.')).toBeUndefined();
    expect(romanValue('XLVII')).toBe(47);
  });
});

describe('sentencesPlaces, the list of the Master\'s chapters', () => {
  const page = (pageNumber: number, ...headings: string[]): Page => ({
    pageNumber,
    printedPageNumber: String(pageNumber),
    blocks:            headings.flatMap((h) => [
      { label: 'SectionHeader', html: h, bbox: [0, 0, 500, 10] },
      { label: 'Text', html: 'Lorem ipsum dolor sit amet.', bbox: [0, 10, 500, 20] },
    ]),
  } as unknown as Page);

  it('reads the text after "EXPLICIUNT CAPITULA", or the first distinction again', () => {
    const ended   = sentencesPlaces(2, [
      page(1, 'INCIPIUNT CAPITULA SECUNDI LIBRI.', 'DISTINCTIO I.', 'DISTINCTIO II.'),
      page(2, 'EXPLICIUNT CAPITULA SECUNDI LIBRI.', 'DISTINCTIO I.'),
    ]);
    const unended = sentencesPlaces(4, [
      page(1, 'INCIPIUNT CAPITULA QUARTI LIBRI.', 'DISTINCTIO I.', 'DISTINCTIO II.'),
      page(2, 'DISTINCTIO I.', 'CAP. I.'),
    ]);

    expect(ended.rows.map((r) => r.parts)).toContainEqual([{ type: 'book', value: 2 }, { type: 'distinction', value: 1 }]);
    expect(ended.rows.filter((r) => r.pageNumber === 1)).toEqual([]);
    expect(unended.rows.map((r) => r.parts)).toContainEqual([
      { type: 'book', value: 4 }, { type: 'distinction', value: 1 }, { type: 'chapter', value: 1 },
    ]);
    expect(unended.rows.filter((r) => r.pageNumber === 1)).toEqual([]);
  });
});

describe('headingOf, run together', () => {
  it('reads a proem\'s heading run into what follows', () => {
    expect(headingOf({ label: 'SectionHeader', html: 'PROOEMIUMIN QUARTUM LIBRUM SENTENTIARUM.' })).toEqual({ kind: 'proem' });
  });
});
