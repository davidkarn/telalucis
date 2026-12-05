import { describe, expect, it } from '@jest/globals';
import { scotusHeading, scotusHeadPlace, scotusSentencesPlaces } from './scotus_sentences.ts';
import type { Page } from '../types.ts';

const page = (pageNumber: number, ...blocks: string[]): Page => ({
  pageNumber,
  printedPageNumber: String(pageNumber),
  blocks:            blocks.map((text) => (text.startsWith('#')
    ? { label: 'SectionHeader', html: text.slice(1), bbox: [0, 0, 500, 10] }
    : text.startsWith('^')
      ? { label: 'PageHeader', html: text.slice(1), bbox: [0, 0, 500, 10] }
      : { label: 'Text', html: text, bbox: [0, 10, 500, 20] })),
} as unknown as Page);

const TEXT = 'Utrum Deus sit naturaliter cognoscibilis ab intellectu viatoris, et dico quod sic.';

const show = (rows: { pageNumber: number, parts: { type: string, value: number }[] }[]) => rows.map((r) => (
  `${ r.pageNumber }: ${ r.parts.map((p) => `${ p.type } ${ p.value }`).join(', ') }`
));

describe('scotusHeading and scotusHeadPlace', () => {
  it('reads the headings, QUÆSTIO as OCR spells it', () => {
    expect(scotusHeading({ label: 'SectionHeader', html: 'QUÆSTIO II.' })).toEqual({ kind: 'question', read: 2 });
    expect(scotusHeading({ label: 'SectionHeader', html: 'QUÆSTIO UNICA.' })).toEqual({ kind: 'question', read: 1 });
    expect(scotusHeading({ label: 'SectionHeader', html: 'DISTINCTIO XIV.' })).toEqual({ kind: 'distinction', read: 14 });
    expect(scotusHeading({ label: 'Text', html: 'Quæstio de nomine versatur.' })).toBeUndefined();
  });

  it('reads the running heads', () => {
    expect(scotusHeadPlace('DIST. III. QUÆSTIO II.')).toEqual({ distinction: 3, question: 2 });
    expect(scotusHeadPlace('LIB. I. SENTENTIARUM')).toEqual({ book: 1 });
    expect(scotusHeadPlace('LIBRI IV.')).toEqual({ book: 4 });
    expect(scotusHeadPlace('45')).toBeUndefined();
  });
});

describe('scotusSentencesPlaces', () => {
  it('reads places from the headings, and where a page has none, from its running heads', () => {
    const { rows } = scotusSentencesPlaces({ first: 1, last: 1, distinctions: [3, 13] }, [
      page(1, '^DISTINCTIO III.', TEXT),
      page(2, '^LIB. I. SENTENTIARUM', '#QUÆSTIO I.', TEXT, '#QUÆSTIO II.', TEXT),
      page(3, '^DIST. III. QUÆSTIO III.', TEXT),
      page(4, '^LIB. I. SENTENTIARUM', '#DISTINCTIO IV.', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: book 1, distinction 3',
      '2: book 1, distinction 3, question 1',
      '2: book 1, distinction 3, question 2',
      '3: book 1, distinction 3, question 3',
      '4: book 1, distinction 4',
    ]);
  });

  it('puts the count right after a heading misread, by the running heads', () => {
    const { rows } = scotusSentencesPlaces({ first: 4, last: 4, distinctions: [1, 7] }, [
      page(1, '#DISTINCTIO IV.', TEXT),
      // ("V" misread "VI")
      page(2, '#DISTINCTIO VI.', TEXT),
      page(3, '^DIST. V. QUÆSTIO I.', TEXT),
    ]);
    expect(show(rows).at(-1)).toBe('3: book 4, distinction 5, question 1');
  });

  it('begins a book only near the end of the one before, and ignores heads outside the volume', () => {
    const { rows } = scotusSentencesPlaces({ first: 2, last: 4, distinctions: [12, 6] }, [
      page(1, '^DIST. XII. QUÆSTIO I.', TEXT),
      // (misread: "LIBRI III." early in book II)
      page(2, '^LIBRI III.', TEXT),
      // (misread: a distinction before the volume's first)
      page(3, '^DIST. XI. QUÆSTIO I.', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: book 2, distinction 12, question 1',
      '2: book 2, distinction 12, question 1',
      '3: book 2, distinction 12, question 1',
    ]);
  });
});
