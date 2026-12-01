import { describe, expect, it } from '@jest/globals';
import { borgnetHeadPlace, borgnetHeading, borgnetSentencesPlaces } from './borgnet_sentences.ts';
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

const TEXT = 'Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt.';

const show = (rows: { pageNumber: number, parts: { type: string, value: number }[] }[]) => rows.map((r) => (
  `${ r.pageNumber }: ${ r.parts.map((p) => `${ p.type } ${ p.value }`).join(', ') }`
));

describe('borgnetHeading', () => {
  it('reads distinctions, articles and quaestiunculae, their numerals as OCR reads them', () => {
    expect(borgnetHeading({ label: 'SectionHeader', html: 'DISTINCTIO 1.' })).toEqual({ kind: 'distinction', only: false, read: 1 });
    expect(borgnetHeading({ label: 'SectionHeader', html: 'DISTINCTIO XLIIII.' })).toEqual({
      kind: 'distinction', only: false, read: 43,
    });
    expect(borgnetHeading({ label: 'SectionHeader', html: '<h2>ARTICULUS UNICUS.</h2>' })).toEqual({
      kind: 'article', only: true, read: 1,
    });
    expect(borgnetHeading({ label: 'SectionHeader', html: '<h4>Quæstiuncula 3.</h4>' })).toEqual({
      kind: 'quaestiuncula', only: false, read: 3,
    });
    expect(borgnetHeading({ label: 'SectionHeader', html: 'PROLOGUS MAGISTRI.' })).toEqual({ kind: 'prologue' });
    expect(borgnetHeading({ label: 'PageHeader', html: 'ARTICULUS II.' })).toBeUndefined();
  });
});

describe('borgnetHeadPlace', () => {
  it('reads a running head\'s distinction and articles', () => {
    expect(borgnetHeadPlace('IN I SENTENT. DIST. I, A, ART. 1 ET 2.')).toEqual({ distinction: 1, articles: [1, 2] });
    expect(borgnetHeadPlace('IN IV SENTENT. DIST. XXIII, A.')).toEqual({ distinction: 23, articles: [] });
    expect(borgnetHeadPlace('D. ALB. MAG. ORD. PRÆD.')).toBeUndefined();
  });
});

describe('borgnetSentencesPlaces', () => {
  it('reads the prologues, distinctions, articles and quaestiunculae', () => {
    const { rows } = borgnetSentencesPlaces(1, [
      page(1, '#PRÆFATIO.', TEXT),
      page(2, '#PROLOGUS MAGISTRI.', TEXT),
      page(3, '#DISTINCTIO I.', TEXT, '#ARTICULUS I.', TEXT),
      page(4, '#<h4>Quæstiuncula 1.</h4>', TEXT, '#ARTICULUS II.', TEXT),
      page(5, '#DISTINCTIO II.', TEXT),
      page(6, '#INDEX DISTINCTIONUM', '#DISTINCTIO I.', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: book 1, prologue 1',
      '2: book 1, prologue 2',
      '3: book 1, distinction 1', '3: book 1, distinction 1, article 1',
      '4: book 1, distinction 1, article 1, quaestiuncula 1',
      '4: book 1, distinction 1, article 2',
      '5: book 1, distinction 2',
    ]);
  });

  it('begins a volume at its first distinction as read', () => {
    const { rows } = borgnetSentencesPlaces(4, [page(1, '#DISTINCTIO XXIII.', TEXT), page(2, '#DISTINCTIO XXIV.', TEXT)]);
    expect(show(rows)).toEqual(['1: book 4, distinction 23', '2: book 4, distinction 24']);
  });

  it('begins a distinction or article OCR missed the heading of, as the running head names it', () => {
    const { rows, disagreements } = borgnetSentencesPlaces(4, [
      page(1, '#DISTINCTIO XVI.', TEXT, '#ARTICULUS I.', TEXT),
      page(2, '^IN IV SENTENT. DIST. XVI, B, ART. 2.', TEXT),
      page(3, '^IN IV SENTENT. DIST. XVII, A, ART. 1.', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: book 4, distinction 16', '1: book 4, distinction 16, article 1',
      '2: book 4, distinction 16, article 2',
      '3: book 4, distinction 17, article 1',
    ]);
    expect(disagreements).toEqual([]);
  });
});
