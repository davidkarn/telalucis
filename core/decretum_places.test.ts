import { describe, expect, it } from 'vitest';
import { decretumPlaces, headPlace } from './decretum_places.ts';

const page = (pageNumber: number, ...blocks: [string, string][]) => ({
  pageNumber, blocks: blocks.map(([label, html]) => ({ label, html })),
});
const rows = (places: { pageNumber: number, parts: { type: string, value: number }[] }[], n: number) => (
  places.filter((p) => p.pageNumber === n).map((p) => p.parts.map((x) => `${ x.type[0] }${ x.value }`).join(' '))
);

describe('headPlace', () => {
  it('reads the parts, distinctions, causes and questions, not the "ST." of "QUÆST."', () => {
    expect(headPlace('DECRETI PARS PRIMA. DIST. V.')).toEqual({ part: 1, distinction: 5 });
    expect(headPlace('DECRETI PARS SECUNDA. CAUSA XXVIII. QUÆST. III.')).toEqual({ part: 2, cause: 28, question: 3 });
    expect(headPlace('DE POENIT. DIST. I.')).toEqual({ part: 2, cause: 33, question: 3, penance: true, distinction: 1 });
  });
});

describe('decretumPlaces', () => {
  it('places pages by their heads and headings, with their canons, in the treatise on penance too', () => {
    const { places } = decretumPlaces([
      page(1, ['PageHeader', 'DECRETI PARS SECUNDA. CAUSA XXXIII. QUÆST. III.'], ['SectionHeader', 'C. I. Quidam']),
      page(2, ['PageHeader', 'DE POENIT. DIST. I.'], ['SectionHeader', 'C. II. Alii']),
      page(3, ['PageHeader', 'DECRETI PARS SECUNDA. CAUSA XXXIII. QUÆST. III.']),
      page(4, ['PageHeader', 'DE POENIT. DIST. L.']),
    ]);

    expect(rows(places, 1)).toEqual(['p2 c33 q3', 'p2 c33', 'p2 c33 q3 c1']);
    expect(rows(places, 2)).toEqual(['p2 c33 q3 d1', 'p2 c33', 'p2 c33 q3 d1 c2']);
    expect(rows(places, 3)).toEqual(['p2 c33 q3 d1', 'p2 c33']);
    expect(rows(places, 4)).toEqual(['p2 c33 q3 d1', 'p2 c33']);
  });
});
