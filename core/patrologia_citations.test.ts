import { describe, expect, it } from '@jest/globals';
import { patrologiaColumn, patrologiaPlace } from './patrologia_citations.ts';
import type { CitationPart } from './summa_thml.ts';

const cited = (raw: string, location = '', collection: string | null = null, issue: string | null = null) => (
  patrologiaColumn({ raw, location, collection, issue })
);

describe('patrologiaColumn', () => {
  it('reads the volume and column from the raw text', () => {
    expect(cited('St. Aug., De quant. animae, 16, n. 27 (PL 32, 1050—1051):')).toEqual({ volume: 32, column: 1050 });
    expect(cited('Sentent., pars VIIIa, c. x. Migne, P. L., t. CLXXXVI, 975.')).toEqual({ volume: 186, column: 975 });
    expect(cited('Migne, Pat. Lat., Vol. 151, pp. 307-309.')).toEqual({ volume: 151, column: 307 });
    expect(cited('Cf. also Contra Faustum, XXII, 17 (ML 42, 418)')).toEqual({ volume: 42, column: 418 });
  });

  it('reads them from the collection, issue and location', () => {
    expect(cited('Ib. 30; M 164, 364.', '364', 'Patrologia Latina', '164')).toEqual({ volume: 164, column: 364 });
    expect(cited('In Ex. ...', 'XXII, 17, 418', 'Patrologia Latina', 'XLII')).toEqual({ volume: 42, column: 418 });
  });

  it('leaves the Greek series, and others\' citations', () => {
    expect(cited('In Exodum, 2:1 (P. G., 69, 436 B)', '436 B', 'Patrologia Graeca', '69')).toBeUndefined();
    expect(cited('De Trinitate, XII, 5, 5', '5, 5')).toBeUndefined();
  });
});

describe('patrologiaPlace', () => {
  const works = [
    { id: 'pl-183-35-sermones', collection: 'Patrologia Latina', firstVolume: 183, lastVolume: 183 },
    { id: 'pl-182-67-epistolae', collection: 'Patrologia Latina', firstVolume: 182, lastVolume: 183 },
  ];
  const pages: Record<string, { parts: CitationPart[] }[]> = {
    'pl-182-67-epistolae': [{ parts: [{ type: 'volume', value: 183 }, { type: 'page', value: 20 }] }],
    'pl-183-35-sermones':  [{ parts: [{ type: 'volume', value: 183 }, { type: 'page', value: 1001 }] }],
  };

  it('points a citation at the work with the column, in a work printed in two volumes too', () => {
    const place = (raw: string) => patrologiaPlace({ raw, location: '' }, works, (id) => pages[id] ?? []);
    expect(place('Serm. 45 (PL 183, 1001)')).toEqual({
      bookId: 'pl-183-35-sermones', places: [[{ type: 'volume', value: 183 }, { type: 'page', value: 1001 }]],
    });
    expect(place('Ep. 300 (PL 183, 20)')?.bookId).toBe('pl-182-67-epistolae');
    expect(place('PL 183, 3000')).toBeUndefined();
  });
});
