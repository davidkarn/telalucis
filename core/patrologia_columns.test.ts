import { describe, expect, it } from '@jest/globals';
import type { SuryaBlock, SuryaPage } from '../types.ts';
import { headColumns, scanColumns } from './patrologia_columns.ts';

const head = (html: string, x0: number, x1: number) => ({
  label: 'PageHeader', html, bbox: [x0, 50, x1, 80],
}) as SuryaBlock;
const page = (page: number, ...blocks: SuryaBlock[]): SuryaPage => ({ page, blocks, image_bbox: [0, 0, 1000, 1500] });
const numbered = (i: number, left: string, right: string) => page(i, head(left, 90, 120), head(right, 880, 910));

describe('headColumns', () => {
  it('reads the left column from the numbers at either side of the running head', () => {
    expect(headColumns(numbered(1, '101', '102'))).toEqual([101, 101]);
    expect(headColumns(page(1, head('47 HUGONIS DE S. VICTORE OPP.', 120, 560), head('EXEGETICA. 48', 570, 960))))
      .toEqual([47, 47]);
  });
});

describe('scanColumns', () => {
  it('puts right a misread page by its neighbours, and leaves pages before the first read without', () => {
    const scans = [
      page(0),
      ...[101, 103, 105, 107, 109, 111, 113, 115].map((c, i) => (
        i === 3 ? numbered(i + 1, '407', '408') : numbered(i + 1, String(c), String(c + 1))
      )),
    ];
    expect(scanColumns(scans)).toEqual([undefined, 101, 103, 105, 107, 109, 111, 113, 115]);
  });

  it('leaves out a page scanned again', () => {
    const scans = [101, 103, 105, 103, 107, 109, 111].map((c, i) => numbered(i, String(c), String(c + 1)));
    expect(scanColumns(scans)[3]).toBeUndefined();
  });
});
