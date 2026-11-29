import { describe, expect, it } from '@jest/globals';
import { archiveUrl, scanOffset, toRoman, withFootnotes, workAt, workPages, type QuaracchiWork } from './quaracchi_works.ts';
import type { Page, SuryaBlock, SuryaPage } from '../types.ts';

const page = (scan: number, printed: string): Page => ({ pageNumber: scan, printedPageNumber: printed, blocks: [] });

const work = (over: Partial<QuaracchiWork> = {}): QuaracchiWork => ({
  id:        'w',
  title:     'W',
  volume:    1,
  scans:     [{ results: 'a', archive: 'item-a', firstScan: 3, lastScan: 6 }],
  numbering: 'arabic',
  pages:     [1, 4],
  places:    { kind: 'pages' },
  ...over,
});

describe('workPages', () => {
  it('numbers a work\'s scans as most of them are numbered, a misread one too', () => {
    const volume            = [page(2, ''), page(3, '1'), page(4, '2'), page(5, '9'), page(6, '4'), page(7, '5')];
    const { pages, scanOf } = workPages(work(), new Map([['a', volume]]));

    expect(pages.map((p) => [p.pageNumber, p.printedPageNumber])).toEqual([[1, '1'], [2, '2'], [3, '3'], [4, '4']]);
    expect(scanOf.get(3)).toEqual({ results: 'a', scan: 5 });
  });

  it('numbers front matter in Roman numerals', () => {
    const volume    = [page(3, 'I'), page(4, ''), page(5, 'III'), page(6, 'IV')];
    const { pages } = workPages(work({ numbering: 'roman' }), new Map([['a', volume]]));

    expect(pages.map((p) => p.printedPageNumber)).toEqual(['I', 'II', 'III', 'IV']);
  });

  it('runs on from one results file to the next, and fails when its pages are not as given', () => {
    const two     = work({
      scans: [
        { results: 'a', archive: 'item-a', firstScan: 1, lastScan: 2 },
        { results: 'b', archive: 'item-b', firstScan: 3, lastScan: 4 },
      ],
    });
    const volumes = new Map([['a', [page(1, '1'), page(2, '2')]], ['b', [page(3, '3'), page(4, '4')]]]);

    expect(workPages(two, volumes).pages.map((p) => p.pageNumber)).toEqual([1, 2, 3, 4]);
    expect(() => workPages(work({ pages: [1, 5] }), new Map([['a', [3, 4, 5, 6].map((s) => page(s, String(s - 2)))]])))
      .toThrow(/not 1-5/);
  });
});

describe('scanOffset and toRoman', () => {
  it('finds the commonest difference', () => {
    expect(scanOffset([page(10, '8'), page(11, '9'), page(12, '99')], 'arabic')).toBe(-2);
    expect(scanOffset([page(10, '')], 'arabic')).toBeNull();
    expect(toRoman(88)).toBe('LXXXVIII');
  });
});

describe('withFootnotes', () => {
  const surya = (label: SuryaBlock['label'], html: string, top: number): SuryaBlock => ({
    polygon:       [],
    confidence:    1,
    label,
    raw_label:     'Text',
    reading_order: 0,
    html,
    skipped:       false,
    error:         false,
    bbox:          [0, top, 100, top + 10],
  });

  it('labels the blocks at and below the first footnote in the lower half Footnote', () => {
    const scan: SuryaPage = {
      page:       1,
      image_bbox: [0, 0, 100, 1000],
      blocks:     [
        surya('Text', '<p>Text <sup>1</sup> above.</p>', 100),
        surya('Text', '<p><sup>2</sup> High, a number beginning it.</p>', 300),
        surya('Text', '<p><sup>1</sup> Cod. W ostenditur.</p>', 800),
        surya('Text', '<p>gunt sic. Verba Scripturae ...</p>', 900),
        surya('PageFooter', '<p>44</p>', 980),
      ],
    };

    expect(withFootnotes(scan).blocks.map((b) => b.label)).toEqual(['Text', 'Text', 'Footnote', 'Footnote', 'PageFooter']);
  });
});

describe('archiveUrl and workAt', () => {
  it('links a work in one item to its first page there, one in two to a search for them', () => {
    expect(archiveUrl(work())).toBe('https://archive.org/details/item-a/page/n2');
    expect(archiveUrl(work({
      scans: [
        { results: 'a', archive: 'item-a', firstScan: 1, lastScan: 2 },
        { results: 'b', archive: 'item-b', firstScan: 3, lastScan: 4 },
      ],
    }))).toBe('https://archive.org/search?query=identifier%3Aitem-a+OR+identifier%3Aitem-b');
  });

  it('finds the work on a volume\'s page', () => {
    const works = [work({ id: 'one', pages: [1, 100] }), work({ id: 'two', pages: [101, 200] }), work({ id: 'front', numbering: 'roman' })];
    expect(workAt(works, 1, 150)?.id).toBe('two');
    expect(workAt(works, 1, 4)?.id).toBe('one');
    expect(workAt(works, 2, 150)).toBeUndefined();
  });
});
