import { describe, expect, it } from '@jest/globals';
import { archiveIdOf, yearOf } from './publication_years.ts';

describe('yearOf', () => {
  it('reads archive.org\'s year, or the first year in its date', () => {
    expect(yearOf('1953-04-01T00:00:00Z', 1953, 2026)).toBe(1953);
    expect(yearOf('[c1934]', undefined, 2026)).toBe(1934);
    expect(yearOf('1890-1900', undefined, 2026)).toBe(1890);
    expect(yearOf(['1911'], '1911', 2026)).toBe(1911);
  });

  it('takes no year that isn\'t one a book was published in', () => {
    expect(yearOf('19--', undefined, 2026)).toBeNull();
    expect(yearOf('2099', undefined, 2026)).toBeNull();
    expect(yearOf(undefined, 0, 2026)).toBeNull();
  });
});

describe('archiveIdOf', () => {
  it('takes the item from its url, or its id when it has no url', () => {
    expect(archiveIdOf({ id: 'god', url: 'https://archive.org/details/godhisknowabilit00pohluoft' }))
      .toBe('godhisknowabilit00pohluoft');
    expect(archiveIdOf({ id: 'thomist-a-speculative-quarterly-review_1953-04_16_2', url: null }))
      .toBe('thomist-a-speculative-quarterly-review_1953-04_16_2');
  });

  it('takes none for a book from elsewhere', () => {
    expect(archiveIdOf({ id: 'npnf211-dialogues', url: 'https://www.ccel.org/ccel/schaff/npnf211.ii.iv.html' })).toBeNull();
    expect(archiveIdOf({ id: 'pl-4-925-cena', url: null })).toBeNull();
  });
});
