import { describe, expect, it } from '@jest/globals';
import { importStats, type Milestone, type MilestoneCount } from './import_stats.ts';

const count = (
  day: string | null, milestone: Milestone, books: number, pages: number, uncounted = 0,
): MilestoneCount => ({ day, milestone, books, pages, uncounted });

const DAYS = ['2026-12-23', '2026-12-24', '2026-12-25'];

describe('importStats', () => {
  const stats = importStats(DAYS, [
    count(null, 'scanned', 10, 3000, 4),
    count('2026-12-01', 'scanned', 5, 1000),
    count('2026-12-23', 'scanned', 2, 700),
    count('2026-12-25', 'scanned', 1, 300, 1),
    count('2026-12-24', 'imported', 3, 900),
  ]);

  it('counts every book in the totals, those of the days in the period', () => {
    expect(stats.totals.scanned).toEqual({ books: 18, pages: 5000 });
    expect(stats.period.scanned).toEqual({ books: 3, pages: 1000 });
    expect(stats.period.imported).toEqual({ books: 3, pages: 900 });
  });

  it('gives every day, those with nothing at 0', () => {
    expect(stats.daily.map((d) => [d.day, d.books.scanned, d.pages.scanned])).toEqual([
      ['2026-12-23', 2, 700], ['2026-12-24', 0, 0], ['2026-12-25', 1, 300],
    ]);
  });

  it('counts the books so far from those before the days and those undated', () => {
    expect(stats.daily.map((d) => d.booksSoFar.scanned)).toEqual([17, 17, 18]);
    expect(stats.daily.map((d) => d.booksSoFar.imported)).toEqual([0, 3, 3]);
  });

  it('says how many books have no day, or pages not counted', () => {
    expect(stats.undated).toEqual({ scanned: 10, imported: 0, crawled: 0 });
    expect(stats.uncounted).toEqual({ scanned: 5, imported: 0, crawled: 0 });
  });
});
