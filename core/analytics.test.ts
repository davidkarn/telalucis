import {
  analyticsDays, analyticsSince, dailyAnalytics, mean, median, periodTotals, sessionBuckets,
  type Session,
} from './analytics.ts';

const session = (day: string, pages: number, books = 1): Session => ({ day, views: pages, pages, books });

describe('analyticsDays', () => {
  it('gives the days up to today, the earliest first', () => {
    expect(analyticsDays(new Date('2026-12-08T15:00:00Z'), 3)).toEqual(['2026-12-06', '2026-12-07', '2026-12-08']);
  });

  it('crosses months', () => {
    expect(analyticsDays(new Date('2026-03-01T00:30:00Z'), 2)).toEqual(['2026-02-28', '2026-03-01']);
  });

  it('starts at the first day\'s midnight, UTC', () => {
    expect(analyticsSince(['2026-12-06', '2026-12-07']).toISOString()).toBe('2026-12-06T00:00:00.000Z');
  });
});

describe('mean and median', () => {
  it('are null of nothing', () => {
    expect(mean([])).toBeNull();
    expect(median([])).toBeNull();
  });

  it('round to two places', () => {
    expect(mean([1, 2, 2])).toBe(1.67);
  });

  it('take the middle value, or the mean of the middle two', () => {
    expect(median([5, 1, 3])).toBe(3);
    expect(median([4, 1, 3, 2])).toBe(2.5);
  });
});

describe('sessionBuckets', () => {
  it('counts the sessions by their pages', () => {
    const buckets = sessionBuckets([1, 1, 2, 5, 9, 10, 25].map((p) => session('2026-12-08', p)));
    expect(buckets.map((b) => [b.label, b.sessions])).toEqual([
      ['1', 2], ['2', 1], ['3', 0], ['4', 0], ['5–9', 2], ['10–19', 1], ['20+', 1],
    ]);
  });
});

describe('dailyAnalytics', () => {
  it('gives every day, those with nothing at 0', () => {
    const daily = dailyAnalytics(['2026-12-07', '2026-12-08'], {
      sessions:      [session('2026-12-08', 4, 1), session('2026-12-08', 2, 2)],
      visitors:      [{ day: '2026-12-08', count: 2 }],
      accounts:      [{ day: '2026-12-07', count: 1 }],
      conversations: [],
      notes:         [{ day: '2026-12-08', count: 3 }],
    });

    expect(daily).toEqual([
      {
        day:             '2026-12-07',
        sessions:        0,
        views:           0,
        visitors:        0,
        pagesPerSession: null,
        booksPerSession: null,
        accounts:        1,
        conversations:   0,
        notes:           0,
      },
      {
        day:             '2026-12-08',
        sessions:        2,
        views:           6,
        visitors:        2,
        pagesPerSession: 3,
        booksPerSession: 1.5,
        accounts:        0,
        conversations:   0,
        notes:           3,
      },
    ]);
    expect(periodTotals(daily)).toEqual({ sessions: 2, views: 6, accounts: 1, conversations: 0, notes: 3 });
  });
});
