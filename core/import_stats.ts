// The admin panel's import stats (GET /admin/import-stats): how many queued
// books, and their pages, were scanned (OCR'd), imported, and had their
// citations crawled, a day (UTC) at a time over the last days, and in all.
// Pure functions; model/import_stats.ts counts the books.

export const MILESTONES = ['scanned', 'imported', 'crawled'] as const;
export type Milestone = typeof MILESTONES[number];

// The books that reached a milestone on a day (null: when isn't known), their
// pages, and how many of them have pages not counted yet
export type MilestoneCount = {
  day: string | null,
  milestone: Milestone,
  books: number,
  pages: number,
  uncounted: number,
};

export type BooksAndPages = { books: number, pages: number };

export type ByMilestone<T> = Record<Milestone, T>;

// A day's books and pages; booksSoFar: the books by the day's end, those
// whose day isn't known among them
export type ImportStatsDay = {
  day: string,
  books: ByMilestone<number>,
  pages: ByMilestone<number>,
  booksSoFar: ByMilestone<number>,
};

// totals: in all; period: over the days. undated: the books whose day isn't
// known, in the totals only; uncounted: those whose pages aren't.
export type ImportStats = {
  totals: ByMilestone<BooksAndPages>,
  period: ByMilestone<BooksAndPages>,
  undated: ByMilestone<number>,
  uncounted: ByMilestone<number>,
  daily: ImportStatsDay[],
};

const byMilestone = <T>(valueOf: (m: Milestone) => T): ByMilestone<T> => ({
  scanned:  valueOf('scanned'),
  imported: valueOf('imported'),
  crawled:  valueOf('crawled'),
});

const sumOf = (counts: MilestoneCount[], key: 'books' | 'pages' | 'uncounted'): number => (
  counts.reduce((n, c) => n + c[key], 0)
);

// counts: every day's, not only those of `days` (the earliest first)
export const importStats = (days: string[], counts: MilestoneCount[]): ImportStats => {
  const of       = byMilestone((m) => counts.filter((c) => c.milestone === m));
  const first    = days[0] ?? '';
  const last     = days.at(-1) ?? '';
  const inPeriod = byMilestone((m) => (
    of[m].filter((c) => c.day !== null && c.day >= first && c.day <= last)
  ));
  const totalsOf = (from: ByMilestone<MilestoneCount[]>) => byMilestone((m) => ({
    books: sumOf(from[m], 'books'), pages: sumOf(from[m], 'pages'),
  }));

  return {
    totals:    totalsOf(of),
    period:    totalsOf(inPeriod),
    undated:   byMilestone((m) => sumOf(of[m].filter((c) => c.day === null), 'books')),
    uncounted: byMilestone((m) => sumOf(of[m], 'uncounted')),
    daily:     days.map((day) => {
      const onDay = byMilestone((m) => inPeriod[m].filter((c) => c.day === day));
      return {
        day,
        books:      byMilestone((m) => sumOf(onDay[m], 'books')),
        pages:      byMilestone((m) => sumOf(onDay[m], 'pages')),
        booksSoFar: byMilestone((m) => (
          sumOf(of[m].filter((c) => c.day === null || c.day <= day), 'books')
        )),
      };
    }),
  };
};
