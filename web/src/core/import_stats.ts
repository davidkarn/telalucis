// The Import stats tab's charts (components/admin_import_stats.ts). Pure
// functions.
import type { ImportMilestone, ImportStatsDay } from '../api'

// More days than this are shown a week at a time: a day's bars would be too
// thin to see
const MOST_DAYS_BY_DAY = 30;

const DAYS_IN_WEEK = 7;

const sumDays = (
  days: ImportStatsDay[], unit: 'books' | 'pages',
): Record<ImportMilestone, number> => {
  const sum = (m: ImportMilestone) => days.reduce((n, d) => n + d[unit][m], 0);
  return { scanned: sum('scanned'), imported: sum('imported'), crawled: sum('crawled') };
};

// The days (the earliest first) in weeks ending with the last day, each named
// by its first day; the first week is shorter when they don't divide evenly
const inWeeks = (daily: ImportStatsDay[]): ImportStatsDay[] => {
  const first  = daily.length % DAYS_IN_WEEK;
  const starts = [
    ...(first > 0 ? [0] : []),
    ...Array.from({length: Math.floor(daily.length / DAYS_IN_WEEK)}, (_, i) => first + i * DAYS_IN_WEEK),
  ];

  return starts.map((start, i) => {
    const week = daily.slice(start, starts[i + 1]);
    return {
      day:        week[0]!.day,
      books:      sumDays(week, 'books'),
      pages:      sumDays(week, 'pages'),
      booksSoFar: week.at(-1)!.booksSoFar,
    };
  });
};

// What the bars show: the days, or weeks when there are many
export const barPeriods = (
  daily: ImportStatsDay[],
): { unit: 'day' | 'week', periods: ImportStatsDay[] } => (
  daily.length > MOST_DAYS_BY_DAY
    ? { unit: 'week', periods: inWeeks(daily) }
    : { unit: 'day', periods: daily }
);
