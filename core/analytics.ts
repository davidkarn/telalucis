// The admin panel's analytics (GET /admin/analytics): readers' sessions,
// the books and pages they read, and the accounts, conversations and notes
// made, a day at a time over the last days. A session is a visitor's views
// with no gap between them longer than SESSION_GAP_MINUTES; as a visitor's
// id changes each day (see core/page_views.ts), a session ends at midnight
// (UTC) at the latest, and a reader coming back another day is another
// visitor. Pure functions; model/page_views.ts cuts the views into sessions.

export const SESSION_GAP_MINUTES = 30;

// How many days back the analytics can go, and go when not asked
export const MAX_ANALYTICS_DAYS = 365;
export const DEFAULT_ANALYTICS_DAYS = 30;

const DAY_MS = 24 * 60 * 60 * 1000;

// A session: the day (UTC) it began, its views, and the distinct pages and
// books it saw
export type Session = { day: string, views: number, pages: number, books: number };

// How many rows (accounts, conversations or notes) were made each day
export type DayCount = { day: string, count: number };

export type AnalyticsDay = {
  day: string,
  sessions: number,
  views: number,
  visitors: number,
  pagesPerSession: number | null,
  booksPerSession: number | null,
  accounts: number,
  conversations: number,
  notes: number,
};

export type Spread = { mean: number | null, median: number | null };

// The sessions with so many pages: "1", "2", ..., "5-9", "20+"
export type SessionBucket = { label: string, sessions: number };

// [the least pages, the most (null: no most), its label]
const BUCKETS: [number, number | null, string][] = [
  [1, 1, '1'], [2, 2, '2'], [3, 3, '3'], [4, 4, '4'],
  [5, 9, '5–9'], [10, 19, '10–19'], [20, null, '20+'],
];

// The days (UTC, "2026-12-08") from `days` days before `today` to it, the
// earliest first
export const analyticsDays = (today: Date, days: number): string[] => (
  Array.from({ length: days }, (_, i) => (
    new Date(today.getTime() - (days - 1 - i) * DAY_MS).toISOString().slice(0, 10)
  ))
);

// The first moment of the first of these days
export const analyticsSince = (days: string[]): Date => (
  new Date(`${ days[0] ?? '1970-01-01' }T00:00:00Z`)
);

const round = (n: number): number => Math.round(n * 100) / 100;

export const mean = (values: number[]): number | null => (
  values.length === 0 ? null : round(values.reduce((a, b) => a + b, 0) / values.length)
);

export const median = (values: number[]): number | null => {
  const sorted = [...values].sort((a, b) => a - b);
  const mid    = Math.floor(sorted.length / 2);

  if (sorted.length === 0) {
    return null;
  }
  else if (sorted.length % 2 === 1) {
    return sorted[mid]!;
  }
  else {
    return round((sorted[mid - 1]! + sorted[mid]!) / 2);
  }
};

export const spread = (values: number[]): Spread => (
  { mean: mean(values), median: median(values) }
);

// How many sessions saw so many pages, in BUCKETS
export const sessionBuckets = (sessions: Session[]): SessionBucket[] => (
  BUCKETS.map(([least, most, label]) => ({
    label,
    sessions: sessions.filter((s) => (
      s.pages >= least && (most === null || s.pages <= most)
    )).length,
  }))
);

const countsByDay = (counts: DayCount[]): Map<string, number> => (
  new Map(counts.map((c) => [c.day, c.count]))
);

// Each day's sessions, views and the rest, every day there, those with
// nothing at 0
export const dailyAnalytics = (days: string[], data: {
  sessions: Session[],
  visitors: DayCount[],
  accounts: DayCount[],
  conversations: DayCount[],
  notes: DayCount[],
}): AnalyticsDay[] => {
  const visitors      = countsByDay(data.visitors);
  const accounts      = countsByDay(data.accounts);
  const conversations = countsByDay(data.conversations);
  const notes         = countsByDay(data.notes);
  const byDay         = Map.groupBy(data.sessions, (s) => s.day);

  return days.map((day) => {
    const sessions = byDay.get(day) ?? [];
    return {
      day,
      sessions:        sessions.length,
      views:           sessions.reduce((n, s) => n + s.views, 0),
      visitors:        visitors.get(day) ?? 0,
      pagesPerSession: mean(sessions.map((s) => s.pages)),
      booksPerSession: mean(sessions.map((s) => s.books)),
      accounts:        accounts.get(day) ?? 0,
      conversations:   conversations.get(day) ?? 0,
      notes:           notes.get(day) ?? 0,
    };
  });
};

export type PeriodTotals = {
  sessions: number, views: number, accounts: number, conversations: number, notes: number,
};

// The days' sessions, views, and accounts, conversations and notes made
export const periodTotals = (daily: AnalyticsDay[]): PeriodTotals => {
  const sum = (key: keyof PeriodTotals) => daily.reduce((n, d) => n + d[key], 0);
  return {
    sessions:      sum('sessions'),
    views:         sum('views'),
    accounts:      sum('accounts'),
    conversations: sum('conversations'),
    notes:         sum('notes'),
  };
};
