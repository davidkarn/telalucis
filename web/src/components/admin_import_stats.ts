// The admin panel's Import stats tab (/tl-admin/import-stats): how many queued
// books, and their pages, were scanned (OCR'd), imported, and had their
// citations crawled each day (UTC), over the last 7, 30, 90 or 365 days
// (?days=, 30 when not given), and in all.
import { createElement as __ } from 'react'
import { keepPreviousData, useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { Bar, BarChart, LineChart } from 'recharts'
import type { AdminImportStats as ImportStats, ImportMilestone, ImportStatsDay } from '../api'
import { barPeriods } from '../core/import_stats'
import { adminImportStatsQuery } from '../queries'
import { formatCount } from '../lib'
import { ChartSection, dailyAxes, line, RangeSelect, shortDay, Stat, useRange } from './admin_charts'
import { LoadingSpinner } from './loading_spinner'
import './admin_import_stats.scss'

// The milestones in the order a book reaches them. The colors are the app's
// purple, blue and brown, made stronger to be told apart side by side, by
// color-blind readers too.
const SERIES: { key: ImportMilestone, label: string, color: string }[] = [
  { key: 'scanned', label: 'Scanned', color: '#5B4A9E' },
  { key: 'imported', label: 'Imported', color: '#1E91D9' },
  { key: 'crawled', label: 'Crawled', color: '#B5651D' },
];

export function AdminImportStats() {
  const days   = useRange();
  const result = useQuery({...adminImportStatsQuery(days), placeholderData: keepPreviousData});

  return (
    __('div', {
      className: 'admin-charts admin-import-stats' + (result.isPlaceholderData ? ' loading' : ''),
    },
      __('div', {className: 'charts-heading'},
        __('h1', {}, 'Import stats'),
        __(RangeSelect, {})
      ),
      match(result)
        .with({status: 'pending'}, () => __(LoadingSpinner, {}))
        .with({status: 'error'}, (r) => (
          __('p', {className: 'error'}, "Couldn't load the import stats: ", r.error.message)
        ))
        .otherwise((r) => __(StatsSections, {stats: r.data}))
    )
  );
}

function StatsSections({stats}: {stats: ImportStats}) {
  const {unit, periods} = barPeriods(stats.daily);
  const per             = unit === 'week' ? 'per week (from the day shown)' : 'per day';

  return (
    __('div', {className: 'charts-sections'},
      __('p', {className: 'muted'},
        'Books from the import queue, by the day (UTC) each was first scanned, imported, and had '
          + 'its citations crawled.'
      ),
      __('ul', {className: 'stat-tiles'},
        SERIES.flatMap(({key, label}) => (['books', 'pages'] as const).map((unit) => (
          __(Stat, {
            key:   `${key}-${unit}`,
            label: `${label} ${unit}`,
            value: formatCount(stats.totals[key][unit]),
            note:  `${formatCount(stats.period[key][unit])} in the last ${stats.days} days`,
          })
        )))
      ),
      __(MissingNote, {stats}),
      __(ChartSection, {title: `Books ${per}`, chart: bars(periods, 'books')}),
      __(ChartSection, {title: `Pages ${per}`, chart: bars(periods, 'pages')}),
      __(ChartSection, {title: 'Books so far', chart:
        __(LineChart, {data: stats.daily},
          ...dailyAxes(),
          ...SERIES.map((s) => line(`booksSoFar.${s.key}`, s.label, s.color)),
        ),
      }),
      __(DailyTable, {stats}),
    )
  );
}

const bars = (periods: ImportStatsDay[], unit: 'books' | 'pages') => (
  __(BarChart, {data: periods, barGap: 2},
    ...dailyAxes(),
    ...SERIES.map((s) => (
      __(Bar, {
        key: s.key, dataKey: `${unit}.${s.key}`, name: s.label, fill: s.color,
        radius: [3, 3, 0, 0], maxBarSize: 24,
      })
    )),
  )
);

// "4 scanned, 2 crawled", of those that aren't 0
const countsText = (counts: Record<ImportMilestone, number>): string => (
  SERIES.filter((s) => counts[s.key] > 0)
    .map((s) => `${formatCount(counts[s.key])} ${s.label.toLowerCase()}`)
    .join(', ')
);

// What the daily charts and the pages leave out, if anything
function MissingNote({stats}: {stats: ImportStats}) {
  const undated   = countsText(stats.undated);
  const uncounted = countsText(stats.uncounted);

  return (undated.length > 0 || uncounted.length > 0) && (
    __('p', {className: 'muted'},
      undated.length > 0
        && `Books from before dates were kept, in the totals but not the daily charts: ${undated}. `,
      uncounted.length > 0
        && `Books whose pages aren't counted yet: ${uncounted}.`
    )
  );
}

// The days with anything, the latest first, as numbers
function DailyTable({stats}: {stats: ImportStats}) {
  const days = stats.daily
    .filter((d) => SERIES.some((s) => d.books[s.key] > 0))
    .reverse();

  return (
    __('details', {className: 'admin-section daily-table'},
      __('summary', {}, 'The days as a table'),
      days.length === 0
        ? __('p', {className: 'muted'}, 'Nothing in these days.')
        : __('table', {},
          __('thead', {},
            __('tr', {},
              __('th', {}, 'Day'),
              SERIES.flatMap((s) => [
                __('th', {key: `${s.key}-books`, className: 'num'}, `${s.label} books`),
                __('th', {key: `${s.key}-pages`, className: 'num'}, 'Pages'),
              ])
            )
          ),
          __('tbody', {},
            days.map((d) => (
              __('tr', {key: d.day},
                __('td', {}, shortDay(d.day)),
                SERIES.flatMap((s) => [
                  __('td', {key: `${s.key}-books`, className: 'num'}, formatCount(d.books[s.key])),
                  __('td', {key: `${s.key}-pages`, className: 'num'}, formatCount(d.pages[s.key])),
                ])
              )
            ))
          )
        )
    )
  );
}
