// The admin panel's Analytics tab (/tl-admin/analytics): readers' sessions
// (a visitor's page views with no gap over half an hour; visitors are known
// only for a day, so a session ends at midnight UTC, and a reader coming
// back another day counts as a new visitor), how many pages and books a
// session reads, the books and pages most read, and the accounts,
// conversations and notes made, over the last 7, 30, 90 or 365 days
// (?days=, 30 when not given). Views from bots and from browsers asking not
// to be tracked aren't counted.
import { createElement as __ } from 'react'
import { Link, useSearchParams } from 'react-router'
import { keepPreviousData, useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import {
  Bar, BarChart, CartesianGrid, Legend, Line, LineChart, ResponsiveContainer, Tooltip,
  XAxis, YAxis,
} from 'recharts'
import type { AdminAnalytics, AnalyticsSpread } from '../api'
import { adminAnalyticsQuery } from '../queries'
import { formatCount } from '../lib'
import { LoadingSpinner } from './loading_spinner'
import './admin_analytics.scss'

const RANGES = [7, 30, 90, 365];

const DEFAULT_RANGE = 30;

const rangeFrom = (raw: string | null): number => (
  RANGES.find((r) => String(r) === raw) ?? DEFAULT_RANGE
);

// The charts' colors, the app's (SVG attributes can't take its CSS variables)
const COLORS = {
  primary: '#443969',
  accent:  '#6B484C',
  blue:    '#1E91D9',
  brown:   '#855E43',
  grid:    '#E2E4E3',
};

const CHART_HEIGHT = 240;

// "2026-12-08" as "Dec 8"
const shortDay = (day: string): string => (
  new Date(`${day}T00:00:00Z`).toLocaleDateString('en-US', {
    month: 'short', day: 'numeric', timeZone: 'UTC',
  })
);

const formatSpread = (s: AnalyticsSpread): string => (
  s.mean === null ? '–' : `${s.mean} (median ${s.median})`
);

export function AdminAnalytics() {
  const [searchParams, setSearchParams] = useSearchParams();
  const days   = rangeFrom(searchParams.get('days'));
  const result = useQuery({...adminAnalyticsQuery(days), placeholderData: keepPreviousData});

  return (
    __('div', {className: 'admin-analytics' + (result.isPlaceholderData ? ' loading' : '')},
      __('div', {className: 'analytics-heading'},
        __('h1', {}, 'Analytics'),
        __('label', {className: 'range'},
          'Last',
          __('select', {
            value:    days,
            onChange: (e: React.ChangeEvent<HTMLSelectElement>) => {
              const next = rangeFrom(e.target.value);
              const params: Record<string, string> = next === DEFAULT_RANGE ? {} : {days: String(next)};
              setSearchParams(params, {replace: true});
            },
          },
            RANGES.map((r) => __('option', {key: r, value: r}, `${r} days`))
          )
        )
      ),
      match(result)
        .with({status: 'pending'}, () => __(LoadingSpinner, {}))
        .with({status: 'error'}, (r) => (
          __('p', {className: 'error'}, "Couldn't load the analytics: ", r.error.message)
        ))
        .otherwise((r) => __(AnalyticsSections, {analytics: r.data}))
    )
  );
}

function AnalyticsSections({analytics}: {analytics: AdminAnalytics}) {
  const {period, totals, perSession} = analytics;

  return (
    __('div', {className: 'analytics-sections'},
      __('p', {className: 'muted'},
        'A session is a visitor\'s page views with no gap over '
          + `${analytics.sessionGapMinutes} minutes. Visitors are known only for a day (UTC), `
          + 'so a reader coming back another day counts again. Bots and browsers asking not to '
          + 'be tracked aren\'t counted.'
      ),
      __('ul', {className: 'stat-tiles'},
        __(Stat, {label: 'Sessions', value: formatCount(period.sessions)}),
        __(Stat, {label: 'Page views', value: formatCount(period.views)}),
        __(Stat, {label: 'Pages per session', value: formatSpread(perSession.pages)}),
        __(Stat, {label: 'Books per session', value: formatSpread(perSession.books)}),
        __(Stat, {
          label: 'Accounts', value: formatCount(totals.accounts),
          note:  `${formatCount(period.accounts)} new`,
        }),
        __(Stat, {
          label: 'Conversations', value: formatCount(totals.conversations),
          note:  `${formatCount(period.conversations)} new`,
        }),
        __(Stat, {
          label: 'Notes', value: formatCount(totals.notes),
          note:  `${formatCount(period.notes)} new`,
        }),
      ),
      __(ChartSection, {title: 'Sessions and visitors per day', chart:
        __(LineChart, {data: analytics.daily},
          ...dailyAxes(),
          line('sessions', 'Sessions', COLORS.primary),
          line('visitors', 'Visitors', COLORS.blue),
          line('views', 'Page views', COLORS.brown),
        ),
      }),
      __(ChartSection, {title: 'Pages and books per session (mean, by day)', chart:
        __(LineChart, {data: analytics.daily},
          ...dailyAxes({decimals: true}),
          line('pagesPerSession', 'Pages', COLORS.primary),
          line('booksPerSession', 'Books', COLORS.accent),
        ),
      }),
      __(ChartSection, {title: 'Sessions by pages read', chart:
        __(BarChart, {data: analytics.pagesPerSession},
          __(CartesianGrid, {stroke: COLORS.grid, vertical: false}),
          __(XAxis, {dataKey: 'label', tick: {fontSize: 12}}),
          __(YAxis, {allowDecimals: false, tick: {fontSize: 12}, width: 40}),
          __(Tooltip, {}),
          __(Bar, {dataKey: 'sessions', name: 'Sessions', fill: COLORS.primary}),
        ),
      }),
      __(ChartSection, {title: 'New accounts, conversations and notes per day', chart:
        __(BarChart, {data: analytics.daily},
          ...dailyAxes(),
          __(Bar, {dataKey: 'accounts', name: 'Accounts', fill: COLORS.primary}),
          __(Bar, {dataKey: 'conversations', name: 'Conversations', fill: COLORS.blue}),
          __(Bar, {dataKey: 'notes', name: 'Notes', fill: COLORS.brown}),
        ),
      }),
      __(TopBooks, {analytics}),
      __(TopPages, {analytics}),
    )
  );
}

// A daily chart's grid, axes, tooltip and legend; decimals: its values
// aren't counts
const dailyAxes = ({decimals}: {decimals?: boolean} = {}) => [
  __(CartesianGrid, {key: 'grid', stroke: COLORS.grid, vertical: false}),
  __(XAxis, {
    key: 'x', dataKey: 'day', tickFormatter: shortDay, tick: {fontSize: 12}, minTickGap: 16,
  }),
  __(YAxis, {key: 'y', allowDecimals: decimals === true, tick: {fontSize: 12}, width: 40}),
  __(Tooltip, {key: 'tooltip', labelFormatter: (day: unknown) => shortDay(String(day))}),
  __(Legend, {key: 'legend', wrapperStyle: {fontSize: 13}}),
];

// A daily line, through the days with no value (a day with no sessions has
// no pages per session)
const line = (dataKey: string, name: string, stroke: string) => (
  __(Line, {key: dataKey, type: 'monotone', dataKey, name, stroke, dot: false, connectNulls: true})
);

function Stat({label, value, note}: {label: string, value: string, note?: string}) {
  return (
    __('li', {className: 'stat'},
      __('span', {className: 'stat-value'}, value),
      __('span', {className: 'stat-label'}, label),
      note !== undefined && __('span', {className: 'stat-note muted'}, note)
    )
  );
}

function ChartSection({title, chart}: {title: string, chart: React.ReactElement}) {
  return (
    __('section', {className: 'admin-section chart-section'},
      __('h2', {}, title),
      __(ResponsiveContainer, {width: '100%', height: CHART_HEIGHT, children: chart})
    )
  );
}

function TopBooks({analytics}: {analytics: AdminAnalytics}) {
  return (
    __('section', {className: 'admin-section'},
      __('h2', {}, 'Most read books'),
      analytics.topBooks.length === 0
        ? __('p', {className: 'muted'}, 'No views yet.')
        : __('table', {className: 'top-table'},
          __('thead', {},
            __('tr', {},
              __('th', {}, 'Book'), __('th', {className: 'num'}, 'Views'),
              __('th', {className: 'num'}, 'Visitors')
            )
          ),
          __('tbody', {},
            analytics.topBooks.map((b) => (
              __('tr', {key: b.bookId},
                __('td', {},
                  __(Link, {to: `/books/${encodeURIComponent(b.bookId)}`}, __('cite', {}, b.title)),
                  b.author.length > 0 && __('span', {className: 'muted'}, ' ', b.author)
                ),
                __('td', {className: 'num'}, formatCount(b.views)),
                __('td', {className: 'num'}, formatCount(b.visitors))
              )
            ))
          )
        )
    )
  );
}

function TopPages({analytics}: {analytics: AdminAnalytics}) {
  return (
    __('section', {className: 'admin-section'},
      __('h2', {}, 'Most read pages'),
      analytics.topPages.length === 0
        ? __('p', {className: 'muted'}, 'No views yet.')
        : __('table', {className: 'top-table'},
          __('thead', {},
            __('tr', {},
              __('th', {}, 'Page'), __('th', {className: 'num'}, 'Views'),
              __('th', {className: 'num'}, 'Visitors')
            )
          ),
          __('tbody', {},
            analytics.topPages.map((p) => (
              __('tr', {key: `${p.bookId}/${p.pageNumber}`},
                __('td', {},
                  __(Link, {to: `/books/${encodeURIComponent(p.bookId)}/pages/${p.pageNumber}`},
                    __('cite', {}, p.title), ', p. ', p.printedPageNumber ?? String(p.pageNumber)
                  )
                ),
                __('td', {className: 'num'}, formatCount(p.views)),
                __('td', {className: 'num'}, formatCount(p.visitors))
              )
            ))
          )
        )
    )
  );
}
