// The pieces the admin panel's chart tabs (Analytics, Import stats) share: the
// range of days shown (?days=, 30 when not given), stat tiles, and daily
// charts' axes, lines and sections
import { createElement as __ } from 'react'
import { useSearchParams } from 'react-router'
import {
  CartesianGrid, Legend, Line, ResponsiveContainer, Tooltip, XAxis, YAxis,
} from 'recharts'
import { formatCount } from '../lib'
import './admin_charts.scss'

const RANGES = [7, 30, 90, 365];

const DEFAULT_RANGE = 30;

const rangeFrom = (raw: string | null): number => (
  RANGES.find((r) => String(r) === raw) ?? DEFAULT_RANGE
);

// (SVG attributes can't take the app's CSS variables)
export const GRID_COLOR = '#E2E4E3';

const CHART_HEIGHT = 240;

// "2026-12-08" as "Dec 8"
export const shortDay = (day: string): string => (
  new Date(`${day}T00:00:00Z`).toLocaleDateString('en-US', {
    month: 'short', day: 'numeric', timeZone: 'UTC',
  })
);

// The days shown, from the address
export const useRange = (): number => {
  const [searchParams] = useSearchParams();
  return rangeFrom(searchParams.get('days'));
};

export function RangeSelect() {
  const [searchParams, setSearchParams] = useSearchParams();

  return (
    __('label', {className: 'range'},
      'Last',
      __('select', {
        value:    rangeFrom(searchParams.get('days')),
        onChange: (e: React.ChangeEvent<HTMLSelectElement>) => {
          const next = rangeFrom(e.target.value);
          const params: Record<string, string> = next === DEFAULT_RANGE ? {} : {days: String(next)};
          setSearchParams(params, {replace: true});
        },
      },
        RANGES.map((r) => __('option', {key: r, value: r}, `${r} days`))
      )
    )
  );
}

// A daily chart's grid, axes, tooltip and legend; decimals: its values
// aren't counts. The legend and tooltip are in the series' order, not by name.
export const dailyAxes = ({decimals}: {decimals?: boolean} = {}) => [
  __(CartesianGrid, {key: 'grid', stroke: GRID_COLOR, vertical: false}),
  __(XAxis, {
    key: 'x', dataKey: 'day', tickFormatter: shortDay, tick: {fontSize: 12}, minTickGap: 16,
  }),
  __(YAxis, {
    key: 'y', allowDecimals: decimals === true, tick: {fontSize: 12}, width: 48,
    tickFormatter: (n: number) => formatCount(n),
  }),
  __(Tooltip, {key: 'tooltip', itemSorter: () => 0, labelFormatter: (day: unknown) => shortDay(String(day))}),
  __(Legend, {key: 'legend', itemSorter: null, wrapperStyle: {fontSize: 13}}),
];

// A daily line, through the days with no value (a day with no sessions has
// no pages per session)
export const line = (dataKey: string, name: string, stroke: string) => (
  __(Line, {key: dataKey, type: 'monotone', dataKey, name, stroke, dot: false, connectNulls: true})
);

export function Stat({label, value, note}: {label: string, value: string, note?: string}) {
  return (
    __('li', {className: 'stat'},
      __('span', {className: 'stat-value'}, value),
      __('span', {className: 'stat-label'}, label),
      note !== undefined && __('span', {className: 'stat-note muted'}, note)
    )
  );
}

export function ChartSection({title, chart}: {title: string, chart: React.ReactElement}) {
  return (
    __('section', {className: 'admin-section chart-section'},
      __('h2', {}, title),
      __(ResponsiveContainer, {width: '100%', height: CHART_HEIGHT, children: chart})
    )
  );
}
