// A Latin word's paradigm as tables (see core/inflections.ts), the cells with
// the form being read marked, and the table with it open
import { createElement as __ } from 'react'
import { lookupKey, type WiktionaryEntry } from '../../../core/latin_words'
import { comparison, paradigmTables } from '../core/inflections'
import './inflections.scss'

export function Inflections({entry, form}: {
  entry: WiktionaryEntry,
  // the lookup key of the form being read, to mark it
  form?: string,
}) {
  const isCurrent = (f: string) => form !== undefined && lookupKey(f) === form;
  const tables    = paradigmTables(entry);
  const compared  = comparison(entry);
  const open      = Math.max(0, tables.findIndex((t) => (
    t.grid.some((row) => row.some((cell) => cell.some(isCurrent))) || t.notes.some((n) => isCurrent(n.form))
  )));

  return tables.length === 0
    ? __('p', {className: 'muted'}, "This word doesn't inflect.")
    : __('div', {className: 'inflections'},
      tables.map(({table, grid, rows, cols, notes}, k) => (
        __('details', {key: table.title, open: k === open || tables.length <= 2},
          __('summary', {}, table.title),
          rows.length > 0 && __('div', {className: 'table-scroll'},
            __('table', {className: 'paradigm'},
              __('thead', {},
                __('tr', {}, __('th', {}), cols.map((j) => __('th', {key: j, scope: 'col'}, table.cols[j]!.label)))
              ),
              __('tbody', {},
                rows.map((i) => (
                  __('tr', {key: i},
                    __('th', {scope: 'row'}, table.rows[i]!.label),
                    cols.map((j) => {
                      const cell = grid[i]![j]!;
                      const current = cell.some(isCurrent) ? 'current-form' : undefined;
                      return __('td', {key: j, lang: 'la', className: current},
                        cell.length === 0
                          ? '—'
                          : cell.map((f, n) => __('span', {key: n, className: n > 0 ? 'variant' : undefined}, f))
                      );
                    }),
                  )
                ))
              ),
            )
          ),
          notes.length > 0 && __('ul', {className: 'periphrastic'},
            notes.map((n, i) => (
              __('li', {key: i}, __('span', {className: 'label'}, n.label), __('span', {lang: 'la'}, n.form))
            ))
          ),
        )
      )),
      compared.length > 0 && __('p', {className: 'comparison'},
        compared.map((p, i) => (
          __('span', {key: i},
            __('span', {className: 'label'}, p.label),
            __('span', {lang: 'la', className: isCurrent(p.form) ? 'current-form' : undefined}, p.form),
          )
        ))
      ),
    );
}
