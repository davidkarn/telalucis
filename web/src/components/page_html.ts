// A book's HTML shown in an element: cleaned (core/safe_html.ts), its Latin
// words marked to look them up when it's Latin (see latin_words.ts). Cleaned
// and given to React again only when the HTML changes: React 19 sets an
// element's HTML again whenever it's given another object for it, which
// would remake the page's text on every render (losing a selection in it,
// and the notes marked on it).
import { createElement as __, useMemo } from 'react'
import { safeHtml } from '../core/safe_html'
import { markWords } from '../../../core/latin_words'

export function PageHtml({html, latin = false, className}: {html: string, latin?: boolean, className?: string}) {
  const inner = useMemo(() => ({__html: latin ? markWords(safeHtml(html)) : safeHtml(html)}), [html, latin]);
  return __('div', {className, dangerouslySetInnerHTML: inner});
}
