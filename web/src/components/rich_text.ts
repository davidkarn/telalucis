// A note's formatted text, shown (cleaned again here: core/note_html.ts)
import { createElement as __, useMemo } from 'react'
import { safeNoteHtml } from '../core/note_html'
import './rich_text.scss'

export function RichText({html, className}: {html: string, className?: string}) {
  const safe = useMemo(() => safeNoteHtml(html), [html]);
  return __('div', {className: 'rich-text' + (className === undefined ? '' : ` ${className}`), dangerouslySetInnerHTML: {__html: safe}});
}
