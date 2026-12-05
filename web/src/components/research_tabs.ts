// The research section's two halves, atop its sidebar: the reader's
// conversations and their notes (see core/research.ts)
import { createElement as __ } from 'react'
import { Link } from 'react-router'
import { MessagesSquare, NotebookPen } from 'lucide-react'
import { NEW_CHAT_PATH, notesPath } from '../core/research'
import './research_tabs.scss'

export function ResearchTabs({shown, onFollow}: {shown: 'conversations' | 'notes', onFollow?: () => void}) {
  const tab = (key: typeof shown, to: string, label: string, icon: typeof NotebookPen) => (
    __(Link, {
      to,
      className:      'research-tab' + (shown === key ? ' current' : ''),
      'aria-current': shown === key ? 'page' : undefined,
      onClick:        onFollow,
    }, __(icon, {size: 15, 'aria-hidden': true}), label)
  );

  return (
    __('nav', {className: 'research-tabs', 'aria-label': 'Research'},
      tab('conversations', NEW_CHAT_PATH, 'Conversations', MessagesSquare),
      tab('notes', notesPath(null), 'Notes', NotebookPen),
    )
  );
}
