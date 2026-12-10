// The notes page's filters (see pages/notes.ts): words searched for in the
// notes (their quotes, what was written, their books' titles and authors),
// and text their book's title and author must have, each suggested from the
// books the reader's notes are on. Kept in the page's URL (?q=, ?title=,
// ?author=), written once typing stops; a note's filter icons set them too.
// The tag the notes are shown for (?tag=, chosen on a note or in the sidebar)
// is shown here, to remove. A folder with folders in it (nestable) can show
// their notes with its own (?nested=1). For keeping a box of index cards up
// to date: only the notes made on a day or after (?after=YYYY-MM-DD), and
// only those never printed as cards, or changed since (?unprinted=1).
import { createElement as __ } from 'react'
import { useSearchParams } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { Search, Tag, X } from 'lucide-react'
import { notesBooksQuery } from '../queries'
import { hasNotesFilter, withParam } from '../core/notes'
import { useDebouncedSearchParam } from '../lib'
import './notes_filter.scss'

// How long typing must stop for before the notes are filtered
const TYPING_MS = 300;

export function NotesFilterBar({nestable = false}: {nestable?: boolean}) {
  const [q, setQ]           = useDebouncedSearchParam('q', TYPING_MS);
  const [title, setTitle]   = useDebouncedSearchParam('title', TYPING_MS);
  const [author, setAuthor] = useDebouncedSearchParam('author', TYPING_MS);
  const [params, setParams] = useSearchParams();
  const tag                 = params.get('tag') ?? '';
  const nested              = params.get('nested') === '1';
  const after               = params.get('after') ?? '';
  const unprinted           = params.get('unprinted') === '1';
  const books               = useQuery(notesBooksQuery());
  const titles              = [...new Set(books.data?.items.map((b) => b.title) ?? [])];
  const authors             = [...new Set(books.data?.items.map((b) => b.author) ?? [])]
    .filter((a) => a.length > 0)
    .sort((a, b) => a.localeCompare(b));

  const field = (
    className: string, label: string, value: string, set: (v: string) => void, list?: string,
  ) => (
    __('input', {
      className, value, list,
      type:          'search',
      placeholder:   label,
      'aria-label':  label,
      onChange:      (e: React.ChangeEvent<HTMLInputElement>) => set(e.target.value),
    })
  );

  return (
    __('div', {className: 'notes-filter'},
      __('label', {className: 'notes-filter-search'},
        __(Search, {size: 15, 'aria-hidden': true}),
        field('notes-filter-q', 'Search notes', q, setQ),
      ),
      field('notes-filter-title', 'Book title', title, setTitle, 'notes-filter-titles'),
      field('notes-filter-author', 'Author', author, setAuthor, 'notes-filter-authors'),
      __('datalist', {id: 'notes-filter-titles'}, titles.map((t) => __('option', {key: t, value: t}))),
      __('datalist', {id: 'notes-filter-authors'}, authors.map((a) => __('option', {key: a, value: a}))),
      tag.length > 0 && __('span', {className: 'notes-filter-tag'},
        __(Tag, {size: 12, 'aria-hidden': true}), tag,
        __('button', {
          type: 'button', title: 'Show notes with any tags', 'aria-label': `Stop showing only notes tagged ${tag}`,
          onClick: () => setParams((p) => withParam(p, 'tag', null)),
        }, __(X, {size: 12})),
      ),
      __('label', {className: 'notes-filter-after', title: 'Only the notes made on this day or after'},
        'Made since',
        __('input', {
          type:         'date',
          value:        after,
          'aria-label': 'Only the notes made on this day or after',
          onChange:     (e: React.ChangeEvent<HTMLInputElement>) => (
            setParams((p) => withParam(p, 'after', e.target.value.length > 0 ? e.target.value : null))
          ),
        }),
      ),
      __('label', {className: 'notes-filter-nested', title: 'Only the notes never printed as cards, or changed since'},
        __('input', {
          type:     'checkbox',
          checked:  unprinted,
          onChange: () => setParams((p) => withParam(p, 'unprinted', unprinted ? null : '1')),
        }),
        'Not printed yet, or changed',
      ),
      nestable && __('label', {className: 'notes-filter-nested'},
        __('input', {
          type:     'checkbox',
          checked:  nested,
          onChange: () => setParams((p) => withParam(p, 'nested', nested ? null : '1')),
        }),
        'Include its folders',
      ),
      hasNotesFilter({q, title, author, tag, after, unprinted: unprinted ? '1' : ''}) && __('button', {
        type:      'button',
        className: 'notes-filter-clear',
        onClick:   () => {
          setQ('');
          setTitle('');
          setAuthor('');
          setParams((p) => withParam(withParam(withParam(p, 'tag', null), 'after', null), 'unprinted', null));
        },
      }, __(X, {size: 14, 'aria-hidden': true}), 'Clear'),
    )
  );
}
