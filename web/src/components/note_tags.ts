// Tags on notes (see pages/notes.ts): a note's tags, each showing only the
// notes with it when chosen, and removed by its ×; adding one (suggested from
// the reader's tags); and, in the sidebar, all the reader's tags with how many
// notes have each. The tag shown is the page's ?tag=.
import { createElement as __, useState } from 'react'
import { Link, useLocation, useSearchParams } from 'react-router'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { Plus, Tag, X } from 'lucide-react'
import { updateNote } from '../api'
import { notesTagsQuery } from '../queries'
import { withParam } from '../core/notes'
import './note_tags.scss'

// The most tags a note has, and the longest (MAX_TAGS, MAX_TAG_LENGTH in the
// API's core/notes.ts)
const MAX_TAGS       = 30;
const MAX_TAG_LENGTH = 50;

export function NoteTags({noteId, tags}: {noteId: string, tags: string[]}) {
  const queryClient            = useQueryClient();
  const [, setSearchParams]    = useSearchParams();
  const [adding, setAdding]    = useState<string | null>(null);
  const all                    = useQuery({...notesTagsQuery(), enabled: adding !== null});
  const change                 = useMutation({
    mutationFn: (next: string[]) => updateNote(noteId, {tags: next}),
    onSuccess:  () => queryClient.invalidateQueries({queryKey: ['notes']}),
  });

  const add = (typed: string) => {
    const tag = typed.replace(/\s+/g, ' ').trim();
    if (tag.length > 0 && !tags.some((t) => t.toLowerCase() === tag.toLowerCase())) {
      change.mutate([...tags, tag]);
    }
    setAdding(null);
  };

  return (
    __('div', {className: 'note-tags'},
      tags.map((t) => (
        __('span', {key: t, className: 'note-tag'},
          __('button', {
            type: 'button', className: 'note-tag-name', title: `Show only notes tagged ${t}`,
            onClick: () => setSearchParams((p) => withParam(p, 'tag', t)),
          }, __(Tag, {size: 11, 'aria-hidden': true}), t),
          __('button', {
            type: 'button', className: 'note-tag-remove', title: `Remove the tag ${t}`, 'aria-label': `Remove the tag ${t}`,
            disabled: change.isPending,
            onClick: () => change.mutate(tags.filter((x) => x !== t)),
          }, __(X, {size: 11})),
        )
      )),
      adding === null
        ? tags.length < MAX_TAGS && __('button', {
          type: 'button', className: 'note-tag-add', title: 'Add a tag', 'aria-label': 'Add a tag',
          onClick: () => setAdding(''),
        }, __(Plus, {size: 12, 'aria-hidden': true}), tags.length === 0 ? 'Tag' : null)
        : __('form', {
          className: 'note-tag-form',
          onSubmit:  (e: React.FormEvent) => {
            e.preventDefault();
            add(adding);
          },
        },
          __('input', {
            value:        adding,
            autoFocus:    true,
            maxLength:    MAX_TAG_LENGTH,
            list:         `note-tags-${noteId}`,
            placeholder:  'Tag',
            'aria-label': 'New tag',
            onChange:     (e: React.ChangeEvent<HTMLInputElement>) => setAdding(e.target.value),
            onBlur:       () => add(adding),
            onKeyDown:    (e: React.KeyboardEvent) => {
              if (e.key === 'Escape') {
                setAdding(null);
              }
            },
          }),
          __('datalist', {id: `note-tags-${noteId}`},
            all.data?.items.filter((t) => !tags.includes(t.tag)).map((t) => __('option', {key: t.tag, value: t.tag}))
          ),
        ),
      change.isError && __('span', {className: 'error'}, change.error.message),
    )
  );
}

// The reader's tags, in the sidebar: each shows only its notes (in the folder
// shown), the one shown chosen again showing all
export function TagList({onFollow}: {onFollow: () => void}) {
  const tags           = useQuery(notesTagsQuery());
  const location       = useLocation();
  const [searchParams] = useSearchParams();
  const shown          = searchParams.get('tag')?.toLowerCase() ?? null;

  if ((tags.data?.items.length ?? 0) === 0) {
    return null;
  }
  else {
    return (
      __('div', {className: 'notes-tag-list'},
        __('h2', {}, 'Tags'),
        __('ul', {},
          tags.data!.items.map((t) => {
            const current = shown === t.tag.toLowerCase();
            const search  = withParam(searchParams, 'tag', current ? null : t.tag).toString();

            return __('li', {key: t.tag, className: current ? 'current' : undefined},
              __(Link, {to: {pathname: location.pathname, search}, onClick: onFollow},
                __(Tag, {size: 13, 'aria-hidden': true}),
                __('span', {className: 'notes-tag-name'}, t.tag),
                __('span', {className: 'notes-folder-count'}, t.noteCount),
              )
            );
          }),
        ),
      )
    );
  }
}
