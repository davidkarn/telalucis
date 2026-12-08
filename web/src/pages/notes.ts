// A signed-in reader's notes on the books of the library, the notes half of
// the research section (/research/notes[/<folder id>|/unfiled]: see
// core/research.ts; the conversations are pages/chats.ts). Signed out, they're
// sent to the login page. On the left, their folders: all the notes, those in
// no folder, and each folder, which can be made, renamed and deleted (its
// notes left in none). In the middle, the notes listed, the latest first: each
// the text quoted, a link to its page, and what they wrote of it, which can
// be changed, moved to another folder, or deleted. Notes are made on a book's
// page, by selecting its text (see components/note_selection.ts), or from a
// Kindle's clippings (components/kindle_import.ts): those not found in a book
// held show the book as the Kindle names it, and where they are on it. Above
// the notes, filters (components/notes_filter.ts: words searched for, a book's
// title and author, kept in the URL and kept from folder to folder; each
// note's title and author have an icon filtering by them), and checking notes
// to move or delete them together (components/notes_bulk_actions.ts).
import { createElement as __, useState } from 'react'
import { Link, Navigate, useLocation, useNavigate, useParams, useSearchParams } from 'react-router'
import { keepPreviousData, useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { match, P } from 'ts-pattern'
import { BookOpen, Folder, FolderPlus, Inbox, Library, ListFilter, PanelLeft, Pencil, Trash2 } from 'lucide-react'
import {
  ApiError, createNoteFolder, deleteNote, deleteNoteFolder, renameNoteFolder, updateNote,
  type Note, type NoteFolder,
} from '../api'
import { currentUserQuery, noteFoldersQuery, notesQuery } from '../queries'
import { loginPath } from '../core/auth'
import { openBooksPath } from '../core/open_books'
import { notesPath, UNFILED } from '../core/research'
import { hasNotesFilter, kindlePlace, noteBookOf, notesFilterFrom, pagePlace } from '../core/notes'
import { Header } from '../components/header'
import { KindleImport } from '../components/kindle_import'
import { NotesBulkActions } from '../components/notes_bulk_actions'
import { NotesFilterBar } from '../components/notes_filter'
import { LoadingSpinner } from '../components/loading_spinner'
import { ResearchTabs } from '../components/research_tabs'
import { formatDateTime, useDocumentTitle } from '../lib'
import './chats.scss'
import './notes.scss'

export default function NotesPage() {
  const current  = useQuery(currentUserQuery());
  const location = useLocation();
  useDocumentTitle('Tela Lucis - Notes');

  return (
    __('main', {className: 'chats'},
      __(Header, {}),
      match(current)
        .with({status: 'pending'}, () => __(LoadingSpinner, {}))
        .with({status: 'error'}, (c) => __('p', {className: 'error'}, "Couldn't reach the API: ", c.error.message))
        .with({data: {user: P.nonNullable}}, () => __(Notes, {}))
        .with({status: 'success'}, () => __(Navigate, {to: loginPath(location.pathname), replace: true}))
        .exhaustive()
    )
  );
}

// Everything about notes refetched, after a change to any of them
const useRefetchNotes = () => {
  const queryClient = useQueryClient();
  return () => queryClient.invalidateQueries({queryKey: ['notes']});
};

function Notes() {
  const folder                        = useParams()['folder'] ?? null;
  const navigate                      = useNavigate();
  const location                      = useLocation();
  const [searchParams]                = useSearchParams();
  const filter                        = notesFilterFrom(searchParams);
  const folders                       = useQuery(noteFoldersQuery());
  const notes                         = useQuery({...notesQuery(folder, filter), placeholderData: keepPreviousData});
  const refetch                       = useRefetchNotes();
  const [sidebarOpen, setSidebarOpen] = useState(false);
  const [checked, setChecked]         = useState<ReadonlySet<string>>(new Set());

  // only the notes shown can be checked: those checked, then hidden by a
  // filter or another folder, are left alone
  const shownIds   = notes.data?.items.map((n) => n.id) ?? [];
  const checkedIds = shownIds.filter((id) => checked.has(id));
  const toggle     = (id: string) => setChecked(checked.has(id)
    ? new Set([...checked].filter((c) => c !== id))
    : new Set([...checked, id]));

  const shownFolder = folders.data?.items.find((f) => f.id === folder);
  const title       = match(folder)
    .with(null, () => 'All notes')
    .with(UNFILED, () => 'Not in a folder')
    .otherwise(() => shownFolder?.name ?? '');

  const makeFolder = useMutation({
    mutationFn: createNoteFolder,
    onSuccess:  async (made) => {
      await refetch();
      navigate(notesPath(made.id));
    },
    onError:    (e) => window.alert(e.message),
  });
  const removeFolder = useMutation({
    mutationFn: deleteNoteFolder,
    onSuccess:  async (_, id) => {
      if (id === folder) {
        navigate(notesPath(null));
      }
      await refetch();
    },
    onError:    (e) => window.alert(e.message),
  });
  const rename = useMutation({
    mutationFn: ({id, name}: {id: string, name: string}) => renameNoteFolder(id, name),
    onSuccess:  refetch,
    onError:    (e) => window.alert(e.message),
  });

  const askName = (asked: string, now: string): string | null => {
    const name = window.prompt(asked, now)?.trim() ?? '';
    return name.length === 0 ? null : name;
  };

  const folderLink = (to: string | null, label: string, icon: typeof Folder, count?: number) => (
    __(Link, {to: {pathname: notesPath(to), search: location.search}, title: label, onClick: () => setSidebarOpen(false)},
      __(icon, {size: 15, 'aria-hidden': true}),
      __('span', {className: 'notes-folder-name'}, label),
      count !== undefined && __('span', {className: 'notes-folder-count'}, count),
    )
  );

  return (
    __('div', {className: 'chats-layout notes-layout' + (sidebarOpen ? ' sidebar-open' : '')},
      __('aside', {className: 'chats-sidebar'},
        __(ResearchTabs, {shown: 'notes', onFollow: () => setSidebarOpen(false)}),
        __('button', {
          type:      'button',
          className: 'notes-new-folder',
          disabled:  makeFolder.isPending,
          onClick:   () => {
            const name = askName('Name the new folder', '');
            if (name !== null) {
              makeFolder.mutate(name);
            }
          },
        }, __(FolderPlus, {size: 16, 'aria-hidden': true}), 'New folder'),
        __(KindleImport, {
          folderId:     folder === null || folder === UNFILED ? null : folder,
          hasUnmatched: notes.data?.items.some((n) => n.kindle !== null && n.bookId === null) ?? false,
        }),
        __('ul', {className: 'notes-folders'},
          __('li', {className: folder === null ? 'current' : undefined}, folderLink(null, 'All notes', Library)),
          __('li', {className: folder === UNFILED ? 'current' : undefined}, folderLink(UNFILED, 'Not in a folder', Inbox)),
          folders.data?.items.map((f) => (
            __('li', {key: f.id, className: f.id === folder ? 'current' : undefined},
              folderLink(f.id, f.name, Folder, f.noteCount),
              __('button', {
                type: 'button', className: 'chats-icon-button', title: 'Rename', 'aria-label': `Rename ${f.name}`,
                onClick: () => {
                  const name = askName('Rename the folder', f.name);
                  if (name !== null && name !== f.name) {
                    rename.mutate({id: f.id, name});
                  }
                },
              }, __(Pencil, {size: 13})),
              __('button', {
                type: 'button', className: 'chats-icon-button', title: 'Delete', 'aria-label': `Delete ${f.name}`,
                onClick: () => {
                  if (window.confirm(`Delete the folder "${f.name}"? Its notes will be kept, in no folder.`)) {
                    removeFolder.mutate(f.id);
                  }
                },
              }, __(Trash2, {size: 13})),
            )
          )),
        ),
        folders.isError && __('p', {className: 'error'}, "Couldn't load your folders: ", folders.error.message),
      ),
      __('section', {className: 'chats-conversation notes-main'},
        __('div', {className: 'chats-conversation-header'},
          __('button', {
            type: 'button', className: 'chats-icon-button chats-sidebar-toggle', title: 'Folders',
            'aria-label': 'Folders', onClick: () => setSidebarOpen(!sidebarOpen),
          }, __(PanelLeft, {size: 18})),
          __('h1', {}, title),
        ),
        __(NotesFilterBar, {}),
        notes.data !== undefined && __(NotesBulkActions, {
          shownIds, checkedIds,
          onCheck: (ids: string[]) => setChecked(new Set(ids)),
          total:   notes.data.total,
          folders: folders.data?.items ?? [],
        }),
        match(notes)
          .with({status: 'pending'}, () => __(LoadingSpinner, {}))
          .with({status: 'error'}, (n) => __('p', {className: 'error chats-notice'},
            n.error instanceof ApiError && n.error.status === 404 ? 'There is no such folder.' : n.error.message))
          .otherwise((n) => __(NoteList, {
            notes:    n.data.items,
            folders:  folders.data?.items ?? [],
            filtered: hasNotesFilter(filter),
            checked,
            toggle,
          }))
      ),
    )
  );
}

type NoteListProps = {
  notes: Note[],
  folders: NoteFolder[],
  // whether the notes are filtered
  filtered: boolean,
  checked: ReadonlySet<string>,
  toggle: (noteId: string) => void,
};

function NoteList({notes, folders, filtered, checked, toggle}: NoteListProps) {
  if (notes.length === 0 && filtered) {
    return (
      __('div', {className: 'notes-list notes-empty'},
        __('h2', {}, 'No notes match'),
        __('p', {className: 'muted'}, 'No notes here have what you searched for. Clear the filters to see them all.'),
      )
    );
  }
  else if (notes.length === 0) {
    return (
      __('div', {className: 'notes-list notes-empty'},
        __('h2', {}, 'No notes here yet'),
        __('p', {className: 'muted'},
          'To make a note, select some text on a page of any book, then choose "Save note". '
          + 'The note keeps what you selected, a link to its page, and what you write of it.'
        ),
      )
    );
  }
  else {
    return __('ol', {className: 'notes-list'}, notes.map((n) => (
      __(NoteCard, {key: n.id, note: n, folders, checked: checked.has(n.id), toggle: () => toggle(n.id)})
    )));
  }
}

type NoteCardProps = {note: Note, folders: NoteFolder[], checked: boolean, toggle: () => void};

function NoteCard({note, folders, checked, toggle}: NoteCardProps) {
  const refetch               = useRefetchNotes();
  const [, setSearchParams]   = useSearchParams();
  const book                  = noteBookOf(note);
  const [editing, setEditing] = useState<string | null>(null);
  const page                  = note.bookId === null || note.pageNumber === null
    ? null
    : {bookId: note.bookId, pageNumber: note.pageNumber};
  const pagePath              = page === null ? null : openBooksPath([{bookId: page.bookId, pageId: page.pageNumber}]);
  const change                = useMutation({
    mutationFn: (c: {body?: string, folderId?: string | null}) => updateNote(note.id, c),
    onSuccess:  async () => {
      setEditing(null);
      await refetch();
    },
  });
  const remove                = useMutation({mutationFn: () => deleteNote(note.id), onSuccess: refetch});

  return (
    __('li', {className: 'note-card' + (checked ? ' checked' : '')},
      __('div', {className: 'note-source'},
        __('input', {
          type:         'checkbox',
          className:    'note-check',
          checked,
          'aria-label': 'Select this note',
          onChange:     toggle,
        }),
        match(pagePath)
          .with(P.string, (to) => __(Link, {className: 'note-book', to}, book.title.length > 0 ? book.title : note.bookId))
          .otherwise(() => __('cite', {className: 'note-book', title: 'Not found in the library'}, book.title)),
        book.title.length > 0 && __(FilterBy, {
          label: `Show only notes on ${book.title}`,
          onClick: () => setSearchParams((p) => filteredBy(p, 'title', book.title)),
        }),
        book.author.length > 0 && __('span', {className: 'muted'}, book.author),
        book.author.length > 0 && __(FilterBy, {
          label: `Show only notes on books by ${book.author}`,
          onClick: () => setSearchParams((p) => filteredBy(p, 'author', book.author)),
        }),
      ),
      __('blockquote', {className: 'note-quote'},
        note.quote.split(/\n\s*\n/).map((para, i) => __('p', {key: i}, para))
      ),
      editing === null
        ? note.body.length > 0 && __('div', {className: 'note-body'},
          note.body.split(/\n\s*\n/).map((para, i) => __('p', {key: i}, para))
        )
        : __('form', {
          className: 'note-edit',
          onSubmit:  (e: React.FormEvent) => {
            e.preventDefault();
            change.mutate({body: editing});
          },
        },
          __('textarea', {
            value: editing, rows: 4, autoFocus: true, 'aria-label': 'Your note',
            onChange: (e: React.ChangeEvent<HTMLTextAreaElement>) => setEditing(e.target.value),
          }),
          __('div', {className: 'note-edit-actions'},
            __('button', {type: 'submit', className: 'primary', disabled: change.isPending}, 'Save'),
            __('button', {type: 'button', onClick: () => setEditing(null)}, 'Cancel'),
          ),
        ),
      change.isError && __('p', {className: 'error'}, change.error.message),
      __('div', {className: 'note-actions'},
        pagePath !== null && page !== null
          ? __(Link, {to: pagePath}, __(BookOpen, {size: 14, 'aria-hidden': true}), pagePlace({...note, ...page}))
          : note.kindle !== null && __('span', {className: 'muted'}, kindlePlace(note.kindle)),
        __('span', {className: 'muted', title: note.kindle === null ? undefined : 'Added on the Kindle'},
          formatDateTime(note.createdAt)),
        __('span', {className: 'spacer'}),
        __('select', {
          value:        note.folderId ?? '',
          'aria-label': 'Folder',
          disabled:     change.isPending,
          onChange:     (e: React.ChangeEvent<HTMLSelectElement>) => change.mutate({folderId: e.target.value === '' ? null : e.target.value}),
        },
          __('option', {value: ''}, 'No folder'),
          folders.map((f) => __('option', {key: f.id, value: f.id}, f.name)),
        ),
        editing === null && __('button', {
          type: 'button', className: 'chats-icon-button', title: note.body.length > 0 ? 'Edit note' : 'Add a note',
          'aria-label': 'Edit note', onClick: () => setEditing(note.body),
        }, __(Pencil, {size: 14})),
        __('button', {
          type: 'button', className: 'chats-icon-button', title: 'Delete', 'aria-label': 'Delete note',
          disabled: remove.isPending,
          onClick: () => {
            if (window.confirm('Delete this note?')) {
              remove.mutate();
            }
          },
        }, __(Trash2, {size: 14})),
      ),
    )
  );
}

// The page's search params with a filter set to one value
const filteredBy = (params: URLSearchParams, key: 'title' | 'author', value: string): URLSearchParams => {
  const after = new URLSearchParams(params);
  after.set(key, value);
  return after;
};

function FilterBy({label, onClick}: {label: string, onClick: () => void}) {
  return (
    __('button', {type: 'button', className: 'chats-icon-button note-filter-by', title: label, 'aria-label': label, onClick},
      __(ListFilter, {size: 13, 'aria-hidden': true}),
    )
  );
}
