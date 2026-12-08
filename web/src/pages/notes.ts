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
// held show the book as the Kindle names it, and where they are on it.
import { createElement as __, useState } from 'react'
import { Link, Navigate, useLocation, useNavigate, useParams } from 'react-router'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { match, P } from 'ts-pattern'
import { BookOpen, Folder, FolderPlus, Inbox, Library, PanelLeft, Pencil, Trash2 } from 'lucide-react'
import {
  ApiError, createNoteFolder, deleteNote, deleteNoteFolder, renameNoteFolder, updateNote,
  type Note, type NoteFolder,
} from '../api'
import { currentUserQuery, noteFoldersQuery, notesQuery } from '../queries'
import { loginPath } from '../core/auth'
import { openBooksPath } from '../core/open_books'
import { notesPath, UNFILED } from '../core/research'
import { kindlePlace, pagePlace } from '../core/notes'
import { Header } from '../components/header'
import { KindleImport } from '../components/kindle_import'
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
  const folders                       = useQuery(noteFoldersQuery());
  const notes                         = useQuery(notesQuery(folder));
  const refetch                       = useRefetchNotes();
  const [sidebarOpen, setSidebarOpen] = useState(false);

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
    __(Link, {to: notesPath(to), title: label, onClick: () => setSidebarOpen(false)},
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
        match(notes)
          .with({status: 'pending'}, () => __(LoadingSpinner, {}))
          .with({status: 'error'}, (n) => __('p', {className: 'error chats-notice'},
            n.error instanceof ApiError && n.error.status === 404 ? 'There is no such folder.' : n.error.message))
          .otherwise((n) => __(NoteList, {notes: n.data.items, folders: folders.data?.items ?? []}))
      ),
    )
  );
}

function NoteList({notes, folders}: {notes: Note[], folders: NoteFolder[]}) {
  if (notes.length === 0) {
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
    return __('ol', {className: 'notes-list'}, notes.map((n) => __(NoteCard, {key: n.id, note: n, folders})));
  }
}

function NoteCard({note, folders}: {note: Note, folders: NoteFolder[]}) {
  const refetch               = useRefetchNotes();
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
    __('li', {className: 'note-card'},
      match({pagePath, kindle: note.kindle})
        .with({pagePath: P.string}, ({pagePath: to}) => __('div', {className: 'note-source'},
          __(Link, {className: 'note-book', to}, note.bookTitle.length > 0 ? note.bookTitle : note.bookId),
          note.bookAuthor.length > 0 && __('span', {className: 'muted'}, note.bookAuthor),
        ))
        .with({kindle: P.nonNullable}, ({kindle}) => __('div', {className: 'note-source', title: 'Not found in the library'},
          __('cite', {className: 'note-book'}, kindle.title),
          kindle.author.length > 0 && __('span', {className: 'muted'}, kindle.author),
        ))
        .otherwise(() => null),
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
