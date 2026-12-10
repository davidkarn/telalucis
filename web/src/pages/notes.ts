// A signed-in reader's notes on the books of the library, the notes half of
// the research section (/research/notes[/<folder id>|/unfiled]: see
// core/research.ts; the conversations are pages/chats.ts). Signed out, they're
// sent to the login page. On the left, their folders: all the notes, those in
// no folder, and their folders as a tree (components/note_folder_tree.ts:
// folders in folders, made, renamed, moved, split by book, merged and
// deleted, what a folder deleted held moved up). In the middle, under the
// folder's path, the notes listed, the latest first: each
// the text quoted, a link to its page, and what they wrote of it, which can
// be changed, moved to another folder, or deleted. Notes are made on a book's
// page, by selecting its text (see components/note_selection.ts), or from a
// Kindle's clippings (components/kindle_import.ts): those not found in a book
// held show the book as the Kindle names it, and where they are on it. Above
// the notes, filters (components/notes_filter.ts: words searched for, a book's
// title and author, kept in the URL and kept from folder to folder; each
// note's title and author have an icon filtering by them), and checking notes
// to move or delete them together (components/notes_bulk_actions.ts). A note
// has a title (those from Evernote; components/evernote_import.ts), its text
// formatted (shown cleaned: components/rich_text.ts; edited in
// components/rich_text_editor.ts) and tags (components/note_tags.ts; the
// sidebar lists them, each showing only its notes).
import { createElement as __, lazy, Suspense, useState } from 'react'
import { Link, Navigate, useLocation, useNavigate, useParams, useSearchParams } from 'react-router'
import { keepPreviousData, useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { match, P } from 'ts-pattern'
import { BookOpen, ChevronRight, Folder, FolderPlus, Inbox, Library, ListFilter, PanelLeft, Pencil, Trash2 } from 'lucide-react'
import {
  ApiError, createNoteFolder, deleteNote, updateNote, type Note, type NoteChange, type NoteFolder,
} from '../api'
import { currentUserQuery, noteFoldersQuery, notesQuery } from '../queries'
import { loginPath } from '../core/auth'
import { openBooksPath } from '../core/open_books'
import { notesPath, UNFILED } from '../core/research'
import { hasNotesFilter, kindlePlace, noteBookOf, notesFilterFrom, pagePlace } from '../core/notes'
import { Header } from '../components/header'
import { KindleImport } from '../components/kindle_import'
import { EvernoteImport } from '../components/evernote_import'
import { NoteTags, TagList } from '../components/note_tags'
import { RichText } from '../components/rich_text'
import { NotesBulkActions } from '../components/notes_bulk_actions'
import { NotesFilterBar } from '../components/notes_filter'
import { NoteFolderTree } from '../components/note_folder_tree'
import { folderOptions } from '../components/folder_options'
import { folderPath } from '../core/note_folders'
import { LoadingSpinner } from '../components/loading_spinner'
import { ResearchTabs } from '../components/research_tabs'
import { formatDateTime, useDocumentTitle } from '../lib'
import './chats.scss'
import './notes.scss'

// The note editor, loaded when a note is first edited
const RichTextEditor = lazy(() => import('../components/rich_text_editor'));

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
  // a folder's notes with those of the folders in it (?nested=1)
  const nested                        = folder !== null && folder !== UNFILED && searchParams.get('nested') === '1';
  const notes                         = useQuery({...notesQuery(folder, filter, nested), placeholderData: keepPreviousData});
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

  const allFolders  = folders.data?.items ?? [];
  const shownFolder = allFolders.find((f) => f.id === folder);
  // the folder shown, under those it's in
  const path        = folder === null || folder === UNFILED ? [] : folderPath(allFolders, folder);
  const title       = match(folder)
    .with(null, () => 'All notes')
    .with(UNFILED, () => 'Root')
    .otherwise(() => shownFolder?.name ?? '');
  const hasInside   = shownFolder !== undefined && allFolders.some((f) => f.parentId === shownFolder.id);

  const makeFolder = useMutation({
    mutationFn: (name: string) => createNoteFolder(name),
    onSuccess:  async (made) => {
      await refetch();
      navigate(notesPath(made.id));
    },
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
        __(EvernoteImport, {folderId: folder === null || folder === UNFILED ? null : folder}),
        __('div', {className: 'notes-folders-scroll'},
          __('ul', {className: 'notes-folders'},
            __('li', {className: folder === null ? 'current' : undefined}, folderLink(null, 'All notes', Library)),
            __('li', {className: folder === UNFILED ? 'current' : undefined}, folderLink(UNFILED, 'Root', Inbox)),
          ),
          __(NoteFolderTree, {
            folders:  allFolders,
            current:  folder === null || folder === UNFILED ? null : folder,
            search:   location.search,
            onFollow: () => setSidebarOpen(false),
          }),
        ),
        folders.isError && __('p', {className: 'error'}, "Couldn't load your folders: ", folders.error.message),
        __(TagList, {onFollow: () => setSidebarOpen(false)}),
      ),
      __('section', {className: 'chats-conversation notes-main'},
        __('div', {className: 'chats-conversation-header'},
          __('button', {
            type: 'button', className: 'chats-icon-button chats-sidebar-toggle', title: 'Folders',
            'aria-label': 'Folders', onClick: () => setSidebarOpen(!sidebarOpen),
          }, __(PanelLeft, {size: 18})),
          path.length > 1
            ? __('h1', {className: 'notes-folder-path'},
              path.slice(0, -1).map((f) => __('span', {key: f.id},
                __(Link, {to: {pathname: notesPath(f.id), search: location.search}}, f.name),
                __(ChevronRight, {size: 14, 'aria-hidden': true}),
              )),
              __('span', {}, title),
            )
            : __('h1', {}, title),
        ),
        __(NotesFilterBar, {nestable: hasInside}),
        notes.data !== undefined && __(NotesBulkActions, {
          notes:   notes.data.items,
          shownIds, checkedIds,
          onCheck: (ids: string[]) => setChecked(new Set(ids)),
          total:   notes.data.total,
          folders: allFolders,
        }),
        match(notes)
          .with({status: 'pending'}, () => __(LoadingSpinner, {}))
          .with({status: 'error'}, (n) => __('p', {className: 'error chats-notice'},
            n.error instanceof ApiError && n.error.status === 404 ? 'There is no such folder.' : n.error.message))
          .otherwise((n) => __(NoteList, {
            notes:    n.data.items,
            folders:  allFolders,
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
  const [editing, setEditing] = useState<{title: string, html: string} | null>(null);
  const page                  = note.bookId === null || note.pageNumber === null
    ? null
    : {bookId: note.bookId, pageNumber: note.pageNumber};
  const pagePath              = page === null ? null : openBooksPath([{bookId: page.bookId, pageId: page.pageNumber}]);
  const change                = useMutation({
    mutationFn: (c: NoteChange) => updateNote(note.id, c),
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
        match({pagePath, title: book.title})
          .with({pagePath: P.string}, ({pagePath: to}) => (
            __(Link, {className: 'note-book', to}, book.title.length > 0 ? book.title : note.bookId)
          ))
          .with({title: ''}, () => editing === null && note.title.length > 0 && __('h3', {className: 'note-title'}, note.title))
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
      editing === null && book.title.length > 0 && note.title.length > 0 && __('h3', {className: 'note-title'}, note.title),
      note.quote.length > 0 && __('blockquote', {className: 'note-quote'},
        note.quote.split(/\n\s*\n/).map((para, i) => __('p', {key: i}, para))
      ),
      editing === null
        ? note.bodyHtml.length > 0 && __(RichText, {html: note.bodyHtml, className: 'note-body'})
        : __('form', {
          className: 'note-edit',
          onSubmit:  (e: React.FormEvent) => {
            e.preventDefault();
            change.mutate({title: editing.title, bodyHtml: editing.html});
          },
        },
          __('input', {
            className:    'note-title-input',
            value:        editing.title,
            placeholder:  'Title',
            maxLength:    300,
            'aria-label': 'Title',
            onChange:     (e: React.ChangeEvent<HTMLInputElement>) => setEditing({...editing, title: e.target.value}),
          }),
          __(Suspense, {fallback: __(LoadingSpinner, {})},
            __(RichTextEditor, {html: editing.html, onChange: (html: string) => setEditing((e) => e === null ? e : {...e, html})}),
          ),
          __('div', {className: 'note-edit-actions'},
            __('button', {type: 'submit', className: 'primary', disabled: change.isPending}, 'Save'),
            __('button', {type: 'button', onClick: () => setEditing(null)}, 'Cancel'),
          ),
        ),
      change.isError && __('p', {className: 'error'}, change.error.message),
      __(NoteTags, {noteId: note.id, tags: note.tags}),
      __('div', {className: 'note-actions'},
        pagePath !== null && page !== null
          ? __(Link, {to: pagePath}, __(BookOpen, {size: 14, 'aria-hidden': true}), pagePlace({...note, ...page}))
          : note.kindle !== null && __('span', {className: 'muted'}, kindlePlace(note.kindle)),
        __('span', {className: 'muted', title: note.kindle === null ? undefined : 'Added on the Kindle'},
          formatDateTime(note.createdAt)),
        __('span', {
          className: `note-card-id note-card-${note.printed}`,
          title:     note.printed === 'never' ? 'Its card id: not printed yet'
            : note.printed === 'printed' ? 'Its card id: printed' : 'Its card id: changed since it was printed',
        }, note.cardId),
        __('span', {className: 'spacer'}),
        __('select', {
          value:        note.folderId ?? '',
          'aria-label': 'Folder',
          disabled:     change.isPending,
          onChange:     (e: React.ChangeEvent<HTMLSelectElement>) => change.mutate({folderId: e.target.value === '' ? null : e.target.value}),
        },
          __('option', {value: ''}, 'No folder'),
          folderOptions(folders),
        ),
        editing === null && __('button', {
          type: 'button', className: 'chats-icon-button', title: note.body.length > 0 ? 'Edit note' : 'Add a note',
          'aria-label': 'Edit note', onClick: () => setEditing({title: note.title, html: note.bodyHtml}),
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
