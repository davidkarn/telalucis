// The reader's note folders in the notes page's sidebar (see pages/notes.ts),
// as a tree: each under the folder it's in, indented, those with folders in
// them opened and closed (what's closed kept in the browser; the folder shown
// and those it's in always open). Each has a menu: a new folder in it,
// renaming it, changing its card code (what the card ids of the notes made
// in it from then on begin with), moving it (into another, or to the top),
// splitting it into a folder for each book of its notes (shown first: see
// SplitDialog), merging
// the folders in it back into it, and deleting it (what it held moved up
// into the folder it's in).
import { createElement as __, useEffect, useRef, useState } from 'react'
import { Link, useNavigate } from 'react-router'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import {
  ChevronDown, ChevronRight, Ellipsis, Folder, FolderInput, FolderOpen, FolderPlus, IdCard, Merge, Pencil, Split,
  Trash2, X,
} from 'lucide-react'
import {
  createNoteFolder, deleteNoteFolder, mergeSubfolders, splitFolderByBook, updateNoteFolder, type NoteFolder,
} from '../api'
import { splitPreviewQuery } from '../queries'
import { folderAndInside, folderPath, folderRows } from '../core/note_folders'
import { notesPath } from '../core/research'
import { formatCount } from '../lib'
import { folderOptions } from './folder_options'
import './note_folder_tree.scss'

// Where the folders closed are kept in the browser
const COLLAPSED_KEY = 'notes-folders-collapsed';

const storedCollapsed = (): Set<string> => {
  try {
    const raw = JSON.parse(localStorage.getItem(COLLAPSED_KEY) ?? '[]') as unknown;
    return new Set(Array.isArray(raw) ? raw.filter((id): id is string => typeof id === 'string') : []);
  }
  catch {
    return new Set();
  }
};

const storeCollapsed = (ids: ReadonlySet<string>): void => {
  try {
    localStorage.setItem(COLLAPSED_KEY, JSON.stringify([...ids]));
  }
  catch {
    // (kept for this visit only)
  }
};

// The value of the "Move to" choice for the top
const TOP = 'top';

type Dialog = { kind: 'move' | 'split', folder: NoteFolder } | null;

export function NoteFolderTree({folders, current, search, onFollow}: {
  folders: NoteFolder[],
  // the folder shown (its id; null for none)
  current: string | null,
  // the page's search (filters), kept from folder to folder
  search: string,
  onFollow: () => void,
}) {
  const queryClient                   = useQueryClient();
  const navigate                      = useNavigate();
  const [collapsed, setCollapsed]     = useState<ReadonlySet<string>>(storedCollapsed);
  const [menuFor, setMenuFor]         = useState<string | null>(null);
  const [dialog, setDialog]           = useState<Dialog>(null);
  const refetch                       = () => queryClient.invalidateQueries({queryKey: ['notes']});
  const failed                        = (e: Error) => window.alert(e.message);

  // the folder shown, and those it's in, always open
  const shownPath = current === null ? [] : folderPath(folders, current).map((f) => f.id);
  const closed    = new Set([...collapsed].filter((id) => !shownPath.slice(0, -1).includes(id)));
  const rows      = folderRows(folders, closed);

  const toggle = (id: string) => {
    const next = new Set(collapsed);
    if (closed.has(id)) {
      next.delete(id);
    }
    else {
      next.add(id);
    }
    setCollapsed(next);
    storeCollapsed(next);
  };

  const make   = useMutation({
    mutationFn: ({name, parentId}: {name: string, parentId: string}) => createNoteFolder(name, parentId),
    onSuccess:  async (made) => {
      await refetch();
      navigate(notesPath(made.id));
    },
    onError:    failed,
  });
  const rename = useMutation({
    mutationFn: ({id, name}: {id: string, name: string}) => updateNoteFolder(id, {name}),
    onSuccess:  refetch,
    onError:    failed,
  });
  const recode = useMutation({
    mutationFn: ({id, cardCode}: {id: string, cardCode: string}) => updateNoteFolder(id, {cardCode}),
    onSuccess:  refetch,
    onError:    failed,
  });
  const remove = useMutation({
    mutationFn: (folder: NoteFolder) => deleteNoteFolder(folder.id),
    onSuccess:  async (_, folder) => {
      if (shownPath.includes(folder.id)) {
        navigate(notesPath(folder.parentId));
      }
      await refetch();
    },
    onError:    failed,
  });
  const merge  = useMutation({
    mutationFn: (folder: NoteFolder) => mergeSubfolders(folder.id),
    onSuccess:  refetch,
    onError:    failed,
  });

  const askName = (asked: string, now: string): string | null => {
    const name = window.prompt(asked, now)?.trim() ?? '';
    return name.length === 0 ? null : name;
  };

  const actions = (folder: NoteFolder, hasChildren: boolean) => {
    const parent = folder.parentId === null ? undefined : folders.find((f) => f.id === folder.parentId);
    return [
      {label: 'New folder in it', icon: FolderPlus, run: () => {
        const name = askName(`Name the new folder in "${folder.name}"`, '');
        if (name !== null) {
          make.mutate({name, parentId: folder.id});
        }
      }},
      {label: 'Rename', icon: Pencil, run: () => {
        const name = askName('Rename the folder', folder.name);
        if (name !== null && name !== folder.name) {
          rename.mutate({id: folder.id, name});
        }
      }},
      {label: `Card code (${folder.cardCode})…`, icon: IdCard, run: () => {
        const code = askName(
          `The card code of "${folder.name}": the card ids of the notes made in it from now on begin with it `
          + '(those made already keep theirs). Letters and digits, at most 8.',
          folder.cardCode,
        )?.toUpperCase() ?? null;
        if (code !== null && code !== folder.cardCode) {
          recode.mutate({id: folder.id, cardCode: code});
        }
      }},
      {label: 'Move to…', icon: FolderInput, run: () => setDialog({kind: 'move', folder})},
      {label: 'Split by book…', icon: Split, run: () => setDialog({kind: 'split', folder})},
      ...(hasChildren ? [{label: 'Merge its folders into it', icon: Merge, run: () => {
        if (window.confirm(`Move every note in the folders in "${folder.name}" into it, and delete those folders?`)) {
          merge.mutate(folder);
        }
      }}] : []),
      {label: 'Delete', icon: Trash2, run: () => {
        const where = parent === undefined ? 'into Root' : `into "${parent.name}"`;
        if (window.confirm(`Delete the folder "${folder.name}"? What it holds will be moved ${where}.`)) {
          remove.mutate(folder);
        }
      }},
    ];
  };

  return (
    __('div', {className: 'note-folder-tree'},
      __('ul', {},
        rows.map(({folder, depth, hasChildren}) => (
          __('li', {
            key:       folder.id,
            className: 'note-folder' + (folder.id === current ? ' current' : ''),
            style:     {'--depth': depth} as React.CSSProperties,
          },
            hasChildren
              ? __('button', {
                type:           'button',
                className:      'note-folder-toggle',
                'aria-expanded': !closed.has(folder.id),
                'aria-label':   `${closed.has(folder.id) ? 'Open' : 'Close'} ${folder.name}`,
                onClick:        () => toggle(folder.id),
              }, closed.has(folder.id) ? __(ChevronRight, {size: 13}) : __(ChevronDown, {size: 13}))
              : __('span', {className: 'note-folder-toggle'}),
            __(Link, {to: {pathname: notesPath(folder.id), search}, title: folder.name, onClick: onFollow},
              __(hasChildren && !closed.has(folder.id) ? FolderOpen : Folder, {size: 15, 'aria-hidden': true}),
              __('span', {className: 'notes-folder-name'}, folder.name),
              __('span', {
                className: 'notes-folder-count',
                title:     hasChildren ? `${folder.noteCount} here, ${folder.totalCount} with its folders` : undefined,
              }, hasChildren ? folder.totalCount : folder.noteCount),
            ),
            __(FolderMenu, {
              folder,
              open:    menuFor === folder.id,
              setOpen: (open: boolean) => setMenuFor(open ? folder.id : null),
              actions: actions(folder, hasChildren),
            }),
          )
        )),
      ),
      dialog?.kind === 'move' && __(MoveDialog, {folder: dialog.folder, folders, onClose: () => setDialog(null)}),
      dialog?.kind === 'split' && __(SplitDialog, {folder: dialog.folder, onClose: () => setDialog(null)}),
    )
  );
}

type FolderAction = { label: string, icon: typeof Folder, run: () => void };

// A folder's menu: its button, and its actions below it while open (closed
// by a press anywhere else, or Escape)
function FolderMenu({folder, open, setOpen, actions}: {
  folder: NoteFolder, open: boolean, setOpen: (open: boolean) => void, actions: FolderAction[],
}) {
  const box = useRef<HTMLDivElement>(null);

  useEffect(() => {
    if (!open) {
      return;
    }
    const away = (e: PointerEvent) => {
      if (box.current !== null && !box.current.contains(e.target as Node)) {
        setOpen(false);
      }
    };
    const key  = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        setOpen(false);
      }
    };
    document.addEventListener('pointerdown', away);
    document.addEventListener('keydown', key);
    return () => {
      document.removeEventListener('pointerdown', away);
      document.removeEventListener('keydown', key);
    };
  }, [open, setOpen]);

  return (
    __('div', {className: 'note-folder-menu', ref: box},
      __('button', {
        type:            'button',
        className:       'chats-icon-button',
        title:           'More',
        'aria-label':    `More for ${folder.name}`,
        'aria-haspopup': 'menu',
        'aria-expanded': open,
        onClick:         () => setOpen(!open),
      }, __(Ellipsis, {size: 14})),
      open && __('ul', {role: 'menu'},
        actions.map((a) => __('li', {key: a.label, role: 'none'},
          __('button', {
            type:    'button',
            role:    'menuitem',
            onClick: () => {
              setOpen(false);
              a.run();
            },
          }, __(a.icon, {size: 14, 'aria-hidden': true}), a.label),
        )),
      ),
    )
  );
}

// A dialog over the page, closed by its button, a press outside it, or Escape
function FolderDialog({title, onClose, children}: {title: string, onClose: () => void, children?: React.ReactNode}) {
  useEffect(() => {
    const key = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        onClose();
      }
    };
    document.addEventListener('keydown', key);
    return () => document.removeEventListener('keydown', key);
  }, [onClose]);

  return (
    __('div', {
      className:     'folder-dialog-backdrop',
      onPointerDown: (e: React.PointerEvent) => {
        if (e.target === e.currentTarget) {
          onClose();
        }
      },
    },
      __('div', {className: 'folder-dialog', role: 'dialog', 'aria-modal': true, 'aria-label': title},
        __('div', {className: 'folder-dialog-header'},
          __('h2', {}, title),
          __('button', {type: 'button', className: 'chats-icon-button', 'aria-label': 'Close', onClick: onClose},
            __(X, {size: 16})),
        ),
        children,
      )
    )
  );
}

// Moving a folder (with what it holds) into another, or to the top
function MoveDialog({folder, folders, onClose}: {folder: NoteFolder, folders: NoteFolder[], onClose: () => void}) {
  const queryClient     = useQueryClient();
  const [into, setInto] = useState(folder.parentId ?? TOP);
  const move            = useMutation({
    mutationFn: () => updateNoteFolder(folder.id, {parentId: into === TOP ? null : into}),
    onSuccess:  async () => {
      await queryClient.invalidateQueries({queryKey: ['notes']});
      onClose();
    },
  });

  return (
    __(FolderDialog, {title: `Move "${folder.name}"`, onClose},
      __('label', {className: 'folder-dialog-field'},
        __('span', {}, 'Into'),
        __('select', {value: into, onChange: (e: React.ChangeEvent<HTMLSelectElement>) => setInto(e.target.value)},
          __('option', {value: TOP}, 'Root'),
          folderOptions(folders, folderAndInside(folders, folder.id)),
        ),
      ),
      move.isError && __('p', {className: 'error'}, move.error.message),
      __('div', {className: 'folder-dialog-actions'},
        __('button', {type: 'button', onClick: onClose}, 'Cancel'),
        __('button', {
          type:      'button',
          className: 'primary',
          disabled:  move.isPending || into === (folder.parentId ?? TOP),
          onClick:   () => move.mutate(),
        }, move.isPending ? 'Moving…' : 'Move'),
      ),
    )
  );
}

// Splitting a folder by book: what it would do shown first (the folders its
// notes would go into, those already there marked, and how many stay), with
// the least notes of a book that make a folder
function SplitDialog({folder, onClose}: {folder: NoteFolder, onClose: () => void}) {
  const queryClient   = useQueryClient();
  const [min, setMin] = useState(1);
  const preview       = useQuery(splitPreviewQuery(folder.id, min));
  const split         = useMutation({
    mutationFn: () => splitFolderByBook(folder.id, min),
    onSuccess:  async () => {
      await queryClient.invalidateQueries({queryKey: ['notes']});
      onClose();
    },
  });
  const plan          = preview.data;
  const made          = plan?.folders.filter((f) => !f.existing).length ?? 0;

  return (
    __(FolderDialog, {title: `Split "${folder.name}" by book`, onClose},
      __('p', {className: 'muted'},
        'Each book of the notes in this folder gets a folder in it, named for the book, and its notes are '
        + 'moved there. Notes on no book stay where they are.'),
      __('label', {className: 'folder-dialog-field folder-dialog-min'},
        __('span', {}, 'Only books with at least'),
        __('input', {
          type:     'number',
          min:      1,
          max:      1000,
          value:    min,
          onChange: (e: React.ChangeEvent<HTMLInputElement>) => setMin(Math.max(1, Math.floor(Number(e.target.value) || 1))),
        }),
        __('span', {}, min === 1 ? 'note' : 'notes'),
      ),
      preview.isError && __('p', {className: 'error'}, preview.error.message),
      plan !== undefined && __('div', {className: 'folder-split-plan'},
        __('p', {},
          plan.moved === 0
            ? 'No notes would move.'
            : `${formatCount(plan.moved)} ${plan.moved === 1 ? 'note' : 'notes'} into ${plan.folders.length} `
              + `${plan.folders.length === 1 ? 'folder' : 'folders'} (${made} new)`
              + (plan.left > 0 ? `; ${formatCount(plan.left)} stay${plan.left === 1 ? 's' : ''}.` : '.'),
        ),
        plan.folders.length > 0 && __('ul', {},
          plan.folders.map((f) => __('li', {key: f.name},
            __(Folder, {size: 13, 'aria-hidden': true}),
            __('span', {className: 'folder-split-name'}, f.name),
            f.existing && __('span', {className: 'folder-split-existing'}, 'already there'),
            __('span', {className: 'notes-folder-count'}, f.noteCount),
          )),
        ),
      ),
      split.isError && __('p', {className: 'error'}, split.error.message),
      __('div', {className: 'folder-dialog-actions'},
        __('button', {type: 'button', onClick: onClose}, 'Cancel'),
        __('button', {
          type:      'button',
          className: 'primary',
          disabled:  split.isPending || plan === undefined || plan.moved === 0,
          onClick:   () => split.mutate(),
        }, split.isPending ? 'Splitting…' : 'Split'),
      ),
    )
  );
}
