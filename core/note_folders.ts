// Readers' note folders in folders (see migrations/0055_note_subfolders.ts
// and model/notes.ts): the tree they make, checks on moving one (never into
// itself or one in it, never deeper than MAX_FOLDER_DEPTH, never beside one
// of the same name, case aside), names made unique where folders are moved
// up, and a folder's notes split into a folder for each of their books.
// Pure functions.
import { MAX_FOLDER_NAME_LENGTH } from './notes.ts';

export type FolderRef = { id: string, name: string, parentId: string | null };

// How deep folders go: a folder at the top is 1 deep
export const MAX_FOLDER_DEPTH = 5;

type Checked<T> = T | { error: string };

const byId = (folders: FolderRef[]) => new Map(folders.map((f) => [f.id, f]));

// The folders a folder is in, the nearest first
export const ancestorIds = (folders: FolderRef[], id: string): string[] => {
  const all  = byId(folders);
  const seen = new Set<string>();
  let at     = all.get(id)?.parentId ?? null;

  // (a loop, which can't be kept, ends it all the same)
  while (at !== null && !seen.has(at)) {
    seen.add(at);
    at = all.get(at)?.parentId ?? null;
  }
  return [...seen];
};

// The folders in a folder, however deep
export const descendantIds = (folders: FolderRef[], id: string): string[] => {
  const children = (parent: string): string[] => folders
    .filter((f) => f.parentId === parent)
    .flatMap((f) => [f.id, ...children(f.id)]);
  return children(id);
};

// How many folders deep a folder and those in it go (1: none in it)
const heightOf = (folders: FolderRef[], id: string): number => (
  1 + Math.max(0, ...folders.filter((f) => f.parentId === id).map((f) => heightOf(folders, f.id)))
);

// Whether a name is another folder's in the same folder (case aside)
export const nameTaken = (
  folders: FolderRef[], parentId: string | null, name: string, exceptId: string | null = null,
): boolean => folders.some((f) => (
  f.parentId === parentId && f.id !== exceptId && f.name.toLowerCase() === name.toLowerCase()
));

// Why a folder (id; null for one being made) can't be put in parentId with
// this name; null when it can
export const placeRefusal = (
  folders: FolderRef[], id: string | null, parentId: string | null, name: string,
): string | null => {
  const parent = parentId === null ? undefined : byId(folders).get(parentId);
  const depth  = parentId === null ? 1 : ancestorIds(folders, parentId).length + 2;
  const height = id === null ? 1 : heightOf(folders, id);

  if (parentId !== null && parent === undefined) {
    return 'No such folder';
  }
  else if (id !== null && (parentId === id || (parentId !== null && ancestorIds(folders, parentId).includes(id)))) {
    return 'A folder can\'t go in itself, or in a folder in it';
  }
  else if (depth + height - 1 > MAX_FOLDER_DEPTH) {
    return `Folders can go at most ${ MAX_FOLDER_DEPTH } deep`;
  }
  else if (nameTaken(folders, parentId, name, id)) {
    return `There's already a folder "${ name }" there`;
  }
  else {
    return null;
  }
};

// A name not among those taken (lowercased): as it is, else with " (2)",
// " (3)", ... (kept short enough)
export const uniqueName = (name: string, taken: Set<string>): string => {
  const fits = (suffix: string) => `${ name.slice(0, MAX_FOLDER_NAME_LENGTH - suffix.length).trim() }${ suffix }`;
  let n      = 1;

  while (taken.has(fits(n === 1 ? '' : ` (${ n })`).toLowerCase())) {
    n++;
  }
  return fits(n === 1 ? '' : ` (${ n })`);
};

// A folder deleted: the folders in it moved up into its own, renamed where
// one there has the same name; their new names, by id
export const renamesMovingUp = (folders: FolderRef[], id: string): Map<string, string> => {
  const deleted  = byId(folders).get(id);
  const parentId = deleted?.parentId ?? null;
  const taken    = new Set(folders.filter((f) => f.parentId === parentId && f.id !== id).map((f) => f.name.toLowerCase()));
  const renames  = new Map<string, string>();

  folders.filter((f) => f.parentId === id).forEach((child) => {
    const name = uniqueName(child.name, taken);
    taken.add(name.toLowerCase());
    if (name !== child.name) {
      renames.set(child.id, name);
    }
  });
  return renames;
};

const idOf = (raw: unknown): string | undefined => (
  (typeof raw === 'string' && /^\d{1,18}$/.test(raw)) || (typeof raw === 'number' && Number.isSafeInteger(raw) && raw > 0)
    ? String(raw)
    : undefined
);

const nameOf = (raw: unknown): Checked<string> => {
  const name = typeof raw === 'string' ? raw.replace(/\s+/g, ' ').trim() : '';

  if (name.length === 0) {
    return { error: 'Name the folder first' };
  }
  else if (name.length > MAX_FOLDER_NAME_LENGTH) {
    return { error: `A folder's name can be at most ${ MAX_FOLDER_NAME_LENGTH } characters` };
  }
  else {
    return name;
  }
};

const parentOf = (raw: unknown): Checked<string | null> => {
  const id = idOf(raw);
  return raw === null || raw === undefined ? null : id ?? { error: 'No such folder' };
};

// A folder to make, as sent: its name, and the folder it goes in (null or
// left out: at the top)
export const newFolderOf = (raw: unknown): Checked<{ name: string, parentId: string | null }> => {
  const b      = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const name   = nameOf(b['name']);
  const parent = parentOf(b['parentId']);

  if (typeof name === 'object') {
    return name;
  }
  else if (parent !== null && typeof parent === 'object') {
    return parent;
  }
  else {
    return { name, parentId: parent };
  }
};

export type FolderChange = { name?: string, parentId?: string | null, cardCode?: string };

// The longest a folder's card code is
export const MAX_CARD_CODE_LENGTH = 8;

// A folder's card code, as sent: letters and digits, in capitals, at most
// MAX_CARD_CODE_LENGTH; not ROOT, the code of the notes in no folder
export const cardCodeOf = (raw: unknown): Checked<{ cardCode: string }> => {
  const code = typeof raw === 'string' ? raw.trim().toUpperCase() : '';

  if (!/^[\p{Lu}\p{N}]+$/u.test(code)) {
    return { error: 'A card code is letters and digits only' };
  }
  else if (code.length > MAX_CARD_CODE_LENGTH) {
    return { error: `A card code can be at most ${ MAX_CARD_CODE_LENGTH } characters` };
  }
  else if (code === 'ROOT') {
    return { error: 'ROOT is the code of the notes in no folder' };
  }
  else {
    return { cardCode: code };
  }
};

// A change to a folder, as sent: its name, the folder it's moved into (null:
// to the top), its card code, or any of them
export const folderChangeOf = (raw: unknown): Checked<FolderChange> => {
  const b      = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const name   = 'name' in b ? nameOf(b['name']) : undefined;
  const parent = 'parentId' in b ? parentOf(b['parentId']) : undefined;
  const code   = 'cardCode' in b ? cardCodeOf(b['cardCode']) : undefined;

  if (name === undefined && parent === undefined && code === undefined) {
    return { error: 'Nothing to change' };
  }
  else if (code !== undefined && 'error' in code) {
    return code;
  }
  else if (name !== undefined && typeof name === 'object') {
    return name;
  }
  else if (parent !== undefined && parent !== null && typeof parent === 'object') {
    return parent;
  }
  else {
    return {
      ...(name === undefined ? {} : { name }),
      ...(parent === undefined ? {} : { parentId: parent }),
      ...(code === undefined ? {} : { cardCode: code.cardCode }),
    };
  }
};

// A note to split by its book: its book's title and author ('' for a note on
// no book; a Kindle clipping's not found in a book held: the Kindle's)
export type NoteOfBook = { noteId: string, title: string, author: string };

export type SplitFolder = {
  name: string,
  // the folder of that name already in the one split (null: one to make)
  folderId: string | null,
  noteIds: string[],
};

// What splitting a folder by book does: the folders its notes go into, and
// the notes left where they are (on no book, or of a book with fewer than
// minNotes of them)
export type SplitPlan = { folders: SplitFolder[], left: string[] };

// The longest a book's title is made a folder's name
const titleName = (title: string, author: string | null): string => {
  const suffix = author === null || author.length === 0 ? '' : ` (${ author })`;
  const room   = Math.max(MAX_FOLDER_NAME_LENGTH - suffix.length, 20);
  const short  = title.replace(/\s+/g, ' ').trim();
  return `${ short.length > room ? `${ short.slice(0, room - 1).trimEnd() }…` : short }${ suffix }`
    .slice(0, MAX_FOLDER_NAME_LENGTH);
};

// A folder's notes split into a folder for each of their books, in it: named
// for the book's title (with its author, where two books' titles are the
// same), those of that name already there used again
export const splitPlan = (notes: NoteOfBook[], children: FolderRef[], minNotes: number): SplitPlan => {
  const books = new Map<string, { title: string, author: string, noteIds: string[] }>();

  notes.forEach((n) => {
    const key  = `${ n.title.trim().toLowerCase() }\u001F${ n.author.trim().toLowerCase() }`;
    const book = books.get(key) ?? { title: n.title, author: n.author, noteIds: [] };
    if (n.title.trim().length > 0) {
      book.noteIds.push(n.noteId);
      books.set(key, book);
    }
  });

  const kept   = [...books.values()].filter((b) => b.noteIds.length >= Math.max(minNotes, 1));
  const titles = new Map<string, number>();
  kept.forEach((b) => titles.set(titleName(b.title, null).toLowerCase(), (titles.get(titleName(b.title, null).toLowerCase()) ?? 0) + 1));

  const grouped = new Map<string, SplitFolder>();
  kept.forEach((b) => {
    const plain = titleName(b.title, null);
    const name  = (titles.get(plain.toLowerCase()) ?? 0) > 1 ? titleName(b.title, b.author) : plain;
    const there = grouped.get(name.toLowerCase());

    if (there === undefined) {
      const existing = children.find((f) => f.name.toLowerCase() === name.toLowerCase());
      grouped.set(name.toLowerCase(), { name: existing?.name ?? name, folderId: existing?.id ?? null, noteIds: [...b.noteIds] });
    }
    else {
      there.noteIds.push(...b.noteIds);
    }
  });

  const placed = new Set([...grouped.values()].flatMap((f) => f.noteIds));
  return {
    folders: [...grouped.values()].sort((a, b) => a.name.localeCompare(b.name)),
    left:    notes.map((n) => n.noteId).filter((id) => !placed.has(id)),
  };
};
