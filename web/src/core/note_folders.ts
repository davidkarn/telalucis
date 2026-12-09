// A reader's note folders as a tree (each with the folder it's in; see the
// API's core/note_folders.ts): listed in order, each under the one it's in,
// indented by how deep it is; a folder's path from the top; and the folders
// a folder can't be moved into (itself, and those in it).
import type { NoteFolder } from '../api'

export type FolderRow = { folder: NoteFolder, depth: number, hasChildren: boolean };

const byName = (a: NoteFolder, b: NoteFolder) => a.name.localeCompare(b.name, undefined, {sensitivity: 'base'});

// The folders in tree order (each under the one it's in, by name), those
// in a collapsed one left out
export const folderRows = (folders: NoteFolder[], collapsed: ReadonlySet<string> = new Set()): FolderRow[] => {
  const ids      = new Set(folders.map((f) => f.id));
  // (one whose folder isn't listed is shown at the top)
  const parentOf = (f: NoteFolder) => (f.parentId !== null && ids.has(f.parentId) ? f.parentId : null);
  const rows     = (parent: string | null, depth: number): FolderRow[] => (
    folders.filter((f) => parentOf(f) === parent).sort(byName).flatMap((folder) => {
      const hasChildren = folders.some((f) => parentOf(f) === folder.id);
      return [
        {folder, depth, hasChildren},
        ...(collapsed.has(folder.id) ? [] : rows(folder.id, depth + 1)),
      ];
    })
  );
  return rows(null, 0);
};

// A folder and those it's in, from the top down
export const folderPath = (folders: NoteFolder[], id: string): NoteFolder[] => {
  const byId = new Map(folders.map((f) => [f.id, f]));
  const path: NoteFolder[] = [];

  for (let at = byId.get(id); at !== undefined && !path.includes(at); at = at.parentId === null ? undefined : byId.get(at.parentId)) {
    path.unshift(at);
  }
  return path;
};

// A folder and those in it, however deep
export const folderAndInside = (folders: NoteFolder[], id: string): Set<string> => {
  const inside = new Set([id]);
  let grew     = true;

  while (grew) {
    grew = false;
    for (const f of folders) {
      if (f.parentId !== null && inside.has(f.parentId) && !inside.has(f.id)) {
        inside.add(f.id);
        grew = true;
      }
    }
  }
  return inside;
};

// A folder's name in a list of them, indented by how deep it is
export const indentedName = ({folder, depth}: FolderRow): string => `${'   '.repeat(depth)}${folder.name}`;
