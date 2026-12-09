// Where a note's file goes in the vault: <root>/<its folder's name>/<name>.md
// (in none: <root>/<name>.md), named for its title, else its first words,
// else its quote's, else its book and page; and a file's place read back.
import type { FolderInfo, ServerNote } from './types.ts';

const MAX_NAME = 80;

// Text as a file's name: none of the characters a path or a link can't have
export const safeFileName = (text: string): string => (
  [...text.replace(/[\\/:*?"<>|#^[\]]/g, ' ')]
    .filter((c) => c.charCodeAt(0) > 0x1F && c.charCodeAt(0) !== 0x7F)
    .join('')
    .replace(/\s+/g, ' ')
    .trim()
    .replace(/^\.+|\.+$/g, '')
    .slice(0, MAX_NAME)
    .trim()
);

// The first words of Markdown, its formatting left out
const firstWords = (markdown: string, count: number): string => (
  markdown
    .replace(/!?\[\[[^\]]*\]\]|!\[[^\]]*\]\([^)]*\)/g, ' ')
    .replace(/\[([^\]]*)\]\([^)]*\)/g, '$1')
    .replace(/[#>*_`~=[\]|-]+/g, ' ')
    .split(/\s+/)
    .filter((w) => w.length > 0)
    .slice(0, count)
    .join(' ')
);

// A note's file's name, without .md
export const noteBaseName = (note: ServerNote): string => {
  const candidates = [
    note.title,
    firstWords(note.markdown, 8),
    firstWords(note.quote, 8),
    note.bookTitle.length > 0 ? `${ note.bookTitle } p ${ note.printedPageNumber || note.pageNumber }` : '',
  ].map(safeFileName);

  return candidates.find((c) => c.length > 0) ?? `Note ${ note.id }`;
};

// The folders of the vault a site's folder is, from the root down (its
// name, under those of the folders it's in)
export const folderDirs = (folders: Record<string, FolderInfo>, id: string | null): string[] => {
  const dirs: string[] = [];
  const seen           = new Set<string>();

  for (let at = id; at !== null && folders[at] !== undefined && !seen.has(at); at = folders[at]!.parentId) {
    seen.add(at);
    dirs.unshift(safeFileName(folders[at]!.name) || 'Folder');
  }
  return dirs;
};

export const notePath = (root: string, dirs: string[], baseName: string): string => (
  [root, ...dirs, `${ baseName }.md`].join('/')
);

// A file's folders under the root (none: at its top) and name, without .md;
// undefined for one that isn't a note's: outside the root, or not Markdown,
// or among the files kept
export const placeOf = (
  path: string, root: string, filesDir: string,
): { folderPath: string[], baseName: string } | undefined => {
  const parts = path.startsWith(`${ root }/`) ? path.slice(root.length + 1).split('/') : [];
  const name  = parts.at(-1) ?? '';

  if (parts.length === 0 || !name.endsWith('.md') || parts[0] === filesDir) {
    return undefined;
  }
  else {
    return { folderPath: parts.slice(0, -1), baseName: name.slice(0, -3) };
  }
};

// The site's folder a path of the vault's folders is: the deepest of them
// the site has (null: the top), and those under it it hasn't, to make
export const folderAt = (
  folders: Record<string, FolderInfo>, folderPath: string[],
): { parentId: string | null, missing: string[] } => {
  let parentId: string | null = null;

  for (const [i, dir] of folderPath.entries()) {
    const found = Object.entries(folders).find(([, f]) => f.parentId === parentId && safeFileName(f.name) === dir);
    if (found === undefined) {
      return { parentId, missing: folderPath.slice(i) };
    }
    parentId = found[0];
  }
  return { parentId, missing: [] };
};
