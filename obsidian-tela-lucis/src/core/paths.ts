// Where a note's file goes in the vault: <root>/<its folder's name>/<name>.md
// (in none: <root>/<name>.md), named for its title, else its first words,
// else its quote's, else its book and page; and a file's place read back.
import type { ServerNote } from './types.ts';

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

export const notePath = (root: string, folderName: string | null, baseName: string): string => (
  [root, folderName === null ? null : safeFileName(folderName) || 'Folder', `${ baseName }.md`]
    .filter((p): p is string => p !== null)
    .join('/')
);

// A file's folder (the first folder it's in under the root; null for none)
// and name, without .md; undefined for one that isn't a note's: outside the
// root, or not Markdown, or among the files kept
export const placeOf = (
  path: string, root: string, filesDir: string,
): { folderName: string | null, baseName: string } | undefined => {
  const parts = path.startsWith(`${ root }/`) ? path.slice(root.length + 1).split('/') : [];
  const name  = parts.at(-1) ?? '';

  if (parts.length === 0 || !name.endsWith('.md') || parts[0] === filesDir) {
    return undefined;
  }
  else {
    return { folderName: parts.length > 1 ? parts[0]! : null, baseName: name.slice(0, -3) };
  }
};
