// What the Tela Lucis API sends (its api.yaml: SyncNote, NoteFolder,
// NoteChanges), and what the plugin keeps of a sync between runs.

export type KindlePlace = {
  title: string, author: string, page: string | null, locationStart: number | null,
  locationEnd: number | null,
};

export type ServerNote = {
  id: string,
  folderId: string | null,
  bookId: string | null,
  bookTitle: string,
  bookAuthor: string,
  pageNumber: number | null,
  printedPageNumber: string,
  kindle: KindlePlace | null,
  title: string,
  quote: string,
  tags: string[],
  version: number,
  // its text as Markdown, links to its files as the API has them
  markdown: string,
  createdAt: string,
  updatedAt: string,
};

// a folder; parentId: the folder it's in (null at the top)
export type ServerFolder = { id: string, name: string, parentId: string | null };

export type FolderInfo = { name: string, parentId: string | null };

export type NoteChanges = {
  cursor: string,
  more: boolean,
  folders: ServerFolder[],
  notes: ServerNote[],
  deletedFolderIds: string[],
  deletedNoteIds: string[],
};

// A note as last synced: where its file was, its version then, the hash of
// its file as written or read then, and its text then (as in the vault: the
// base a change on each side is merged from)
export type SyncedNote = { path: string, version: number, hash: string, base: string };

export type SyncState = {
  // the vault's folder synced into (another: synced from the start)
  root: string,
  // where the API's changes were last asked from ('' for the start)
  cursor: string,
  notes: Record<string, SyncedNote>,
  // the site's folders, by id
  folders: Record<string, FolderInfo>,
  // the files of notes kept in the vault: their asset ids' extensions
  files: Record<string, string>,
};

export const emptyState = (root: string): SyncState => ({ root, cursor: '', notes: {}, folders: {}, files: {} });
