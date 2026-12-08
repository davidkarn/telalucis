// Readers' notes on the books of the library (see model/notes.ts and
// migrations/0049_create_notes.ts): what's sent to make or change a note or a
// folder, read and checked. Pure functions.

export const MAX_QUOTE_LENGTH = 10_000;
export const MAX_NOTE_LENGTH = 20_000;
export const MAX_FOLDER_NAME_LENGTH = 100;

// The NoteFolder and Note schemas in api.yaml
export type NoteFolder = { id: string, name: string, noteCount: number, createdAt: string };

// Where a note from a Kindle clipping is on the Kindle (see
// core/kindle_clippings.ts): its book as the Kindle names it, its page there
// (null when it gives none) and its locations
export type KindlePlace = {
  title: string, author: string, page: string | null, locationStart: number | null,
  locationEnd: number | null,
};

export type Note = {
  id: string,
  folderId: string | null,
  // null for a Kindle clipping's not found in a book held
  bookId: string | null,
  // the book's title and author, as they are now; '' for a book no longer held
  bookTitle: string,
  bookAuthor: string,
  pageNumber: number | null,
  printedPageNumber: string,
  // null for a note made in the app
  kindle: KindlePlace | null,
  quote: string,
  body: string,
  createdAt: string,
  updatedAt: string,
};

// The notes listed: all of them, those in no folder, or those in one
export type NotesShown = { all: true } | { unfiled: true } | { folderId: string };

type Checked<T> = T | { error: string };

// An id as given: a whole number, as a string; undefined for anything else
export const idOf = (raw: unknown): string | undefined => (
  (typeof raw === 'string' && /^\d{1,18}$/.test(raw)) || (typeof raw === 'number' && Number.isSafeInteger(raw) && raw > 0)
    ? String(raw)
    : undefined
);

// A folder given for a note: null for none; an error for an id that isn't one
const folderOf = (raw: unknown): Checked<{ folderId: string | null }> => {
  const id = idOf(raw);

  if (raw === null) {
    return { folderId: null };
  }
  else if (id === undefined) {
    return { error: 'No such folder' };
  }
  else {
    return { folderId: id };
  }
};

// The text of a note, trimmed, and not too long
const bodyOf = (raw: unknown): Checked<{ body: string }> => {
  const body = typeof raw === 'string' ? raw.trim() : '';

  if (raw !== undefined && typeof raw !== 'string') {
    return { error: 'A note must be text' };
  }
  else if (body.length > MAX_NOTE_LENGTH) {
    return { error: `A note can be at most ${ MAX_NOTE_LENGTH } characters` };
  }
  else {
    return { body };
  }
};

export type NewNote = {
  bookId: string, pageNumber: number, quote: string, body: string, folderId: string | null,
};

// A note to make, as sent: the page it quotes (a book's id and a page's
// number), the text selected there (its spacing made plain), what the reader
// wrote, and its folder (null or left out for none)
export const newNoteOf = (raw: unknown): Checked<NewNote> => {
  const b          = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const quote      = typeof b['quote'] === 'string' ? plainQuote(b['quote']) : '';
  const body       = bodyOf(b['body']);
  const folder     = folderOf(b['folderId'] ?? null);
  const pageNumber = b['pageNumber'];

  if (typeof b['bookId'] !== 'string' || b['bookId'].length === 0 || b['bookId'].length > 200) {
    return { error: 'No such book' };
  }
  else if (typeof pageNumber !== 'number' || !Number.isSafeInteger(pageNumber) || pageNumber < 0) {
    return { error: 'No such page' };
  }
  else if (quote.length === 0) {
    return { error: 'Select some text to quote first' };
  }
  else if (quote.length > MAX_QUOTE_LENGTH) {
    return { error: `A quote can be at most ${ MAX_QUOTE_LENGTH } characters` };
  }
  else if ('error' in body) {
    return body;
  }
  else if ('error' in folder) {
    return folder;
  }
  else {
    return { bookId: b['bookId'], pageNumber, quote, body: body.body, folderId: folder.folderId };
  }
};

export type NoteChange = { body?: string, folderId?: string | null };

// A change to a note, as sent: its text, its folder (null for none), or both
export const noteChangeOf = (raw: unknown): Checked<NoteChange> => {
  const b      = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const body   = 'body' in b ? bodyOf(b['body']) : undefined;
  const folder = 'folderId' in b ? folderOf(b['folderId']) : undefined;

  if (body === undefined && folder === undefined) {
    return { error: 'Nothing to change' };
  }
  else if (body !== undefined && 'error' in body) {
    return body;
  }
  else if (folder !== undefined && 'error' in folder) {
    return folder;
  }
  else {
    return {
      ...(body === undefined ? {} : { body: body.body }),
      ...(folder === undefined ? {} : { folderId: folder.folderId }),
    };
  }
};

// A folder's name, as sent: on one line, and neither empty nor too long
export const folderNameOf = (raw: unknown): Checked<{ name: string }> => {
  const b    = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const name = typeof b['name'] === 'string' ? b['name'].replace(/\s+/g, ' ').trim() : '';

  if (name.length === 0) {
    return { error: 'Name the folder first' };
  }
  else if (name.length > MAX_FOLDER_NAME_LENGTH) {
    return { error: `A folder's name can be at most ${ MAX_FOLDER_NAME_LENGTH } characters` };
  }
  else {
    return { name };
  }
};

// The text selected on a page, as it's quoted: its lines' spacing made plain,
// a blank line kept between paragraphs
export const plainQuote = (text: string): string => (
  text
    .replace(/\r\n?/g, '\n')
    .split(/\n\s*\n/)
    .map((para) => para.replace(/\s+/g, ' ').trim())
    .filter((para) => para.length > 0)
    .join('\n\n')
);

// The notes a list asks for: ?folder=unfiled, ?folder=<id>, or all of them;
// undefined for a folder that isn't one
export const notesShownOf = (folder: unknown): NotesShown | undefined => {
  const id = idOf(folder);

  if (folder === undefined || folder === '') {
    return { all: true };
  }
  else if (folder === 'unfiled') {
    return { unfiled: true };
  }
  else if (id !== undefined) {
    return { folderId: id };
  }
  else {
    return undefined;
  }
};

// The longest text a filter of notes takes; the most notes moved or deleted
// at once
export const MAX_FILTER_LENGTH = 200;
export const MAX_NOTES_CHANGED = 1000;

// What the notes listed are narrowed to: those with each of these words (in
// their quote, what the reader wrote, or their book's title or author), and
// those of a book whose title, and whose author, has this text in it (null:
// any). A note on no book (a Kindle clipping's not found) has the title and
// author the Kindle gives.
export type NotesFilter = { words: string[], title: string | null, author: string | null };

const filterText = (raw: unknown): string | null => {
  const text = typeof raw === 'string' ? raw.replace(/\s+/g, ' ').trim().slice(0, MAX_FILTER_LENGTH) : '';
  return text.length > 0 ? text : null;
};

// A filter of notes, as asked for: ?q=<words>&title=<text>&author=<text>,
// each left out for none
export const notesFilterOf = (query: { q?: unknown, title?: unknown, author?: unknown }): NotesFilter => ({
  words:  [...new Set((filterText(query.q) ?? '').split(' ').filter((w) => w.length > 0))],
  title:  filterText(query.title),
  author: filterText(query.author),
});

// SQL's ILIKE pattern for text found anywhere, its own % and _ taken as they are
export const containsPattern = (text: string): string => `%${ text.replace(/[\\%_]/g, '\\$&') }%`;

// The notes to move or delete, as sent: { noteIds: [<id>, ...] }, at least one
// and at most MAX_NOTES_CHANGED
export const noteIdsOf = (raw: unknown): Checked<{ noteIds: string[] }> => {
  const b   = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const ids = Array.isArray(b['noteIds']) ? b['noteIds'].map(idOf) : [];

  if (!Array.isArray(b['noteIds']) || ids.length === 0) {
    return { error: 'Choose some notes first' };
  }
  else if (ids.length > MAX_NOTES_CHANGED) {
    return { error: `At most ${ MAX_NOTES_CHANGED } notes can be changed at once` };
  }
  else if (ids.some((id) => id === undefined)) {
    return { error: 'No such note' };
  }
  else {
    return { noteIds: [...new Set(ids as string[])] };
  }
};

// Notes to move, and the folder they go to (null for none), as sent
export const notesMoveOf = (raw: unknown): Checked<{ noteIds: string[], folderId: string | null }> => {
  const b      = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const ids    = noteIdsOf(raw);
  const folder = 'folderId' in b ? folderOf(b['folderId']) : { error: 'Choose a folder' };

  if ('error' in ids) {
    return ids;
  }
  else if ('error' in folder) {
    return folder;
  }
  else {
    return { noteIds: ids.noteIds, folderId: folder.folderId };
  }
};
