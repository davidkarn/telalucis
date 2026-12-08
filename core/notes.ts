// Readers' notes on the books of the library (see model/notes.ts and
// migrations/0049_create_notes.ts): what's sent to make or change a note or a
// folder, read and checked. A note's text is HTML, cleaned (core/rich_text.ts),
// with its plain text kept beside it. Pure functions.
import { cleanHtml, htmlText, MAX_HTML_LENGTH, textHtml } from './rich_text.ts';

export const MAX_QUOTE_LENGTH = 10_000;
export const MAX_NOTE_LENGTH = 100_000;
export const MAX_TITLE_LENGTH = 300;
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
  // '' for none
  title: string,
  quote: string,
  // what the reader wrote: its plain text, and as HTML (cleaned)
  body: string,
  bodyHtml: string,
  tags: string[],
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
  bookId: string, pageNumber: number, quote: string, body: string, bodyHtml: string,
  folderId: string | null,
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
    return {
      bookId:   b['bookId'],
      pageNumber,
      quote,
      body:     body.body,
      bodyHtml: textHtml(body.body),
      folderId: folder.folderId,
    };
  }
};

export type NoteChange = {
  // its text, plain and as HTML (always both)
  body?: string,
  bodyHtml?: string,
  title?: string,
  tags?: string[],
  folderId?: string | null,
};

// What a note's text is changed to: from HTML (bodyHtml, cleaned), or plain
// text (body)
const textOf = (b: Record<string, unknown>): Checked<{ body: string, bodyHtml: string }> | undefined => {
  const raw = b['bodyHtml'];

  if ('bodyHtml' in b && (typeof raw !== 'string' || raw.length > MAX_HTML_LENGTH)) {
    return { error: typeof raw === 'string' ? 'The note is too long' : 'A note must be text' };
  }
  else if (typeof raw === 'string') {
    const bodyHtml = cleanHtml(raw);
    const body     = htmlText(bodyHtml);
    return body.length > MAX_NOTE_LENGTH
      ? { error: `A note can be at most ${ MAX_NOTE_LENGTH } characters` }
      : { body, bodyHtml };
  }
  else if ('body' in b) {
    const body = bodyOf(b['body']);
    return 'error' in body ? body : { body: body.body, bodyHtml: textHtml(body.body) };
  }
  else {
    return undefined;
  }
};

const titleOf = (raw: unknown): Checked<{ title: string }> => {
  const title = typeof raw === 'string' ? raw.replace(/\s+/g, ' ').trim() : '';

  if (typeof raw !== 'string') {
    return { error: 'A title must be text' };
  }
  else if (title.length > MAX_TITLE_LENGTH) {
    return { error: `A title can be at most ${ MAX_TITLE_LENGTH } characters` };
  }
  else {
    return { title };
  }
};

const tagsOf = (raw: unknown): Checked<{ tags: string[] }> => (
  Array.isArray(raw) && raw.every((t) => typeof t === 'string')
    ? { tags: cleanTags(raw) }
    : { error: 'Tags must be a list of text' }
);

// A change to a note, as sent: its text (bodyHtml, or plain body), title,
// tags, folder (null for none), or any of them
export const noteChangeOf = (raw: unknown): Checked<NoteChange> => {
  const b       = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const text    = textOf(b);
  const title   = 'title' in b ? titleOf(b['title']) : undefined;
  const tags    = 'tags' in b ? tagsOf(b['tags']) : undefined;
  const folder  = 'folderId' in b ? folderOf(b['folderId']) : undefined;
  const checked = [text, title, tags, folder].filter((c) => c !== undefined);
  const error   = checked.find((c) => 'error' in c);

  if (checked.length === 0) {
    return { error: 'Nothing to change' };
  }
  else if (error !== undefined && 'error' in error) {
    return error;
  }
  else {
    return Object.assign({}, ...checked) as NoteChange;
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
export type NotesFilter = {
  words: string[], title: string | null, author: string | null,
  // a tag the notes have (as it's written, case aside); null: any
  tag: string | null,
};

const filterText = (raw: unknown): string | null => {
  const text = typeof raw === 'string' ? raw.replace(/\s+/g, ' ').trim().slice(0, MAX_FILTER_LENGTH) : '';
  return text.length > 0 ? text : null;
};

// A filter of notes, as asked for: ?q=<words>&title=<text>&author=<text>&tag=<tag>,
// each left out for none
export const notesFilterOf = (query: {
  q?: unknown, title?: unknown, author?: unknown, tag?: unknown,
}): NotesFilter => ({
  words:  [...new Set((filterText(query.q) ?? '').split(' ').filter((w) => w.length > 0))],
  title:  filterText(query.title),
  author: filterText(query.author),
  tag:    filterText(query.tag),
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

// A note's tags, as kept: on one line, at most MAX_TAGS, each once (in any
// case: the first kept), none longer than MAX_TAG_LENGTH
export const MAX_TAGS = 30;
export const MAX_TAG_LENGTH = 50;

export const cleanTags = (tags: string[]): string[] => {
  const seen = new Set<string>();

  return tags
    .map((t) => t.replace(/\s+/g, ' ').trim().slice(0, MAX_TAG_LENGTH))
    .filter((t) => {
      const key = t.toLowerCase();
      const ok  = t.length > 0 && !seen.has(key);
      seen.add(key);
      return ok;
    })
    .slice(0, MAX_TAGS);
};
