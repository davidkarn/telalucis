// Readers' notes on the books of the library (see model/notes.ts and
// migrations/0049_create_notes.ts): what's sent to make or change a note or a
// folder, read and checked. A note's text is HTML, cleaned (core/rich_text.ts),
// with its plain text kept beside it, and the Markdown it was written as when
// it was (synced from a vault: core/markdown.ts). Pure functions.
import { markdownHtml } from './markdown.ts';
import { cleanHtml, htmlText, MAX_HTML_LENGTH, textHtml } from './rich_text.ts';

export const MAX_QUOTE_LENGTH = 10_000;
export const MAX_NOTE_LENGTH = 100_000;
export const MAX_TITLE_LENGTH = 300;
export const MAX_FOLDER_NAME_LENGTH = 100;

// The NoteFolder and Note schemas in api.yaml
export type NoteFolder = {
  id: string, name: string,
  // the code its notes' card ids begin with (see migrations/0058_note_cards.ts)
  cardCode: string,
  // the folder it's in (null: at the top)
  parentId: string | null,
  // its own notes, and those of the folders in it too
  noteCount: number, totalCount: number,
  createdAt: string,
};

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
  // counted up on every change (see migrations/0054_note_sync.ts)
  version: number,
  createdAt: string,
  updatedAt: string,
  // its id as an index card, given when it's made ("THEO-14"); and whether
  // it's been printed as cards: never, as it is, or changed since (see
  // migrations/0058_note_cards.ts)
  cardId: string,
  printed: NotePrinted,
};

export type NotePrinted = 'never' | 'printed' | 'changed';

// The notes listed: all of them, those in no folder, or those in one
export type NotesShown = { all: true } | { unfiled: true } | { folderId: string, nested: boolean };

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
  // null for a note on no book (written in a vault)
  bookId: string | null, pageNumber: number | null, quote: string, body: string, bodyHtml: string,
  bodyMarkdown: string | null, title: string, tags: string[], folderId: string | null,
};

// A note on no book, as sent (from a vault): its title, text (as in
// NoteChange), tags and folder, with a title or text
const freeNoteOf = (b: Record<string, unknown>): Checked<NewNote> => {
  const text   = textOf(b) ?? { body: '', bodyHtml: '', bodyMarkdown: null };
  const title  = titleOf(b['title'] ?? '');
  const tags   = tagsOf(b['tags'] ?? []);
  const folder = folderOf(b['folderId'] ?? null);
  const failed = [text, title, tags, folder].find((c) => 'error' in c);

  if (failed !== undefined && 'error' in failed) {
    return failed;
  }
  else if ('error' in text || 'error' in title || 'error' in tags || 'error' in folder) {
    return { error: 'Nothing to make' };
  }
  else if (title.title.length === 0 && text.body.length === 0 && text.bodyHtml.length === 0) {
    return { error: 'Give the note a title or some text' };
  }
  else {
    return {
      bookId:       null,
      pageNumber:   null,
      quote:        '',
      body:         text.body,
      bodyHtml:     text.bodyHtml,
      bodyMarkdown: text.bodyMarkdown ?? null,
      title:        title.title,
      tags:         tags.tags,
      folderId:     folder.folderId,
    };
  }
};

// A note to make, as sent: the page it quotes (a book's id and a page's
// number), the text selected there (its spacing made plain), what the reader
// wrote, and its folder (null or left out for none). Without a book, page or
// quote, a note on none (see freeNoteOf).
export const newNoteOf = (raw: unknown): Checked<NewNote> => {
  const b          = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const quote      = typeof b['quote'] === 'string' ? plainQuote(b['quote']) : '';
  const body       = bodyOf(b['body']);
  const folder     = folderOf(b['folderId'] ?? null);
  const pageNumber = b['pageNumber'];

  if ((b['bookId'] ?? null) === null && pageNumber === undefined && b['quote'] === undefined) {
    return freeNoteOf(b);
  }
  else if (typeof b['bookId'] !== 'string' || b['bookId'].length === 0 || b['bookId'].length > 200) {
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
      bookId:       b['bookId'],
      pageNumber,
      quote,
      body:         body.body,
      bodyHtml:     textHtml(body.body),
      bodyMarkdown: null,
      title:        '',
      tags:         [],
      folderId:     folder.folderId,
    };
  }
};

export type NoteChange = {
  // its text, plain and as HTML (always both), and the Markdown it was
  // written as (null: written as HTML or plain text)
  body?: string,
  bodyHtml?: string,
  bodyMarkdown?: string | null,
  title?: string,
  tags?: string[],
  folderId?: string | null,
  // the version it was changed from: refused when the note's is another
  baseVersion?: number,
};

type NoteText = { body: string, bodyHtml: string, bodyMarkdown: string | null };

// HTML as a note's text: cleaned, with its plain text
const htmlTextOf = (html: string, bodyMarkdown: string | null): Checked<NoteText> => {
  const bodyHtml = cleanHtml(html).trim();
  const body     = htmlText(bodyHtml);
  return body.length > MAX_NOTE_LENGTH
    ? { error: `A note can be at most ${ MAX_NOTE_LENGTH } characters` }
    : { body, bodyHtml, bodyMarkdown };
};

// What a note's text is changed to: from Markdown (markdown, kept as
// written, and as its HTML), HTML (bodyHtml, cleaned), or plain text (body)
const textOf = (b: Record<string, unknown>): Checked<NoteText> | undefined => {
  const markdown = b['markdown'];
  const html     = b['bodyHtml'];

  if ('markdown' in b && (typeof markdown !== 'string' || markdown.length > MAX_HTML_LENGTH)) {
    return { error: typeof markdown === 'string' ? 'The note is too long' : 'A note must be text' };
  }
  else if (typeof markdown === 'string') {
    return htmlTextOf(markdownHtml(markdown), markdown);
  }
  else if ('bodyHtml' in b && (typeof html !== 'string' || html.length > MAX_HTML_LENGTH)) {
    return { error: typeof html === 'string' ? 'The note is too long' : 'A note must be text' };
  }
  else if (typeof html === 'string') {
    return htmlTextOf(html, null);
  }
  else if ('body' in b) {
    const body = bodyOf(b['body']);
    return 'error' in body ? body : { body: body.body, bodyHtml: textHtml(body.body), bodyMarkdown: null };
  }
  else {
    return undefined;
  }
};

const baseVersionOf = (raw: unknown): Checked<{ baseVersion: number }> => (
  typeof raw === 'number' && Number.isSafeInteger(raw) && raw > 0
    ? { baseVersion: raw }
    : { error: 'A version must be a whole number' }
);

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

// A change to a note, as sent: its text (markdown, bodyHtml, or plain body),
// title, tags, folder (null for none), or any of them; with the version it
// was made from (baseVersion), if it's to be refused when that's changed
export const noteChangeOf = (raw: unknown): Checked<NoteChange> => {
  const b       = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const text    = textOf(b);
  const title   = 'title' in b ? titleOf(b['title']) : undefined;
  const tags    = 'tags' in b ? tagsOf(b['tags']) : undefined;
  const folder  = 'folderId' in b ? folderOf(b['folderId']) : undefined;
  const base    = 'baseVersion' in b ? baseVersionOf(b['baseVersion']) : undefined;
  const checked = [text, title, tags, folder].filter((c) => c !== undefined);
  const error   = [...checked, base].find((c) => c !== undefined && 'error' in c);

  if (checked.length === 0) {
    return { error: 'Nothing to change' };
  }
  else if (error !== undefined && 'error' in error) {
    return error;
  }
  else {
    return Object.assign({}, ...checked, base ?? {}) as NoteChange;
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

// The notes a list asks for: ?folder=unfiled, ?folder=<id> (with
// &nested=1, those of the folders in it too), or all of them; undefined for
// a folder that isn't one
export const notesShownOf = (folder: unknown, nested: unknown = undefined): NotesShown | undefined => {
  const id = idOf(folder);

  if (folder === undefined || folder === '') {
    return { all: true };
  }
  else if (folder === 'unfiled') {
    return { unfiled: true };
  }
  else if (id !== undefined) {
    return { folderId: id, nested: nested === '1' };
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
  // made at this time or after (null: any time)
  after: Date | null,
  // only those never printed as cards, or changed since they were
  unprinted: boolean,
};

const filterText = (raw: unknown): string | null => {
  const text = typeof raw === 'string' ? raw.replace(/\s+/g, ' ').trim().slice(0, MAX_FILTER_LENGTH) : '';
  return text.length > 0 ? text : null;
};

// A time asked for (an ISO date or time: "2026-11-01", "2026-11-01T07:00:00.000Z");
// null for none, or one that isn't
const timeOf = (raw: unknown): Date | null => {
  const text = typeof raw === 'string' ? raw.trim() : '';
  const time = /^\d{4}-\d{2}-\d{2}(?:T[\d:.]+(?:Z|[+-]\d{2}:?\d{2})?)?$/.test(text) ? new Date(text) : null;
  return time !== null && !Number.isNaN(time.getTime()) ? time : null;
};

// A filter of notes, as asked for: ?q=<words>&title=<text>&author=<text>&tag=<tag>,
// &after=<date or time>, &unprinted=1, each left out for none
export const notesFilterOf = (query: {
  q?: unknown, title?: unknown, author?: unknown, tag?: unknown, after?: unknown, unprinted?: unknown,
}): NotesFilter => ({
  words:     [...new Set((filterText(query.q) ?? '').split(' ').filter((w) => w.length > 0))],
  title:     filterText(query.title),
  author:    filterText(query.author),
  tag:       filterText(query.tag),
  after:     timeOf(query.after),
  unprinted: query.unprinted === '1' || query.unprinted === 'true',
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
