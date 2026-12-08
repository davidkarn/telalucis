// Evernote notes, as an .enex export has them (read by lib/enex_reader.ts),
// made notes of the app (see api/evernote_import.service.ts and
// migrations/0053_rich_notes.ts). Pure functions.
//
// A note's content is ENML, XHTML with Evernote's own tags: <en-note> holding
// it, <en-media hash="<md5>" type="image/png"/> where a file of the note goes
// (its resource, of that MD5), <en-todo checked="true"/> for a checkbox, and
// <en-crypt> for text encrypted. Images and PDFs are kept (see
// KEPT_FILE_TYPES), other files are left out, and what's left is cleaned as
// any note's HTML (core/rich_text.ts).
import { createHash } from 'node:crypto';
import { cleanHtml, escapeHtml } from './rich_text.ts';

export type EnexResource = { data: Buffer, mime: string, fileName: string };

export type EnexNote = {
  title: string,
  // ENML
  content: string,
  // ISO; null when it has none
  created: string | null,
  updated: string | null,
  tags: string[],
  resources: EnexResource[],
};

// The files kept, and how: images shown, PDFs linked to
export const KEPT_FILE_TYPES: Record<string, 'image' | 'file'> = {
  'image/png':       'image',
  'image/jpeg':      'image',
  'image/gif':       'image',
  'image/webp':      'image',
  'application/pdf': 'file',
};

// The largest file kept
export const MAX_FILE_BYTES = 25 * 1024 * 1024;

// A file of a note, where it went: kept (its URL), or not
export type MediaPlace =
  | { kept: 'image' | 'file', url: string, fileName: string }
  | { kept: false, fileName: string };

// "20240305T101233Z" as "2024-03-05T10:12:33.000Z"; null for none, or one
// that isn't a date
export const enexDateOf = (raw: string | null): string | null => {
  const m = raw === null ? null : /^(\d{4})(\d{2})(\d{2})T(\d{2})(\d{2})(\d{2})Z$/.exec(raw.trim());
  return m === null
    ? null
    : new Date(Date.UTC(+m[1]!, +m[2]! - 1, +m[3]!, +m[4]!, +m[5]!, +m[6]!)).toISOString();
};

export const md5Of = (data: Buffer): string => createHash('md5').update(data).digest('hex');
export const sha256Of = (data: Buffer | string): string => createHash('sha256').update(data).digest('hex');

// An attribute's value in a tag's text (as ENML writes them, in quotes)
const attributeOf = (attrs: string, name: string): string | undefined => (
  new RegExp(`\\b${ name }\\s*=\\s*(?:"([^"]*)"|'([^']*)')`, 'i').exec(attrs)?.slice(1).find((v) => v !== undefined)
);

// What goes where a file was: an image, a link to a PDF, or its name
const mediaHtml = (place: MediaPlace | undefined): string => {
  const name = escapeHtml(place?.fileName ?? 'file');

  if (place === undefined || place.kept === false) {
    return `<p><em>[${ name === '' ? 'A file' : name } wasn't imported]</em></p>`;
  }
  else if (place.kept === 'image') {
    return `<img src="${ escapeHtml(place.url) }" alt="${ name }">`;
  }
  else {
    return `<p><a href="${ escapeHtml(place.url) }">${ name === '' ? 'PDF' : name }</a></p>`;
  }
};

// A note's ENML as the app's HTML, cleaned: its files (by their MD5) where
// they went
export const enmlToHtml = (enml: string, media: Map<string, MediaPlace>): string => cleanHtml(
  enml
    .replace(/<\?xml[^>]*\?>/gi, '')
    .replace(/<!DOCTYPE[^>]*>/gi, '')
    .replace(/<en-crypt\b[^>]*>[\s\S]*?<\/en-crypt>/gi, '<p><em>[Encrypted text wasn\'t imported]</em></p>')
    .replace(/<en-media\b([^>]*?)\/?>(?:\s*<\/en-media>)?/gi, (_, attrs: string) => (
      mediaHtml(media.get((attributeOf(attrs, 'hash') ?? '').toLowerCase()))
    ))
    .replace(/<en-todo\b([^>]*?)\/?>(?:\s*<\/en-todo>)?/gi, (_, attrs: string) => (
      attributeOf(attrs, 'checked') === 'true' ? '☑ ' : '☐ '
    )),
).trim();

// What an imported note is known by from one import to the next: its title
// and when it was made (without that, its content)
export const evernoteKeyOf = (note: EnexNote): string => (
  `${ note.title }\u001F${ note.created ?? sha256Of(note.content) }`
);

// Which version of a note it is: when it was last changed (without that, its
// content)
export const evernoteVersionOf = (note: EnexNote): string => note.updated ?? sha256Of(note.content);

// A note imported before, as kept: its row's id, version, and note (null:
// deleted by the reader)
export type StoredEvernote = { id: string, version: string, noteId: string | null };

export type EvernoteStep = 'create' | 'update' | 'unchanged' | 'deleted';

// What's done with a note of the file, given its import before, if any
export const evernoteStepOf = (stored: StoredEvernote | undefined, version: string): EvernoteStep => {
  if (stored === undefined) {
    return 'create';
  }
  else if (stored.noteId === null) {
    return 'deleted';
  }
  else if (stored.version === version) {
    return 'unchanged';
  }
  else {
    return 'update';
  }
};
