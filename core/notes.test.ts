import { describe, expect, it } from '@jest/globals';
import {
  cleanTags, containsPattern, folderNameOf, newNoteOf, noteChangeOf, noteIdsOf, notesFilterOf, notesMoveOf, notesShownOf,
  plainQuote,
} from './notes.ts';

describe('newNoteOf', () => {
  it('reads a note, its quote made plain', () => {
    expect(newNoteOf({ bookId: 'summa', pageNumber: 12, quote: 'Ad primum\n  ergo\n\n dicendum', body: ' Mine ' }))
      .toEqual({ bookId: 'summa', pageNumber: 12, quote: 'Ad primum ergo\n\ndicendum', body: 'Mine', bodyHtml: '<p>Mine</p>', bodyMarkdown: null, title: '', tags: [], folderId: null });
  });

  it('keeps its folder', () => {
    expect(newNoteOf({ bookId: 'b', pageNumber: 0, quote: 'q', folderId: '7' })).toMatchObject({ folderId: '7', body: '' });
  });

  it('refuses one with no quote, page or book', () => {
    expect(newNoteOf({ bookId: 'b', pageNumber: 1, quote: '  ' })).toEqual({ error: 'Select some text to quote first' });
    expect(newNoteOf({ bookId: 'b', pageNumber: 1.5, quote: 'q' })).toEqual({ error: 'No such page' });
    expect(newNoteOf({ pageNumber: 1, quote: 'q' })).toEqual({ error: 'No such book' });
    expect(newNoteOf({ bookId: 'b', pageNumber: 1, quote: 'q', folderId: 'x' })).toEqual({ error: 'No such folder' });
  });
});

describe('noteChangeOf', () => {
  it('reads a change of text or folder', () => {
    expect(noteChangeOf({ body: ' new ' })).toEqual({ body: 'new', bodyHtml: '<p>new</p>', bodyMarkdown: null });
    expect(noteChangeOf({ folderId: null })).toEqual({ folderId: null });
    expect(noteChangeOf({})).toEqual({ error: 'Nothing to change' });
  });
});

describe('folderNameOf', () => {
  it('puts a name on one line', () => {
    expect(folderNameOf({ name: ' Natural\n law ' })).toEqual({ name: 'Natural law' });
    expect(folderNameOf({ name: '' })).toEqual({ error: 'Name the folder first' });
  });
});

describe('notesShownOf', () => {
  it('reads the folder asked for', () => {
    expect(notesShownOf(undefined)).toEqual({ all: true });
    expect(notesShownOf('unfiled')).toEqual({ unfiled: true });
    expect(notesShownOf('12')).toEqual({ folderId: '12', nested: false });
    expect(notesShownOf('12', '1')).toEqual({ folderId: '12', nested: true });
    expect(notesShownOf('x')).toBeUndefined();
  });
});

describe('plainQuote', () => {
  it('drops empty paragraphs', () => {
    expect(plainQuote('\n\na\n\n\n\nb\n')).toBe('a\n\nb');
  });
});

describe('notesFilterOf', () => {
  const none = { words: [], title: null, author: null, tag: null, after: null, unprinted: false };

  it('reads the words searched for, and the title and author, made plain', () => {
    expect(notesFilterOf({ q: '  grace  Aquinas grace ', title: ' Summa ', author: '' }))
      .toEqual({ ...none, words: ['grace', 'Aquinas'], title: 'Summa' });
  });

  it('takes nothing asked for as no filter', () => {
    expect(notesFilterOf({})).toEqual(none);
    expect(notesFilterOf({ q: ['a'], title: 3 })).toEqual(none);
    expect(notesFilterOf({ tag: ' grace ' })).toMatchObject({ tag: 'grace' });
  });

  it('reads the day or time the notes were made after, and whether only those not printed', () => {
    expect(notesFilterOf({ after: '2026-11-01T07:00:00.000Z', unprinted: '1' }))
      .toMatchObject({ after: new Date('2026-11-01T07:00:00.000Z'), unprinted: true });
    expect(notesFilterOf({ after: '2026-11-01' }).after?.toISOString()).toBe('2026-11-01T00:00:00.000Z');
    expect(notesFilterOf({ after: 'last week', unprinted: '0' })).toMatchObject({ after: null, unprinted: false });
  });
});

describe('containsPattern', () => {
  it('finds text anywhere, its own % and _ as they are', () => {
    expect(containsPattern('100%_a\\b')).toBe('%100\\%\\_a\\\\b%');
  });
});

describe('noteIdsOf and notesMoveOf', () => {
  it('reads the notes chosen, once each', () => {
    expect(noteIdsOf({ noteIds: ['3', 4, '3'] })).toEqual({ noteIds: ['3', '4'] });
  });

  it('refuses none, too many, or one that isn\'t an id', () => {
    expect(noteIdsOf({ noteIds: [] })).toEqual({ error: 'Choose some notes first' });
    expect(noteIdsOf({})).toEqual({ error: 'Choose some notes first' });
    expect(noteIdsOf({ noteIds: Array.from({ length: 1001 }, (_, i) => i + 1) }))
      .toEqual({ error: 'At most 1000 notes can be changed at once' });
    expect(noteIdsOf({ noteIds: ['x'] })).toEqual({ error: 'No such note' });
  });

  it('reads the folder notes are moved to, null for none', () => {
    expect(notesMoveOf({ noteIds: ['1'], folderId: '7' })).toEqual({ noteIds: ['1'], folderId: '7' });
    expect(notesMoveOf({ noteIds: ['1'], folderId: null })).toEqual({ noteIds: ['1'], folderId: null });
    expect(notesMoveOf({ noteIds: ['1'] })).toEqual({ error: 'Choose a folder' });
  });
});

describe('noteChangeOf with formatted text, titles and tags', () => {
  it('cleans the HTML sent, and keeps its plain text', () => {
    expect(noteChangeOf({ bodyHtml: '<p onclick="x()">a <b>b</b><script>c()</script></p>' }))
      .toEqual({ bodyHtml: '<p>a <strong>b</strong></p>', body: 'a b', bodyMarkdown: null });
  });

  it('makes plain text sent HTML, escaped', () => {
    expect(noteChangeOf({ body: '<i>x</i>' })).toEqual({ body: '<i>x</i>', bodyHtml: '<p>&lt;i&gt;x&lt;/i&gt;</p>', bodyMarkdown: null });
  });

  it('reads a title and tags', () => {
    expect(noteChangeOf({ title: '  On  grace ', tags: [' Grace', 'grace', 'nature ', ''] }))
      .toEqual({ title: 'On grace', tags: ['Grace', 'nature'] });
  });

  it('refuses what isn\'t text', () => {
    expect(noteChangeOf({ bodyHtml: 3 })).toEqual({ error: 'A note must be text' });
    expect(noteChangeOf({ tags: 'x' })).toEqual({ error: 'Tags must be a list of text' });
    expect(noteChangeOf({ title: null })).toEqual({ error: 'A title must be text' });
  });
});

describe('cleanTags', () => {
  it('keeps each tag once, at most 30', () => {
    expect(cleanTags(Array.from({ length: 40 }, (_, i) => `t${ i }`))).toHaveLength(30);
    expect(cleanTags(['a  b', 'A B'])).toEqual(['a b']);
  });
});

describe('notes synced from a vault', () => {
  it('reads a change\'s Markdown as its HTML, keeping it as written', () => {
    expect(noteChangeOf({ markdown: '**b** <u>u</u>\n\n<script>x</script>' })).toEqual({
      body: 'b u', bodyHtml: '<p><strong>b</strong> <u>u</u></p>', bodyMarkdown: '**b** <u>u</u>\n\n<script>x</script>',
    });
  });

  it('forgets the Markdown of text written as HTML or plain text', () => {
    expect(noteChangeOf({ bodyHtml: '<p>a</p>' })).toHaveProperty('bodyMarkdown', null);
    expect(noteChangeOf({ body: 'a' })).toHaveProperty('bodyMarkdown', null);
  });

  it('takes the version a change was made from', () => {
    expect(noteChangeOf({ title: 't', baseVersion: 3 })).toEqual({ title: 't', baseVersion: 3 });
    expect(noteChangeOf({ title: 't', baseVersion: '3' })).toHaveProperty('error');
    expect(noteChangeOf({ title: 't', baseVersion: 0 })).toHaveProperty('error');
    expect(noteChangeOf({ baseVersion: 3 })).toHaveProperty('error');
  });

  it('makes a note on no book, with a title or text', () => {
    expect(newNoteOf({ title: ' T ', markdown: '- [ ] a', tags: ['x', 'X'], folderId: '4' })).toEqual({
      bookId:       null,
      pageNumber:   null,
      quote:        '',
      body:         'a',
      bodyHtml:     '<ul data-type="taskList">\n<li data-type="taskItem" data-checked="false">a</li>\n</ul>',
      bodyMarkdown: '- [ ] a',
      title:        'T',
      tags:         ['x'],
      folderId:     '4',
    });
    expect(newNoteOf({ title: '' })).toHaveProperty('error');
    expect(newNoteOf({ title: 5 })).toHaveProperty('error');
    expect(newNoteOf({ markdown: 'm', folderId: 'x' })).toHaveProperty('error');
  });
});
