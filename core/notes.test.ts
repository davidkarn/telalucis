import { describe, expect, it } from '@jest/globals';
import {
  containsPattern, folderNameOf, newNoteOf, noteChangeOf, noteIdsOf, notesFilterOf, notesMoveOf, notesShownOf,
  plainQuote,
} from './notes.ts';

describe('newNoteOf', () => {
  it('reads a note, its quote made plain', () => {
    expect(newNoteOf({ bookId: 'summa', pageNumber: 12, quote: 'Ad primum\n  ergo\n\n dicendum', body: ' Mine ' }))
      .toEqual({ bookId: 'summa', pageNumber: 12, quote: 'Ad primum ergo\n\ndicendum', body: 'Mine', folderId: null });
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
    expect(noteChangeOf({ body: ' new ' })).toEqual({ body: 'new' });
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
    expect(notesShownOf('12')).toEqual({ folderId: '12' });
    expect(notesShownOf('x')).toBeUndefined();
  });
});

describe('plainQuote', () => {
  it('drops empty paragraphs', () => {
    expect(plainQuote('\n\na\n\n\n\nb\n')).toBe('a\n\nb');
  });
});

describe('notesFilterOf', () => {
  it('reads the words searched for, and the title and author, made plain', () => {
    expect(notesFilterOf({ q: '  grace  Aquinas grace ', title: ' Summa ', author: '' }))
      .toEqual({ words: ['grace', 'Aquinas'], title: 'Summa', author: null });
  });

  it('takes nothing asked for as no filter', () => {
    expect(notesFilterOf({})).toEqual({ words: [], title: null, author: null });
    expect(notesFilterOf({ q: ['a'], title: 3 })).toEqual({ words: [], title: null, author: null });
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
