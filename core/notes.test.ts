import { describe, expect, it } from 'vitest';
import { folderNameOf, newNoteOf, noteChangeOf, notesShownOf, plainQuote } from './notes.ts';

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
