import { describe, expect, it } from '@jest/globals';
import {
  MAX_SYNC_PAGE, nextSyncCursor, SYNC_PAGE, SYNC_START, syncCursorOf, syncCursorText, syncNoteOf, syncPageOf,
} from './note_sync.ts';
import type { Note } from './notes.ts';

const at = (xid: number, seq: number) => ({ xid: BigInt(xid), seq: BigInt(seq) });

describe('syncCursorOf', () => {
  it('reads a cursor as written, and none as the start', () => {
    expect(syncCursorOf(syncCursorText(at(812, 40)))).toEqual(at(812, 40));
    expect(syncCursorOf(undefined)).toEqual(SYNC_START);
    expect(syncCursorOf('')).toEqual(SYNC_START);
  });

  it('refuses anything else', () => {
    ['1', '1.2.3', '-1.2', 'a.b', '1.2 ', ['1.2']].forEach((raw) => expect(syncCursorOf(raw)).toBeUndefined());
  });
});

describe('syncPageOf', () => {
  it('asks for a page of the default size, no more than the most', () => {
    expect(syncPageOf(undefined)).toBe(SYNC_PAGE);
    expect(syncPageOf('25')).toBe(25);
    expect(syncPageOf('0')).toBe(1);
    expect(syncPageOf('9999')).toBe(MAX_SYNC_PAGE);
    expect(syncPageOf('x')).toBe(SYNC_PAGE);
  });
});

describe('nextSyncCursor', () => {
  it('goes on from the last change sent while there are more', () => {
    expect(nextSyncCursor(SYNC_START, at(100, 7), true, 500n)).toEqual(at(100, 7));
  });

  it('never goes past what a transaction still open may save', () => {
    expect(nextSyncCursor(SYNC_START, at(100, 7), true, 90n)).toEqual(at(90, 0));
  });

  it('goes on from the last change when stopping short would ask for the same again', () => {
    expect(nextSyncCursor(at(95, 3), at(100, 7), true, 90n)).toEqual(at(100, 7));
  });

  it('with no more, goes on to what may still be saved', () => {
    expect(nextSyncCursor(at(10, 1), at(100, 7), false, 120n)).toEqual(at(120, 0));
    expect(nextSyncCursor(at(10, 1), undefined, false, 120n)).toEqual(at(120, 0));
  });

  it('with no more, stays where it was rather than going back', () => {
    expect(nextSyncCursor(at(150, 2), undefined, false, 120n)).toEqual(at(150, 2));
  });
});

describe('syncNoteOf', () => {
  const note = { id: '1', bodyHtml: '<p><strong>b</strong></p>' } as Note;

  it('gives a note\'s Markdown as written, else as its HTML', () => {
    expect(syncNoteOf(note, '__b__').markdown).toBe('__b__');
    expect(syncNoteOf(note, null).markdown).toBe('**b**');
  });
});
