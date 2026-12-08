import { describe, expect, it } from '@jest/globals';
import {
  enexDateOf, enmlToHtml, evernoteKeyOf, evernoteStepOf, evernoteVersionOf, type EnexNote, type MediaPlace,
} from './enex.ts';

const ENML = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE en-note SYSTEM "http://xml.evernote.com/pub/enml2.dtd">
<en-note><div><en-todo checked="true"/>Read <b>Augustine</b></div><div><en-todo/>Write</div>
<div><en-media hash="AAA111" type="image/png"/></div><en-media type="application/pdf" hash="bbb222"></en-media>
<en-media hash="ccc333" type="application/zip"/><en-crypt hint="h">secret</en-crypt>
<div><a href="javascript:alert(1)">bad</a> <a href="https://example.com">good</a></div></en-note>`;

describe('enmlToHtml', () => {
  const media = new Map<string, MediaPlace>([
    ['aaa111', { kept: 'image', url: '/api/notes/assets/1', fileName: 'p<1>.png' }],
    ['bbb222', { kept: 'file', url: '/api/notes/assets/2', fileName: 'paper.pdf' }],
    ['ccc333', { kept: false, fileName: 'archive.zip' }],
  ]);

  it('makes ENML the app\'s HTML: checkboxes, images, links to files, and what wasn\'t kept', () => {
    expect(enmlToHtml(ENML, media)).toBe(
      '<p>☑ Read <strong>Augustine</strong></p><p>☐ Write</p>\n'
      + '<p><img src="/api/notes/assets/1" alt="p&lt;1&gt;.png"></p><p><a href="/api/notes/assets/2" target="_blank" '
      + 'rel="noopener noreferrer nofollow">paper.pdf</a></p>\n'
      + '<p><em>[archive.zip wasn&#39;t imported]</em></p><p><em>[Encrypted text wasn&#39;t imported]</em></p>\n'
      + '<p>bad <a href="https://example.com" target="_blank" rel="noopener noreferrer nofollow">good</a></p>',
    );
  });
});

describe('enexDateOf', () => {
  it('reads Evernote\'s times', () => {
    expect(enexDateOf('20240305T101233Z')).toBe('2024-03-05T10:12:33.000Z');
    expect(enexDateOf('2024')).toBeNull();
    expect(enexDateOf(null)).toBeNull();
  });
});

describe('keys, versions and steps', () => {
  const note: EnexNote = {
    title: 'T', content: '<en-note/>', created: '2024-03-05T10:12:33.000Z', updated: null, tags: [], resources: [],
  };

  it('knows a note by its title and when it was made, its version by when it changed', () => {
    expect(evernoteKeyOf(note)).toBe('T\u001F2024-03-05T10:12:33.000Z');
    expect(evernoteVersionOf({ ...note, updated: '2024-04-01T00:00:00.000Z' })).toBe('2024-04-01T00:00:00.000Z');
    expect(evernoteVersionOf(note)).toMatch(/^[0-9a-f]{64}$/);
  });

  it('makes the new, changes the changed, and doesn\'t make again the deleted', () => {
    expect(evernoteStepOf(undefined, 'v')).toBe('create');
    expect(evernoteStepOf({ id: '1', version: 'v', noteId: '2' }, 'v')).toBe('unchanged');
    expect(evernoteStepOf({ id: '1', version: 'v', noteId: '2' }, 'w')).toBe('update');
    expect(evernoteStepOf({ id: '1', version: 'v', noteId: null }, 'w')).toBe('deleted');
  });
});
