import assert from 'node:assert/strict';
import { describe, it } from 'node:test';
import { hashOf } from './hash.ts';
import { assetIdsIn, embedsIn, toApiLinks, toVaultLinks, withEmbedSent } from './links.ts';
import { mergeTexts } from './merge.ts';
import { noteFileText, parseNoteFile } from './note_file.ts';
import { folderAt, folderDirs, noteBaseName, notePath, placeOf, safeFileName } from './paths.ts';
import { stepOf } from './reconcile.ts';
import type { ServerNote } from './types.ts';

const note = (over: Partial<ServerNote> = {}): ServerNote => ({
  id:                '7',
  folderId:          null,
  bookId:            'summa',
  bookTitle:         'Summa Theologiae',
  bookAuthor:        'Thomas Aquinas',
  pageNumber:        12,
  printedPageNumber: '3',
  kindle:            null,
  title:             '',
  quote:             '',
  tags:              [],
  version:           1,
  markdown:          '',
  createdAt:         '2026-12-01T10:00:00.000Z',
  updatedAt:         '2026-12-01T10:00:00.000Z',
  ...over,
});

// Obsidian's parseYaml, for the frontmatter noteFileText writes (JSON values)
const parseYaml = (yaml: string): unknown => Object.fromEntries(yaml.split('\n').map((line) => {
  const i = line.indexOf(': ');
  return [line.slice(0, i), JSON.parse(line.slice(i + 2))];
}));

describe('hashOf', () => {
  it('tells texts apart', () => {
    assert.equal(hashOf('a'), hashOf('a'));
    assert.notEqual(hashOf('a'), hashOf('b'));
  });
});

describe('paths', () => {
  it('makes a name a path can have', () => {
    assert.equal(safeFileName(' a/b: c?*#[x]\n'), 'a b c x');
    assert.equal(safeFileName('..hidden..'), 'hidden');
    assert.equal(safeFileName('x'.repeat(200)).length, 80);
  });

  it('names a note by its title, first words, quote, or book and page', () => {
    assert.equal(noteBaseName(note({ title: 'On grace' })), 'On grace');
    assert.equal(noteBaseName(note({ markdown: '## A *point* about [law](https://x.org) here' })), 'A point about law here');
    assert.equal(noteBaseName(note({ quote: 'Ad primum ergo dicendum quod' })), 'Ad primum ergo dicendum quod');
    assert.equal(noteBaseName(note()), 'Summa Theologiae p 3');
    assert.equal(noteBaseName(note({ bookTitle: '', bookId: null })), 'Note 7');
  });

  it('puts a note in its folder under the root, and reads it back', () => {
    const path = notePath('Tela Lucis', ['Reading', 'Grace notes'], 'On grace');
    assert.equal(path, 'Tela Lucis/Reading/Grace notes/On grace.md');
    assert.deepEqual(placeOf(path, 'Tela Lucis', '_files'), { folderPath: ['Reading', 'Grace notes'], baseName: 'On grace' });
    assert.deepEqual(placeOf('Tela Lucis/Top.md', 'Tela Lucis', '_files'), { folderPath: [], baseName: 'Top' });
    assert.equal(placeOf('Elsewhere/Top.md', 'Tela Lucis', '_files'), undefined);
    assert.equal(placeOf('Tela Lucis/_files/1.md', 'Tela Lucis', '_files'), undefined);
    assert.equal(placeOf('Tela Lucis/img.png', 'Tela Lucis', '_files'), undefined);
  });
});

describe('folders', () => {
  const folders = {
    1: { name: 'Reading', parentId: null },
    2: { name: 'Grace: notes', parentId: '1' },
    3: { name: 'Latin', parentId: '1' },
    4: { name: 'Latin', parentId: null },
  };

  it('gives a folder\'s path in the vault, from the top', () => {
    assert.deepEqual(folderDirs(folders, '2'), ['Reading', 'Grace notes']);
    assert.deepEqual(folderDirs(folders, '4'), ['Latin']);
    assert.deepEqual(folderDirs(folders, null), []);
    assert.deepEqual(folderDirs({ a: { name: 'A', parentId: 'b' }, b: { name: 'B', parentId: 'a' } }, 'a'), ['B', 'A']);
  });

  it('finds the folder a path is, and those of it to make', () => {
    assert.deepEqual(folderAt(folders, ['Reading', 'Latin']), { parentId: '3', missing: [] });
    assert.deepEqual(folderAt(folders, ['Latin']), { parentId: '4', missing: [] });
    assert.deepEqual(folderAt(folders, ['Reading', 'Greek', 'Basil']), { parentId: '1', missing: ['Greek', 'Basil'] });
    assert.deepEqual(folderAt(folders, []), { parentId: null, missing: [] });
  });
});

describe('links', () => {
  const md = 'See ![pic](/api/notes/assets/4) and [the PDF](/api/notes/assets/5), not ![x](/api/notes/assets/6)';

  it('makes links to files kept in the vault links there, and back', () => {
    const vault = toVaultLinks(md, 'Tela Lucis/_files', { 4: 'png', 5: 'pdf' });
    assert.equal(vault, 'See ![[Tela Lucis/_files/4.png]] and [[Tela Lucis/_files/5.pdf|the PDF]], not ![x](/api/notes/assets/6)');
    assert.equal(toApiLinks(vault, '_files'), 'See ![](/api/notes/assets/4) and [the PDF](/api/notes/assets/5), not ![x](/api/notes/assets/6)');
    assert.equal(toApiLinks('![[_files/4.png|300]] [[x/_files/5.pdf]]', '_files'), '![](/api/notes/assets/4) [file](/api/notes/assets/5)');
    assert.deepEqual(assetIdsIn(md), ['4', '5', '6']);
  });

  it('finds the files the reader embedded, to send', () => {
    const text = '![[Pasted image 1.png]] ![[a.png|200]] ![](<my img.jpg>) ![](https://x.org/a.png) ![[note]] '
      + '![](/api/notes/assets/3) ![](b%20c.webp)';
    assert.deepEqual(embedsIn(text).map((e) => e.link), ['Pasted image 1.png', 'a.png', 'my img.jpg', 'b c.webp']);
    const [first] = embedsIn(text);
    assert.equal(withEmbedSent('x ![[Pasted image 1.png]] y', first!, '9'), 'x ![](/api/notes/assets/9) y');
  });
});

describe('note files', () => {
  const n = note({ quote: 'Ad primum\n\nergo', tags: ['grace', 'law'], version: 3, markdown: 'm' });

  it('writes a note\'s frontmatter, quote and text, and reads them back', () => {
    const text = noteFileText(n, '**mine**', 'https://site/books/summa/12');
    assert.equal(text, [
      '---',
      'tl_id: "7"',
      'tl_version: 3',
      'tags: ["grace","law"]',
      'created: "2026-12-01T10:00:00.000Z"',
      'source: "Summa Theologiae, p. 3"',
      'author: "Thomas Aquinas"',
      'link: "https://site/books/summa/12"',
      '---',
      '> [!quote] Summa Theologiae, p. 3',
      '> Ad primum',
      '>',
      '> ergo',
      '',
      '**mine**',
      '',
    ].join('\n'));
    assert.deepEqual(parseNoteFile(text, parseYaml), { id: '7', tags: ['grace', 'law'], text: '**mine**' });
  });

  it('reads a file not synced yet, and tags as Obsidian may write them', () => {
    assert.deepEqual(parseNoteFile('# New\n\ntext', parseYaml), { id: undefined, tags: [], text: '# New\n\ntext' });
    assert.deepEqual(parseNoteFile('---\ntags: "#a, b"\n---\nx', parseYaml), { id: undefined, tags: ['a', 'b'], text: 'x' });
    assert.deepEqual(parseNoteFile('---\nbroken\n---\nx', () => { throw new Error('bad'); }), { id: undefined, tags: [], text: 'x' });
  });
});

describe('mergeTexts', () => {
  it('merges changes to different lines', () => {
    assert.equal(mergeTexts('a\nb\nc', 'A\nb\nc', 'a\nb\nC'), 'A\nb\nC');
    assert.equal(mergeTexts('a', 'a\nb', 'a\nb'), 'a\nb');
  });

  it('gives up on the same line changed differently', () => {
    assert.equal(mergeTexts('a\nb', 'x\nb', 'y\nb'), undefined);
  });
});

describe('stepOf', () => {
  const synced  = { path: 'p.md', version: 2, hash: 'h', base: 'b' };
  const changed = note({ version: 3 });
  const same    = note({ version: 2 });
  const sides   = { synced, fileHash: 'h', server: undefined, sending: true };

  it('writes what changed in the app, sends what changed in the vault', () => {
    assert.equal(stepOf({ ...sides, server: changed }), 'write');
    assert.equal(stepOf({ ...sides, fileHash: 'h2' }), 'send');
    assert.equal(stepOf({ ...sides, fileHash: 'h2', sending: false }), 'nothing');
    assert.equal(stepOf({ ...sides, server: same }), 'nothing');
    assert.equal(stepOf({ ...sides, fileHash: 'h2', server: same }), 'send');
  });

  it('merges what changed on both sides, or keeps both when not sending', () => {
    assert.equal(stepOf({ ...sides, fileHash: 'h2', server: changed }), 'merge');
    assert.equal(stepOf({ ...sides, fileHash: 'h2', server: changed, sending: false }), 'keepBoth');
  });

  it('deletes a file deleted in the app, keeping one changed since', () => {
    assert.equal(stepOf({ ...sides, server: 'deleted' }), 'trash');
    assert.equal(stepOf({ ...sides, fileHash: 'h2', server: 'deleted' }), 'unlink');
    assert.equal(stepOf({ ...sides, fileHash: undefined, server: 'deleted' }), 'forget');
  });

  it('deletes in the app a file deleted in the vault, unless the app changed it since', () => {
    assert.equal(stepOf({ ...sides, fileHash: undefined }), 'delete');
    assert.equal(stepOf({ ...sides, fileHash: undefined, sending: false }), 'nothing');
    assert.equal(stepOf({ ...sides, fileHash: undefined, server: changed }), 'write');
  });

  it('writes a new note; keeps both when its file is there but wasn\'t synced here', () => {
    assert.equal(stepOf({ synced: undefined, fileHash: undefined, server: changed, sending: true }), 'write');
    assert.equal(stepOf({ synced: undefined, fileHash: 'x', server: changed, sending: true }), 'keepBoth');
    assert.equal(stepOf({ synced: undefined, fileHash: 'x', server: undefined, sending: true }), 'nothing');
  });
});
