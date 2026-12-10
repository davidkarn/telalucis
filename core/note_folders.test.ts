import { describe, expect, it } from '@jest/globals';
import {
  ancestorIds, descendantIds, folderChangeOf, MAX_FOLDER_DEPTH, newFolderOf, placeRefusal, renamesMovingUp,
  splitPlan, uniqueName, type FolderRef,
} from './note_folders.ts';

// Reading > Fathers > Augustine; Reading > Latin; Kindle
const folders: FolderRef[] = [
  { id: '1', name: 'Reading', parentId: null },
  { id: '2', name: 'Fathers', parentId: '1' },
  { id: '3', name: 'Augustine', parentId: '2' },
  { id: '4', name: 'Latin', parentId: '1' },
  { id: '5', name: 'Kindle', parentId: null },
];

describe('the folder tree', () => {
  it('gives a folder\'s ancestors, nearest first, and all it holds', () => {
    expect(ancestorIds(folders, '3')).toEqual(['2', '1']);
    expect(ancestorIds(folders, '1')).toEqual([]);
    expect(descendantIds(folders, '1').sort()).toEqual(['2', '3', '4']);
    expect(descendantIds(folders, '3')).toEqual([]);
  });

  it('survives a loop', () => {
    expect(ancestorIds([{ id: 'a', name: 'a', parentId: 'b' }, { id: 'b', name: 'b', parentId: 'a' }], 'a').sort())
      .toEqual(['a', 'b']);
  });
});

describe('placeRefusal', () => {
  it('lets a folder go where it fits', () => {
    expect(placeRefusal(folders, null, '3', 'Sermons')).toBeNull();
    expect(placeRefusal(folders, '4', '5', 'Latin')).toBeNull();
    expect(placeRefusal(folders, '2', null, 'Fathers')).toBeNull();
    expect(placeRefusal(folders, '4', '1', 'LATIN')).toBeNull();
  });

  it('keeps a folder out of itself and what it holds', () => {
    expect(placeRefusal(folders, '1', '1', 'Reading')).toMatch(/itself/);
    expect(placeRefusal(folders, '1', '3', 'Reading')).toMatch(/itself/);
  });

  it('refuses a name another folder there has, case aside', () => {
    expect(placeRefusal(folders, null, '1', 'fathers')).toMatch(/already/);
    expect(placeRefusal(folders, '4', null, 'kindle')).toMatch(/already/);
  });

  it('refuses a folder that isn\'t there, or folders too deep', () => {
    expect(placeRefusal(folders, null, '99', 'x')).toBe('No such folder');
    const deep = Array.from({ length: MAX_FOLDER_DEPTH }, (_, i) => ({
      id: `d${ i }`, name: `d${ i }`, parentId: i === 0 ? null : `d${ i - 1 }`,
    }));
    expect(placeRefusal(deep, null, `d${ MAX_FOLDER_DEPTH - 2 }`, 'x')).toBeNull();
    expect(placeRefusal(deep, null, `d${ MAX_FOLDER_DEPTH - 1 }`, 'x')).toMatch(/deep/);
    // a folder holding two levels, moved where only one more fits
    expect(placeRefusal([...deep, ...folders], '2', `d${ MAX_FOLDER_DEPTH - 3 }`, 'Fathers')).toBeNull();
    expect(placeRefusal([...deep, ...folders], '2', `d${ MAX_FOLDER_DEPTH - 2 }`, 'Fathers')).toMatch(/deep/);
  });
});

describe('names', () => {
  it('makes a name unique among those taken', () => {
    expect(uniqueName('Latin', new Set(['kindle']))).toBe('Latin');
    expect(uniqueName('Latin', new Set(['latin', 'latin (2)']))).toBe('Latin (3)');
    expect(uniqueName('x'.repeat(100), new Set(['x'.repeat(100)]))).toBe(`${ 'x'.repeat(96) } (2)`);
  });

  it('renames the folders moved up out of a folder deleted where their names are taken', () => {
    const withClash = [...folders, { id: '6', name: 'latin', parentId: null }, { id: '7', name: 'Notes', parentId: '1' }];
    expect(renamesMovingUp(withClash, '1')).toEqual(new Map([['4', 'Latin (2)']]));
    expect(renamesMovingUp(folders, '2')).toEqual(new Map());
  });
});

describe('reading folders as sent', () => {
  it('reads a folder to make', () => {
    expect(newFolderOf({ name: ' New\nfolder ' })).toEqual({ name: 'New folder', parentId: null });
    expect(newFolderOf({ name: 'Sub', parentId: '3' })).toEqual({ name: 'Sub', parentId: '3' });
    expect(newFolderOf({ name: '' })).toHaveProperty('error');
    expect(newFolderOf({ name: 'x', parentId: 'abc' })).toHaveProperty('error');
  });

  it('reads a change: a name, a move (null: to the top), or both', () => {
    expect(folderChangeOf({ name: 'B' })).toEqual({ name: 'B' });
    expect(folderChangeOf({ parentId: null })).toEqual({ parentId: null });
    expect(folderChangeOf({ name: 'B', parentId: 4 })).toEqual({ name: 'B', parentId: '4' });
    expect(folderChangeOf({})).toHaveProperty('error');
    expect(folderChangeOf({ parentId: 'x' })).toHaveProperty('error');
  });

  it('reads a card code, in capitals: letters and digits, not too long, not ROOT', () => {
    expect(folderChangeOf({ cardCode: ' theo2 ' })).toEqual({ cardCode: 'THEO2' });
    expect(folderChangeOf({ cardCode: 'th-eo' })).toHaveProperty('error');
    expect(folderChangeOf({ cardCode: 'ABCDEFGHI' })).toHaveProperty('error');
    expect(folderChangeOf({ cardCode: 'root' })).toHaveProperty('error');
  });
});

describe('splitPlan', () => {
  const notes = [
    { noteId: '1', title: 'City of God', author: 'Augustine' },
    { noteId: '2', title: 'Sermones', author: 'Augustine' },
    { noteId: '3', title: 'city of god', author: 'augustine' },
    { noteId: '4', title: 'Sermones', author: 'Peter Chrysologus' },
    { noteId: '5', title: '', author: '' },
    { noteId: '6', title: 'Moralia', author: 'Gregory' },
  ];

  it('makes a folder for each book, telling apart books of the same title by their authors', () => {
    expect(splitPlan(notes, [], 1)).toEqual({
      folders: [
        { name: 'City of God', folderId: null, noteIds: ['1', '3'] },
        { name: 'Moralia', folderId: null, noteIds: ['6'] },
        { name: 'Sermones (Augustine)', folderId: null, noteIds: ['2'] },
        { name: 'Sermones (Peter Chrysologus)', folderId: null, noteIds: ['4'] },
      ],
      left: ['5'],
    });
  });

  it('uses a folder of that name already there, and leaves books with too few notes', () => {
    const plan = splitPlan(notes, [{ id: '9', name: 'CITY OF GOD', parentId: '1' }], 2);
    expect(plan.folders).toEqual([{ name: 'CITY OF GOD', folderId: '9', noteIds: ['1', '3'] }]);
    expect(plan.left).toEqual(['2', '4', '5', '6']);
  });

  it('shortens a long title', () => {
    const [folder] = splitPlan([{ noteId: '1', title: 'T'.repeat(300), author: 'A' }], [], 1).folders;
    expect(folder!.name.length).toBeLessThanOrEqual(100);
    expect(folder!.name.endsWith('…')).toBe(true);
  });
});
