// The options of a choice of folder (a <select>'s): the reader's folders in
// tree order, indented by how deep each is (see core/note_folders.ts); those
// excluded left out (a folder can't be moved into itself, or one in it)
import { createElement as __ } from 'react'
import type { NoteFolder } from '../api'
import { folderRows, indentedName } from '../core/note_folders'

export const folderOptions = (folders: NoteFolder[], excluded: ReadonlySet<string> = new Set()) => (
  folderRows(folders)
    .filter((row) => !excluded.has(row.folder.id))
    .map((row) => __('option', {key: row.folder.id, value: row.folder.id}, indentedName(row)))
);
