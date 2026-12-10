// Above the notes listed (see pages/notes.ts): how many there are, a box
// checking all of them (or none), and with some checked, printing them as
// index cards (see note_cards_print.ts), moving them to a folder (or none)
// or deleting them. Only the notes shown can be checked, so
// none hidden by a filter or another folder is moved or deleted.
import { createElement as __, useState } from 'react'
import { useMutation, useQueryClient } from '@tanstack/react-query'
import { Printer, Trash2 } from 'lucide-react'
import { deleteNotes, moveNotes, type Note, type NoteFolder } from '../api'
import { NoteCardsPrint } from './note_cards_print'
import { formatCount } from '../lib'
import { folderOptions } from './folder_options'
import './notes_bulk_actions.scss'

type NotesBulkActionsProps = {
  // the notes shown (and their ids), and those of them checked
  notes: Note[],
  shownIds: string[],
  checkedIds: string[],
  onCheck: (ids: string[]) => void,
  // how many notes there are of those asked for (more than shown past 1000)
  total: number,
  folders: NoteFolder[],
};

// The "Move to" choice for no folder (a folder's is its id)
const NO_FOLDER = 'none';

export function NotesBulkActions({notes, shownIds, checkedIds, onCheck, total, folders}: NotesBulkActionsProps) {
  const queryClient           = useQueryClient();
  const [printing, setPrinting] = useState<Note[] | null>(null);
  const done        = async () => {
    onCheck([]);
    await queryClient.invalidateQueries({queryKey: ['notes']});
  };

  const move   = useMutation({
    mutationFn: (folderId: string | null) => moveNotes(checkedIds, folderId),
    onSuccess:  done,
  });
  const remove = useMutation({mutationFn: () => deleteNotes(checkedIds), onSuccess: done});

  const all     = shownIds.length > 0 && checkedIds.length === shownIds.length;
  const some    = checkedIds.length > 0 && !all;
  const pending = move.isPending || remove.isPending;
  const count   = total > shownIds.length
    ? `Showing ${formatCount(shownIds.length)} of ${formatCount(total)} notes`
    : `${formatCount(total)} ${total === 1 ? 'note' : 'notes'}`;
  const error   = move.error ?? remove.error;

  return (
    __('div', {className: 'notes-bulk-actions'},
      __('label', {className: 'notes-check-all'},
        __('input', {
          type:     'checkbox',
          checked:  all,
          disabled: shownIds.length === 0 || pending,
          // partly checked: some of the notes are
          ref:      (el: HTMLInputElement | null) => {
            if (el !== null) {
              el.indeterminate = some;
            }
          },
          onChange: () => onCheck(all ? [] : shownIds),
        }),
        checkedIds.length > 0 ? `${formatCount(checkedIds.length)} selected` : count,
      ),
      checkedIds.length > 0 && __('button', {
        type:      'button',
        className: 'notes-print-checked',
        disabled:  pending,
        onClick:   () => {
          // (in the order they're listed)
          const checked = new Set(checkedIds);
          setPrinting(notes.filter((n) => checked.has(n.id)));
        },
      }, __(Printer, {size: 14, 'aria-hidden': true}), 'Print as cards'),
      printing !== null && __(NoteCardsPrint, {notes: printing, folders, onClose: () => setPrinting(null)}),
      checkedIds.length > 0 && __('select', {
        value:        '',
        'aria-label': 'Move the notes selected to a folder',
        disabled:     pending,
        onChange:     (e: React.ChangeEvent<HTMLSelectElement>) => {
          move.mutate(e.target.value === NO_FOLDER ? null : e.target.value);
        },
      },
        __('option', {value: '', disabled: true}, 'Move to…'),
        __('option', {value: NO_FOLDER}, 'No folder'),
        folderOptions(folders),
      ),
      checkedIds.length > 0 && __('button', {
        type:      'button',
        className: 'notes-delete-checked',
        disabled:  pending,
        onClick:   () => {
          const n = checkedIds.length;
          if (window.confirm(`Delete ${n === 1 ? 'this note' : `these ${formatCount(n)} notes`}? `
            + 'Notes from Kindle clippings won\'t be imported again.')) {
            remove.mutate();
          }
        },
      }, __(Trash2, {size: 14, 'aria-hidden': true}), 'Delete'),
      error !== null && __('span', {className: 'error'}, error.message),
    )
  );
}
