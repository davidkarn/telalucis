// Syncing a Kindle's clippings into the reader's notes, in the notes page's
// sidebar (see pages/notes.ts and the API's api/kindle_import.service.ts):
// choosing the "My Clippings.txt" from the Kindle's documents folder sends it,
// and says what was added, changed and not found in the library. Sent again,
// it adds only what's new. The notes go in the folder shown, else in a folder
// "Kindle". With Kindle notes on no book, a button looks for their pages
// again (once their books are imported).
import { createElement as __ } from 'react'
import { useMutation, useQueryClient } from '@tanstack/react-query'
import { BookDown, RefreshCw } from 'lucide-react'
import { importKindleClippings, rematchKindleClippings } from '../api'
import { kindleImportSummary } from '../core/notes'
import './kindle_import.scss'

type KindleImportProps = {
  // the folder notes made go in; null: the reader's "Kindle" folder
  folderId: string | null,
  // whether any of the notes shown are Kindle clippings on no book
  hasUnmatched: boolean,
};

export function KindleImport({folderId, hasUnmatched}: KindleImportProps) {
  const queryClient = useQueryClient();
  const refetch     = () => queryClient.invalidateQueries({queryKey: ['notes']});

  const sync = useMutation({
    mutationFn: async (file: File) => importKindleClippings(await file.text(), folderId),
    onSuccess:  refetch,
  });
  const rematch = useMutation({mutationFn: rematchKindleClippings, onSuccess: refetch});

  return (
    __('div', {className: 'kindle-import'},
      __('label', {
        className: 'kindle-import-button' + (sync.isPending ? ' pending' : ''),
        title:     'Choose "My Clippings.txt" from your Kindle\'s documents folder',
      },
        __(BookDown, {size: 16, 'aria-hidden': true}),
        sync.isPending ? 'Importing…' : 'Import from Kindle',
        __('input', {
          type:     'file',
          accept:   '.txt,text/plain',
          hidden:   true,
          disabled: sync.isPending,
          onChange: (e: React.ChangeEvent<HTMLInputElement>) => {
            const file = e.target.files?.[0];
            e.target.value = '';
            if (file !== undefined) {
              sync.mutate(file);
            }
          },
        }),
      ),
      sync.isSuccess && __('p', {className: 'kindle-import-result muted'}, kindleImportSummary(sync.data)),
      sync.isError && __('p', {className: 'kindle-import-result error'}, sync.error.message),
      hasUnmatched && __('button', {
        type:      'button',
        className: 'kindle-rematch',
        disabled:  rematch.isPending,
        onClick:   () => rematch.mutate(),
      }, __(RefreshCw, {size: 13, 'aria-hidden': true}), 'Find pages for Kindle notes'),
      rematch.isSuccess && __('p', {className: 'kindle-import-result muted'},
        `${rematch.data.matched} found; ${rematch.data.unmatched} still not in the library.`
      ),
      rematch.isError && __('p', {className: 'kindle-import-result error'}, rematch.error.message),
    )
  );
}
