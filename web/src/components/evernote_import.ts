// Importing an Evernote export (.enex) into the reader's notes, in the notes
// page's sidebar (see pages/notes.ts and the API's
// api/evernote_import.service.ts): the file chosen is sent, and imported in
// the background, how it's going shown until it's done. Imported again, only
// what's new or changed is. Its notes go in the folder shown, else one named
// after the file.
import { createElement as __, useEffect, useState } from 'react'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { NotebookPen } from 'lucide-react'
import { importEvernote, type EvernoteImport as Import } from '../api'
import { evernoteImportQuery } from '../queries'
import { formatCount } from '../lib'
import './kindle_import.scss'

// How an import went, said briefly
const importSummary = (i: Import): string => {
  const done = [
    i.created > 0 ? `${formatCount(i.created)} added` : null,
    i.updated > 0 ? `${formatCount(i.updated)} changed` : null,
  ].filter((p) => p !== null);
  const skipped = i.skippedFiles > 0
    ? `; ${formatCount(i.skippedFiles)} ${i.skippedFiles === 1 ? 'file' : 'files'} left out (not an image or PDF, or too big)`
    : '';

  return `${done.length > 0 ? done.join(', ') : 'Nothing new'} of ${formatCount(i.notes)} notes${skipped}.`;
};

export function EvernoteImport({folderId}: {folderId: string | null}) {
  const queryClient             = useQueryClient();
  const [importId, setImportId] = useState<string | null>(null);
  const progress                = useQuery({...evernoteImportQuery(importId ?? ''), enabled: importId !== null});
  const send                    = useMutation({
    mutationFn: (file: File) => importEvernote(file, folderId),
    onSuccess:  (begun) => setImportId(begun.id),
  });

  const status  = progress.data?.status;
  const running = send.isPending || status === 'running';

  // done: the notes, folders and tags shown again
  useEffect(() => {
    if (status === 'done' || status === 'failed') {
      void queryClient.invalidateQueries({queryKey: ['notes']});
    }
  }, [status, importId, queryClient]);

  return (
    __('div', {className: 'kindle-import'},
      __('label', {
        className: 'kindle-import-button' + (running ? ' pending' : ''),
        title:     'Choose an .enex file exported from Evernote (File › Export notebook)',
      },
        __(NotebookPen, {size: 16, 'aria-hidden': true}),
        running ? 'Importing…' : 'Import from Evernote',
        __('input', {
          type:     'file',
          accept:   '.enex',
          hidden:   true,
          disabled: running,
          onChange: (e: React.ChangeEvent<HTMLInputElement>) => {
            const file = e.target.files?.[0];
            e.target.value = '';
            if (file !== undefined) {
              setImportId(null);
              send.mutate(file);
            }
          },
        }),
      ),
      send.isError && __('p', {className: 'kindle-import-result error'}, send.error.message),
      progress.data !== undefined && __('p', {
        className: 'kindle-import-result ' + (progress.data.status === 'failed' ? 'error' : 'muted'),
      },
        match(progress.data)
          .with({status: 'running'}, (i) => `Importing ${i.fileName}: ${formatCount(i.notes)} notes so far…`)
          .with({status: 'failed'}, (i) => `Couldn't import ${i.fileName}: ${i.error ?? 'unknown error'}`)
          .otherwise((i) => importSummary(i))
      ),
    )
  );
}
