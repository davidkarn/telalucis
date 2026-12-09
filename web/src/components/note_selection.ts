// Text selected on a book's page: around the page's text, a selection made
// in it offers, just above it, "Report an error" (to anyone: the contact
// page, the text quoted, with the book and page; see pages/contact.ts) and,
// to a signed-in reader, "Save note", which opens a form with the text
// quoted, a choice of the reader's folders (or a new one), and a box for
// what they want to write of it. The note is kept with its page (see
// pages/notes.ts).
import { createElement as __, useEffect, useRef, useState, type ReactNode } from 'react'
import { createPortal } from 'react-dom'
import { Link, useNavigate } from 'react-router'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { Flag, NotebookPen, X } from 'lucide-react'
import { createNote, createNoteFolder } from '../api'
import { currentUserQuery, noteFoldersQuery } from '../queries'
import { MAX_QUOTE_LENGTH, selectedQuote } from '../core/notes'
import { notesPath, UNFILED } from '../core/research'
import { CONTACT_PATH, type ReportDraft } from '../core/contact'
import { folderOptions } from './folder_options'
import './note_selection.scss'

// The text selected, and where it is in the window
type Offer = { quote: string, top: number, bottom: number, left: number };

// How far above the selection the button sits, and how near the window's top
// it may be before it's put below the selection instead
const BUTTON_GAP    = 8;
const BUTTON_HEIGHT = 34;

// The value of the folder choice that makes a new folder
const NEW_FOLDER = 'new';

// The text selected within `container`, and where it is; null for none
const offerIn = (container: HTMLElement): Offer | null => {
  const selection = window.getSelection();
  const range     = selection === null || selection.isCollapsed || selection.rangeCount === 0 ? null : selection.getRangeAt(0);
  const quote     = range === null ? '' : selectedQuote(selection!.toString());

  if (range === null || quote.length === 0 || !container.contains(range.commonAncestorContainer)) {
    return null;
  }
  else {
    const rect = range.getBoundingClientRect();
    return {quote, top: rect.top, bottom: rect.bottom, left: rect.left + rect.width / 2};
  }
};

// The longest quote a report of an error sends (see core/contact.ts in the API)
const MAX_REPORT_QUOTE = 5000;

export function NoteSelection({bookId, pageNumber, bookTitle = bookId, printedPageNumber = '', children}: {
  bookId: string,
  pageNumber: number,
  // the book's title and the page's printed number, for a report of an error
  bookTitle?: string,
  printedPageNumber?: string,
  children?: ReactNode,
}) {
  const signedIn            = useQuery(currentUserQuery()).data?.user != null;
  const navigate            = useNavigate();
  const container           = useRef<HTMLDivElement>(null);
  const [offer, setOffer]   = useState<Offer | null>(null);
  const [making, setMaking] = useState<string | null>(null);

  // offered once a selection is made (the pointer let go, or a key making it
  // let go), and taken back once there's none, or the page scrolls
  useEffect(() => {
    const read = (e: Event) => {
      // (not a press on the offer or the form themselves)
      if (e.target instanceof Element && e.target.closest('.note-selection-offer, .note-form-backdrop') !== null) {
        return;
      }
      // (after the press that clears a selection has cleared it)
      window.setTimeout(() => {
        if (container.current !== null) {
          setOffer(offerIn(container.current));
        }
      }, 0);
    };
    const onKey = (e: KeyboardEvent) => {
      if (e.shiftKey || e.key === 'Shift') {
        read(e);
      }
    };
    const onChange = () => {
      const selection = window.getSelection();
      if (selection === null || selection.isCollapsed) {
        setOffer(null);
      }
    };
    const onScroll = () => setOffer(null);

    document.addEventListener('pointerup', read);
    document.addEventListener('keyup', onKey);
    document.addEventListener('selectionchange', onChange);
    window.addEventListener('scroll', onScroll, true);
    return () => {
      document.removeEventListener('pointerup', read);
      document.removeEventListener('keyup', onKey);
      document.removeEventListener('selectionchange', onChange);
      window.removeEventListener('scroll', onScroll, true);
    };
  }, []);

  // a new page starts with nothing offered
  useEffect(() => {
    setOffer(null);
    setMaking(null);
  }, [bookId, pageNumber]);

  const above = offer !== null && offer.top - BUTTON_HEIGHT - BUTTON_GAP > 0;

  return (
    __('div', {className: 'note-selection', ref: container},
      children,
      offer !== null && making === null && createPortal(
        __('div', {
          className: 'note-selection-offer',
          style:     {
            top:  above ? offer.top - BUTTON_HEIGHT - BUTTON_GAP : offer.bottom + BUTTON_GAP,
            left: Math.min(Math.max(offer.left, signedIn ? 130 : 75), window.innerWidth - (signedIn ? 130 : 75)),
          },
          // (a press here mustn't clear the selection before it's read)
          onPointerDown: (e: React.PointerEvent) => e.preventDefault(),
        },
          signedIn && __('button', {
            type:    'button',
            onClick: () => {
              setMaking(offer.quote);
              setOffer(null);
            },
          }, __(NotebookPen, {size: 15, 'aria-hidden': true}), 'Save note'),
          __('button', {
            type:    'button',
            onClick: () => {
              const report: ReportDraft = {
                quote: offer.quote.slice(0, MAX_REPORT_QUOTE), bookId, bookTitle, pageNumber, printedPageNumber,
              };
              setOffer(null);
              navigate(CONTACT_PATH, {state: {report}});
            },
          }, __(Flag, {size: 15, 'aria-hidden': true}), 'Report an error'),
        ),
        document.body,
      ),
      making !== null && createPortal(
        __(NoteForm, {bookId, pageNumber, quote: making, onClose: () => setMaking(null)}),
        document.body,
      ),
    )
  );
}

// The form making a note of the text quoted: its folder, and what to write of it
function NoteForm({bookId, pageNumber, quote, onClose}: {
  bookId: string,
  pageNumber: number,
  quote: string,
  onClose: () => void,
}) {
  const queryClient         = useQueryClient();
  const folders             = useQuery(noteFoldersQuery());
  const [folder, setFolder] = useState('');
  const [body, setBody]     = useState('');
  const tooLong             = quote.length > MAX_QUOTE_LENGTH;
  const save                = useMutation({
    mutationFn: async () => {
      const folderId = folder === '' ? null : folder;
      return createNote({bookId, pageNumber, quote, body: body.trim(), folderId});
    },
    onSuccess:  () => queryClient.invalidateQueries({queryKey: ['notes']}),
  });
  const makeFolder          = useMutation({
    mutationFn: (name: string) => createNoteFolder(name),
    onSuccess:  async (made) => {
      setFolder(made.id);
      await queryClient.invalidateQueries({queryKey: ['notes', 'folders']});
    },
  });

  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        onClose();
      }
    };
    document.addEventListener('keydown', onKey);
    return () => document.removeEventListener('keydown', onKey);
  }, [onClose]);

  const chooseFolder = (value: string) => {
    if (value !== NEW_FOLDER) {
      setFolder(value);
    }
    else {
      const name = window.prompt('Name the new folder')?.trim() ?? '';
      if (name.length > 0) {
        makeFolder.mutate(name);
      }
    }
  };

  const saved = save.data;

  return (
    __('div', {
      className:   'note-form-backdrop',
      onPointerDown: (e: React.PointerEvent) => {
        if (e.target === e.currentTarget) {
          onClose();
        }
      },
    },
      __('div', {className: 'note-form', role: 'dialog', 'aria-modal': true, 'aria-labelledby': 'note-form-title'},
        __('div', {className: 'note-form-header'},
          __('h2', {id: 'note-form-title'}, saved === undefined ? 'Save a note' : 'Note saved'),
          __('button', {type: 'button', className: 'note-form-close', title: 'Close', 'aria-label': 'Close', onClick: onClose},
            __(X, {size: 18})),
        ),
        __('blockquote', {className: 'note-form-quote'},
          quote.split(/\n\s*\n/).map((para, i) => __('p', {key: i}, para))
        ),
        tooLong && __('p', {className: 'error'},
          `That's too much to quote: select at most ${MAX_QUOTE_LENGTH.toLocaleString()} characters.`),
        saved !== undefined
          ? __('div', {className: 'note-form-done'},
            __(Link, {to: notesPath(saved.folderId ?? UNFILED), onClick: onClose}, 'See your notes'),
            __('button', {type: 'button', className: 'primary', onClick: onClose}, 'Done'),
          )
          : __('form', {
            onSubmit: (e: React.FormEvent) => {
              e.preventDefault();
              if (!tooLong) {
                save.mutate();
              }
            },
          },
            __('label', {},
              __('span', {}, 'Folder'),
              __('select', {
                value:    folder,
                disabled: makeFolder.isPending,
                onChange: (e: React.ChangeEvent<HTMLSelectElement>) => chooseFolder(e.target.value),
              },
                __('option', {value: ''}, 'No folder'),
                folderOptions(folders.data?.items ?? []),
                __('option', {value: NEW_FOLDER}, 'New folder…'),
              ),
            ),
            makeFolder.isError && __('p', {className: 'error'}, makeFolder.error.message),
            __('label', {},
              __('span', {}, 'Your note'),
              __('textarea', {
                value:       body,
                rows:        5,
                autoFocus:   true,
                placeholder: 'What you make of it (optional)',
                onChange:    (e: React.ChangeEvent<HTMLTextAreaElement>) => setBody(e.target.value),
                onKeyDown:   (e: React.KeyboardEvent<HTMLTextAreaElement>) => {
                  if (e.key === 'Enter' && (e.metaKey || e.ctrlKey) && !tooLong) {
                    e.preventDefault();
                    save.mutate();
                  }
                },
              }),
            ),
            save.isError && __('p', {className: 'error'}, "Couldn't save the note: ", save.error.message),
            __('div', {className: 'note-form-actions'},
              __('button', {type: 'button', onClick: onClose}, 'Cancel'),
              __('button', {type: 'submit', className: 'primary', disabled: tooLong || save.isPending},
                save.isPending ? 'Saving…' : 'Save note'),
            ),
          ),
      )
    )
  );
}
