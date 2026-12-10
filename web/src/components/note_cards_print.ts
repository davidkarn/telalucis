// Printing notes as index cards (the notes page's "Print as cards", for the
// notes checked; see core/note_cards.ts): each note laid on as many cards of
// the size chosen (3x5, 4x6, 5x8 inches, either way round) as it takes, each
// card headed by the note's card id and which of its cards it is (top left),
// its folder's name and the day it was made; its title, quote and what was
// written, then its source and tags. Shown first over the page, then printed
// a card a page (@page sized to the card, for index-card stock); after
// printing, the notes can be marked printed, so the "Not printed yet, or
// changed" filter leaves them out until they're changed.
import { createElement as __, useEffect, useLayoutEffect, useRef, useState } from 'react'
import { createPortal } from 'react-dom'
import { useMutation, useQueryClient } from '@tanstack/react-query'
import { Printer, X } from 'lucide-react'
import { markNotesPrinted, type Note, type NoteFolder } from '../api'
import {
  CARD_SIZES, cardInches, cardLabel, layCards, type CardOrientation, type CardSize,
} from '../../../core/note_cards'
import { kindlePlace, noteBookOf, pagePlace } from '../core/notes'
import { safeNoteHtml } from '../core/note_html'
import { formatCount } from '../lib'
import './note_cards_print.scss'

// The type sizes cards can be printed in, in points
const FONT_SIZES = {small: 9, medium: 10.5, large: 12} as const;
type FontSize = keyof typeof FONT_SIZES;

// The choices made, kept in the browser for next time
type Layout = {size: CardSize, orientation: CardOrientation, font: FontSize};
const LAYOUT_KEY     = 'tela-lucis-note-cards';
const DEFAULT_LAYOUT: Layout = {size: '3x5', orientation: 'landscape', font: 'medium'};

const storedLayout = (): Layout => {
  try {
    const stored = JSON.parse(localStorage.getItem(LAYOUT_KEY) ?? '{}') as Partial<Layout>;
    return {
      size:        stored.size !== undefined && stored.size in CARD_SIZES ? stored.size : DEFAULT_LAYOUT.size,
      orientation: stored.orientation === 'portrait' ? 'portrait' : 'landscape',
      font:        stored.font !== undefined && stored.font in FONT_SIZES ? stored.font : DEFAULT_LAYOUT.font,
    };
  }
  catch {
    return DEFAULT_LAYOUT;
  }
};

const storeLayout = (layout: Layout) => {
  try {
    localStorage.setItem(LAYOUT_KEY, JSON.stringify(layout));
  }
  catch {
    // (not kept: chosen again next time)
  }
};

const escaped = (text: string): string => (
  text.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;')
);

// A note's blocks, as HTML, in the order they're laid on its cards: its
// title, its quote's paragraphs, what was written (each of its top-level
// elements), its source and its tags
const noteBlocks = (note: Note): string[] => {
  const book    = noteBookOf(note);
  const place   = note.pageNumber !== null
    ? pagePlace({printedPageNumber: note.printedPageNumber, pageNumber: note.pageNumber})
    : note.kindle !== null ? kindlePlace(note.kindle) : '';
  const source  = [book.title, book.author, place].filter((s) => s.length > 0).join(', ');
  const body    = document.createElement('template');
  body.innerHTML = safeNoteHtml(note.bodyHtml);

  return [
    ...(note.title.length > 0 ? [`<h3 class="card-title">${escaped(note.title)}</h3>`] : []),
    ...note.quote.split(/\n\s*\n/).map((p) => p.trim()).filter((p) => p.length > 0)
      .map((p) => `<p class="card-quote">${escaped(p).replace(/\n/g, '<br>')}</p>`),
    ...[...body.content.childNodes].flatMap((n) => (
      n instanceof Element ? [n.outerHTML]
        : (n.textContent ?? '').trim().length > 0 ? [`<p>${escaped(n.textContent!.trim())}</p>`] : []
    )),
    ...(source.length > 0 ? [`<p class="card-source">${escaped(source)}</p>`] : []),
    ...(note.tags.length > 0 ? [`<p class="card-tags">${note.tags.map((t) => `#${escaped(t)}`).join(' ')}</p>`] : []),
  ];
};

const elementOf = (html: string): Element | null => {
  const t = document.createElement('template');
  t.innerHTML = html;
  return t.content.firstElementChild;
};

const wordsIn = (text: string) => [...text.matchAll(/\S+/g)];

// An element with its first `n` words kept (keep) or dropped (drop), its
// markup kept around what's left
const trimWords = (root: Element, n: number, keep: boolean): void => {
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  let counted  = 0;

  for (let node = walker.nextNode(); node !== null; node = walker.nextNode()) {
    const text  = node.textContent ?? '';
    const words = wordsIn(text);
    const left  = n - counted;

    if (left <= 0) {
      node.textContent = keep ? '' : text;
    }
    else if (words.length <= left) {
      node.textContent = keep ? text : '';
    }
    else {
      const at         = keep ? words[left - 1]!.index! + words[left - 1]![0].length : words[left]!.index!;
      node.textContent = keep ? text.slice(0, at) : text.slice(at);
    }
    counted += words.length;
  }
};

// A block cut after its first n words, its markup kept on both parts (null
// for one with a picture or table, which can't be)
const cutBlock = (html: string, n: number): [string, string] | null => {
  const root = elementOf(html);

  if (root === null || root.matches('img, table, figure') || root.querySelector('img, table, figure') !== null) {
    return null;
  }
  else {
    const head = root.cloneNode(true) as Element;
    const tail = root.cloneNode(true) as Element;
    trimWords(head, n, true);
    trimWords(tail, n, false);
    tail.classList.add('card-continued');
    return [head.outerHTML, tail.outerHTML];
  }
};

const wordCount = (html: string): number => wordsIn(elementOf(html)?.textContent ?? '').length;

type Card = {key: string, note: Note, label: string, blocks: string[]};

const folderName = (folders: NoteFolder[], note: Note): string => (
  note.folderId === null ? 'Root' : folders.find((f) => f.id === note.folderId)?.name ?? ''
);

// The cards of the notes, laid out in a card's body (box) as it'll be printed
const layNotes = (notes: Note[], box: HTMLElement): Card[] => notes.flatMap((note) => {
  const fits  = (blocks: string[]) => {
    box.innerHTML = blocks.join('');
    return box.scrollHeight <= box.clientHeight + 1;
  };
  const cards = layCards(noteBlocks(note), {fits, cut: cutBlock, wordCount});
  return cards.map((blocks, i) => ({key: `${note.id}-${i}`, note, label: cardLabel(note.cardId, i, cards.length), blocks}));
});

type NoteCardsPrintProps = {notes: Note[], folders: NoteFolder[], onClose: () => void};

export function NoteCardsPrint({notes, folders, onClose}: NoteCardsPrintProps) {
  const queryClient           = useQueryClient();
  const [layout, setLayout]   = useState<Layout>(storedLayout);
  const [cards, setCards]     = useState<Card[] | null>(null);
  const [printed, setPrinted] = useState(false);
  const measure               = useRef<HTMLDivElement>(null);
  const {width, height}       = cardInches(layout.size, layout.orientation);
  const mark                  = useMutation({
    mutationFn: () => markNotesPrinted(notes.map((n) => n.id)),
    onSuccess:  async () => {
      await queryClient.invalidateQueries({queryKey: ['notes']});
      onClose();
    },
  });

  const choose = (change: Partial<Layout>) => {
    const next = {...layout, ...change};
    setLayout(next);
    storeLayout(next);
  };

  // laid out again for each size, once the fonts the cards are printed in
  // are loaded
  useLayoutEffect(() => {
    let current = true;
    setCards(null);
    void document.fonts.ready.then(() => {
      if (current && measure.current !== null) {
        setCards(layNotes(notes, measure.current));
      }
    });
    return () => {
      current = false;
    };
  }, [notes, layout]);

  // the page sized to the card while this is open, and the rest of the page
  // left out of what's printed
  useEffect(() => {
    const style = document.createElement('style');
    style.textContent = `@page { size: ${width}in ${height}in; margin: 0; }`;
    document.head.appendChild(style);
    document.body.classList.add('printing-note-cards');
    return () => {
      style.remove();
      document.body.classList.remove('printing-note-cards');
    };
  }, [width, height]);

  const cardStyle = {width: `${width}in`, height: `${height}in`, fontSize: `${FONT_SIZES[layout.font]}pt`};
  const card      = (c: Card | null, ref?: React.Ref<HTMLDivElement>) => (
    __('div', {className: 'note-card', style: cardStyle, key: c?.key},
      __('header', {className: 'note-card-header'},
        __('span', {className: 'note-card-id'}, c?.label ?? 'X-1'),
        __('span', {className: 'note-card-folder'}, c === null ? '' : folderName(folders, c.note)),
        __('span', {className: 'note-card-date'}, c === null ? '' : c.note.createdAt.slice(0, 10)),
      ),
      __('div', {
        className:               'note-card-body',
        ref,
        dangerouslySetInnerHTML: c === null ? undefined : {__html: c.blocks.join('')},
      }),
    )
  );

  return createPortal(
    __('div', {className: 'note-cards-print', role: 'dialog', 'aria-label': 'Print notes as cards'},
      __('div', {className: 'note-cards-toolbar'},
        __('strong', {}, `${formatCount(notes.length)} ${notes.length === 1 ? 'note' : 'notes'}`,
          cards === null ? '' : ` on ${formatCount(cards.length)} ${cards.length === 1 ? 'card' : 'cards'}`),
        __('select', {
          value:        layout.size,
          'aria-label': 'Card size',
          onChange:     (e: React.ChangeEvent<HTMLSelectElement>) => choose({size: e.target.value as CardSize}),
        }, Object.keys(CARD_SIZES).map((s) => __('option', {key: s, value: s}, `${s.replace('x', '×')} in`))),
        __('select', {
          value:        layout.orientation,
          'aria-label': 'Orientation',
          onChange:     (e: React.ChangeEvent<HTMLSelectElement>) => choose({orientation: e.target.value as CardOrientation}),
        }, __('option', {value: 'landscape'}, 'Landscape'), __('option', {value: 'portrait'}, 'Portrait')),
        __('select', {
          value:        layout.font,
          'aria-label': 'Type size',
          onChange:     (e: React.ChangeEvent<HTMLSelectElement>) => choose({font: e.target.value as FontSize}),
        }, Object.keys(FONT_SIZES).map((f) => __('option', {key: f, value: f}, `${f[0]!.toUpperCase()}${f.slice(1)} type`))),
        __('span', {className: 'spacer'}),
        printed
          ? __('span', {className: 'note-cards-printed'},
            'Printed? ',
            __('button', {
              type: 'button', className: 'primary', disabled: mark.isPending, onClick: () => mark.mutate(),
            }, mark.isPending ? 'Marking…' : 'Mark as printed'),
            __('button', {type: 'button', onClick: onClose}, 'Not now'),
          )
          : __('button', {
            type:      'button',
            className: 'primary',
            disabled:  cards === null,
            onClick:   () => {
              window.print();
              setPrinted(true);
            },
          }, __(Printer, {size: 15, 'aria-hidden': true}), 'Print'),
        __('button', {type: 'button', className: 'note-cards-close', 'aria-label': 'Close', onClick: onClose},
          __(X, {size: 18})),
      ),
      mark.isError && __('p', {className: 'error note-cards-error'}, mark.error.message),
      __('p', {className: 'muted note-cards-hint'},
        `Set the printer's paper to ${layout.size.replace('x', '×')} index cards, ${layout.orientation}, `
        + 'with no margins (or the smallest it allows) and no headers or footers.'),
      // (a card measured, unseen, to lay the notes out on)
      __('div', {className: 'note-card-measure', 'aria-hidden': true}, card(null, measure)),
      __('div', {className: 'note-cards'},
        cards === null ? __('p', {className: 'muted'}, 'Laying out the cards…') : cards.map((c) => card(c))),
    ),
    document.body,
  );
}
