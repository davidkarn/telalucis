// A signed-in reader's notes on the page they're reading: their quotes marked
// on it (see core/note_highlights.ts), and the notes listed beside it, above
// the page's citations. Pointing at a note marks its quote more strongly;
// choosing it scrolls to its quote; clicking a quote marked chooses its note.
import { createElement as __, useEffect, useMemo, useState, type RefObject } from 'react'
import { Link } from 'react-router'
import { NotebookPen, SearchX } from 'lucide-react'
import type { Note } from '../api'
import { caretAt, indexText, markNotes, rangeOfQuote } from '../core/note_highlights'
import { notesPath } from '../core/research'
import { withParam } from '../core/notes'
import { RichText } from './rich_text'
import './page_notes.scss'

// Whether two notes' ranges found are the same (the same notes, at the same
// places), so a search that finds nothing new changes nothing
const sameRanges = (a: Map<string, Range>, b: Map<string, Range>): boolean => (
  a.size === b.size && [...a].every(([id, r]) => {
    const other = b.get(id);
    return other !== undefined && r.startContainer === other.startContainer && r.startOffset === other.startOffset
      && r.endContainer === other.endContainer && r.endOffset === other.endOffset;
  })
);

// The page's notes' quotes in its text (by the note's id: those found),
// marked, the active one more strongly. Found again whenever the page's text
// changes (its Latin words marked once they load, or another page shown).
export const useNoteRanges = (
  container: RefObject<HTMLElement | null>, notes: Note[], activeId: string | null,
): Map<string, Range> => {
  const [ranges, setRanges] = useState<Map<string, Range>>(() => new Map());
  const owner               = useMemo(() => Symbol('page notes'), []);

  useEffect(() => {
    const el  = container.current;
    let frame = 0;
    const find = () => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => {
        const text  = el === null || notes.length === 0 ? null : indexText(el);
        const found = new Map(text === null ? [] : notes.flatMap((n) => {
          const range = n.quote.length > 0 ? rangeOfQuote(text, n.quote) : null;
          return range === null ? [] : [[n.id, range] as const];
        }));
        setRanges((before) => (sameRanges(before, found) ? before : found));
      });
    };
    const observer = new MutationObserver(find);

    find();
    if (el !== null) {
      observer.observe(el, {subtree: true, childList: true, characterData: true});
    }
    return () => {
      observer.disconnect();
      cancelAnimationFrame(frame);
    };
  }, [container, notes]);

  useEffect(() => {
    const active = activeId === null ? undefined : ranges.get(activeId);
    markNotes(owner, [...ranges.entries()].filter(([id]) => id !== activeId).map(([, r]) => r), active === undefined ? [] : [active]);
    return () => markNotes(owner, [], []);
  }, [owner, ranges, activeId]);

  return ranges;
};

// The note whose quote is at a point (a click's); null for none
export const noteAt = (ranges: Map<string, Range>, x: number, y: number): string | null => {
  const caret = caretAt(x, y);

  if (caret === null) {
    return null;
  }
  else {
    const hit = [...ranges.entries()].find(([, range]) => {
      try {
        return range.isPointInRange(caret.node, caret.offset);
      }
      catch {
        return false;
      }
    });
    return hit?.[0] ?? null;
  }
};

const cardId = (noteId: string) => `page-note-${noteId}`;

// Show a note's card in the list (its quote clicked on the page)
export const showNoteCard = (noteId: string): void => {
  document.getElementById(cardId(noteId))?.scrollIntoView({block: 'nearest', behavior: 'smooth'});
};

// Show a note's quote on the page
const showQuote = (range: Range | undefined): void => {
  const at = range?.startContainer;
  (at instanceof Element ? at : at?.parentElement)?.scrollIntoView({block: 'center', behavior: 'smooth'});
};

export function PageNotes({notes, ranges, activeId, bookTitle, onPoint, onChoose}: {
  notes: Note[],
  ranges: Map<string, Range>,
  activeId: string | null,
  bookTitle: string,
  // a note pointed at (null: none), or chosen
  onPoint: (noteId: string | null) => void,
  onChoose: (noteId: string) => void,
}) {
  return (
    __('section', {className: 'page-notes'},
      __('h2', {},
        __(NotebookPen, {size: 16, 'aria-hidden': true}),
        notes.length === 1 ? 'Your note' : `Your notes (${notes.length})`,
      ),
      __('ul', {}, notes.map((note) => (
        __('li', {
          key:          note.id,
          id:           cardId(note.id),
          className:    'page-note' + (note.id === activeId ? ' active' : ''),
          tabIndex:     0,
          onMouseEnter: () => onPoint(note.id),
          onMouseLeave: () => onPoint(null),
          onFocus:      () => onPoint(note.id),
          onBlur:       () => onPoint(null),
          onClick:      (e: React.MouseEvent) => {
            if (!(e.target instanceof Element && e.target.closest('a') !== null)) {
              onChoose(note.id);
              showQuote(ranges.get(note.id));
            }
          },
          onKeyDown:    (e: React.KeyboardEvent) => {
            if (e.key === 'Enter' && e.target === e.currentTarget) {
              onChoose(note.id);
              showQuote(ranges.get(note.id));
            }
          },
        },
          note.title.length > 0 && __('strong', {className: 'page-note-title'}, note.title),
          note.quote.length > 0 && __('blockquote', {}, note.quote),
          note.quote.length > 0 && !ranges.has(note.id) && __('p', {className: 'page-note-unfound'},
            __(SearchX, {size: 12, 'aria-hidden': true}), 'Its quote isn\'t found in the text as shown',
          ),
          note.bodyHtml.length > 0 && __(RichText, {html: note.bodyHtml, className: 'page-note-body'}),
          note.tags.length > 0 && __('div', {className: 'page-note-tags'},
            note.tags.map((t) => __('span', {key: t}, t)),
          ),
        )
      ))),
      __(Link, {
        className: 'page-notes-all',
        to:        `${notesPath(null)}?${withParam(new URLSearchParams(), 'title', bookTitle).toString()}`,
      }, 'Edit in your notes'),
    )
  );
}
