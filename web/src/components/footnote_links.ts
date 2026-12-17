// A page's footnote markers linked with its footnotes (see core/footnote_links.ts): clicking a
// marker in the text scrolls to its footnote, and clicking the footnote's number scrolls back to
// the marker, the one gone to marked for a moment; and a footnote shown beside its marker while
// the mouse is on it (useFootnotePreview). Done to the page's elements once they're
// shown, without changing its HTML (or its text: notes are found in it, see page_notes.ts), the
// number a footnote starts with put in a span of its own when it isn't a <sup>.
import { createElement as __, useCallback, useEffect, useState, type RefObject } from 'react'
import { footnotePairs, isMarker, leadingMarker } from '../core/footnote_links'
import './footnote_links.scss'

// The blocks whose superscripts may be markers: the text's, not its footnotes, running heads
// or footers
const TEXT_SUPS = '.block:not(.block-Footnote):not(.block-PageHeader):not(.block-PageFooter) sup';

// A footnote's number, and the element holding it: its leading <sup>, or a span made around
// the number its first text starts with (kept, linked again with the same HTML); null for a
// footnote paragraph without one
const footnoteNumber = (p: HTMLElement): { key: string, el: HTMLElement } | null => {
  const first = [...p.childNodes].find((n) => n.nodeType !== Node.TEXT_NODE || (n.textContent ?? '').trim().length > 0);

  if (first instanceof HTMLElement && (first.tagName === 'SUP' || first.classList.contains('footnote-number'))
    && isMarker(first.textContent ?? '')) {
    return { key: first.textContent ?? '', el: first };
  }
  else if (first instanceof Text) {
    const lead = leadingMarker(first.data);
    if (lead === null) {
      return null;
    }
    else {
      const start = first.data.length - first.data.trimStart().length;
      const rest  = first.splitText(lead.length);
      const own   = first.splitText(start);
      const span  = document.createElement('span');
      span.className = 'footnote-number';
      rest.before(span);
      span.append(own);
      return { key: lead.key, el: span };
    }
  }
  else {
    return null;
  }
};

const flash = (el: HTMLElement) => {
  el.classList.remove('footnote-flash');
  // restarted when it's gone to again
  void el.offsetWidth;
  el.classList.add('footnote-flash');
};

// Each marker's footnote, and each footnote's number's marker, of every page shown
const links = new WeakMap<HTMLElement, HTMLElement>();

// Link the footnote markers in a page's text (`text`) with its footnotes (in `notes`: the
// same element, the footnotes shown under the text, or another, read by section: see
// SectionNotes in book_page.ts). Returns what unlinks them.
export const linkFootnotes = (text: Element, notes: Element): (() => void) => {
  const markers    = [...text.querySelectorAll<HTMLElement>(TEXT_SUPS)].filter((s) => isMarker(s.textContent ?? ''));
  const paragraphs = [...notes.querySelectorAll<HTMLElement>('.block-Footnote p')];
  const numbers    = paragraphs.map(footnoteNumber);
  const pairs      = footnotePairs(markers.map((m) => m.textContent ?? ''), numbers.map((n) => n?.key ?? null));

  for (const [i, j] of pairs) {
    const marker = markers[i]!;
    const number = numbers[j]!.el;
    const note   = paragraphs[j]!;
    marker.classList.add('footnote-ref');
    number.classList.add('footnote-back');
    note.classList.add('footnote-note');
    for (const [el, label] of [[marker, `Footnote ${ marker.textContent }`], [number, 'Back to the text']] as const) {
      el.setAttribute('role', 'link');
      el.setAttribute('tabindex', '0');
      el.setAttribute('aria-label', label);
    }
    links.set(marker, note);
    links.set(number, marker);
  }

  return () => {
    for (const [i, j] of pairs) {
      links.delete(markers[i]!);
      links.delete(numbers[j]!.el);
    }
  };
};

// Whether the window is scrolling to a footnote or back (till the scroll ends, or a moment
// after it started when it doesn't): the pages scrolled past on the way aren't being read
let jumping = false;
export const isJumpingToFootnote = (): boolean => jumping;

const JUMP_MOST_MS = 1500;

const startJump = () => {
  const done = () => {
    jumping = false;
  };
  jumping = true;
  window.addEventListener('scrollend', done, {once: true});
  setTimeout(done, JUMP_MOST_MS);
};

// What a click, or Enter or space, on a marker or a footnote's number does: go to the other,
// marking it for a moment. Whether it went (and the event is done with).
export const goToFootnote = (e: React.MouseEvent | React.KeyboardEvent): boolean => {
  const from = (e.target as HTMLElement).closest?.('.footnote-ref, .footnote-back');
  const to   = from instanceof HTMLElement ? links.get(from) : undefined;
  const key  = !('key' in e) || e.key === 'Enter' || e.key === ' ';

  if (to === undefined || !key) {
    return false;
  }
  else {
    e.preventDefault();
    startJump();
    to.scrollIntoView({block: 'center', behavior: 'smooth'});
    flash(to);
    (to.matches('.footnote-note') ? to.querySelector<HTMLElement>('.footnote-back') ?? to : to).focus({preventScroll: true});
    return true;
  }
};

// Link the markers in the page shown in `container` with its footnotes under it, again
// whenever `page` (what it shows) changes; goToFootnote handles a click or a key on one
export const useFootnoteLinks = (container: RefObject<HTMLElement | null>, page: unknown) => {
  useEffect(() => {
    const root = container.current;
    return root === null ? undefined : linkFootnotes(root, root);
  }, [container, page]);

  return goToFootnote;
};

// A footnote shown beside its marker while the pointer is on it (a mouse's, not a finger's: a
// tap goes to the footnote), so it can be read without going to it: its HTML (as it's shown,
// already made safe) and where it goes
type Preview = { html: string, top: number, left: number, below: boolean };

// The preview's widest, and its distance from the marker and the window's edges, in pixels
const PREVIEW_WIDTH = 448;
const PREVIEW_GAP   = 8;

// The footnote previewed, and the handlers showing it, for the element holding the markers
export const useFootnotePreview = () => {
  const [preview, setPreview] = useState<Preview | null>(null);

  useEffect(() => {
    if (preview === null) {
      return;
    }
    else {
      const hide = () => setPreview(null);
      window.addEventListener('scroll', hide, {passive: true, once: true});
      return () => window.removeEventListener('scroll', hide);
    }
  }, [preview]);

  const onPointerOver = useCallback((e: React.PointerEvent) => {
    const marker = (e.target as HTMLElement).closest?.('.footnote-ref');
    const note   = marker instanceof HTMLElement ? links.get(marker) : undefined;

    if (e.pointerType === 'mouse' && marker instanceof HTMLElement && note !== undefined) {
      const at    = marker.getBoundingClientRect();
      // below the marker, unless it's low in the window
      const below = at.bottom < window.innerHeight * 0.6;
      const left  = Math.max(PREVIEW_GAP, Math.min(at.left - 24, window.innerWidth - PREVIEW_WIDTH - PREVIEW_GAP));
      setPreview({
        html: note.innerHTML,
        top:  below ? at.bottom + PREVIEW_GAP : at.top - PREVIEW_GAP,
        left,
        below,
      });
    }
  }, []);

  const onPointerOut = useCallback((e: React.PointerEvent) => {
    if ((e.target as HTMLElement).closest?.('.footnote-ref')) {
      setPreview(null);
    }
  }, []);

  const element = preview === null ? null : __('div', {
    className:               'footnote-preview' + (preview.below ? '' : ' above'),
    'aria-hidden':           true,
    style:                   {top: preview.top, left: preview.left, maxWidth: PREVIEW_WIDTH},
    dangerouslySetInnerHTML: {__html: preview.html},
  });

  return { onPointerOver, onPointerOut, hide: () => setPreview(null), element };
};
