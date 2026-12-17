// A page's footnote markers linked with its footnotes (see core/footnote_links.ts): clicking a
// marker in the text scrolls to its footnote, and clicking the footnote's number scrolls back to
// the marker, the one gone to marked for a moment. Done to the page's elements once they're
// shown, without changing its HTML (or its text: notes are found in it, see page_notes.ts), the
// number a footnote starts with put in a span of its own when it isn't a <sup>.
import { useCallback, useEffect, type RefObject } from 'react'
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

// Link the markers in the page shown in `container` with its footnotes, again whenever `page`
// (what it shows) changes; and what a click or a key on one does: go to the other. The handler
// returns whether it went (and the click is done with).
export const useFootnoteLinks = (container: RefObject<HTMLElement | null>, page: unknown) => {
  useEffect(() => {
    const root = container.current;
    if (root === null) {
      return;
    }
    else {
      const markers   = [...root.querySelectorAll<HTMLElement>(TEXT_SUPS)].filter((s) => isMarker(s.textContent ?? ''));
      const paragraphs = [...root.querySelectorAll<HTMLElement>('.block-Footnote p')];
      const numbers   = paragraphs.map(footnoteNumber);
      const pairs     = footnotePairs(markers.map((m) => m.textContent ?? ''), numbers.map((n) => n?.key ?? null));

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
    }
  }, [container, page]);

  return useCallback((e: React.MouseEvent | React.KeyboardEvent): boolean => {
    const from = (e.target as HTMLElement).closest?.('.footnote-ref, .footnote-back');
    const to   = from instanceof HTMLElement ? links.get(from) : undefined;
    const key  = !('key' in e) || e.key === 'Enter' || e.key === ' ';

    if (to === undefined || !key) {
      return false;
    }
    else {
      e.preventDefault();
      to.scrollIntoView({block: 'center', behavior: 'smooth'});
      flash(to);
      (to.matches('.footnote-note') ? to.querySelector<HTMLElement>('.footnote-back') ?? to : to).focus({preventScroll: true});
      return true;
    }
  }, []);
};

// Each marker's footnote, and each footnote's number's marker, of every page shown
const links = new WeakMap<HTMLElement, HTMLElement>();
