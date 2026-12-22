// A section's own part of its pages, read by section (see BookPageView's
// SectionText): a page it shares with the section before or after it, where
// one ends and the next starts partway down (a scanned book's, found by its
// headings: see ReadingSection's startPosition and endPosition), has only the
// blocks that are its own. On such a page, a footnote goes with the text whose
// marker it has; one whose marker is in neither (or the OCR lost) goes by
// where it is, under the page's text: with the section that has the page's
// end. Pure functions.
import type { BookPage, PageBlock, ReadingSection } from '../api'
import { isMarker, leadingMarker, markerKey } from './footnote_links'

const stripped = (html: string) => html.replace(/<[^>]*>/g, '');

// The footnote markers in a block of text ("<sup>12</sup>")
const markersIn = (html: string): string[] => (
  [...html.matchAll(/<sup[^>]*>(.*?)<\/sup>/gis)]
    .map((m) => stripped(m[1]!))
    .filter(isMarker)
    .map(markerKey)
);

// The numbers a Footnote block's footnotes start with ("<p><sup>12</sup> Ibid.",
// "<p>12 Ibid."); none for paragraphs carrying on a footnote
const footnoteKeys = (html: string): string[] => (
  html.split(/(?=<p[\s>])/i).flatMap((p) => {
    const sup  = /^\s*<p[^>]*>\s*<sup[^>]*>([^<]*)<\/sup>/i.exec(p);
    const lead = leadingMarker(stripped(p));

    if (sup !== null && isMarker(sup[1]!)) {
      return [markerKey(sup[1]!)];
    }
    else if (lead !== null) {
      return [markerKey(lead.key)];
    }
    else {
      return [];
    }
  })
);

// A page's blocks from position `from` up to (not including) `to`: its text's,
// and the footnotes of that text (see above)
export const blocksBetween = (blocks: PageBlock[], from: number, to: number): PageBlock[] => {
  const within  = (b: PageBlock) => b.position >= from && b.position < to;
  const text    = blocks.filter((b) => b.label !== 'Footnote');
  const kept    = new Set(text.filter(within).flatMap((b) => markersIn(b.html)));
  const dropped = new Set(text.filter((b) => !within(b)).flatMap((b) => markersIn(b.html)));

  return blocks.filter((b) => {
    if (b.label !== 'Footnote') {
      return within(b);
    }
    else {
      const keys = footnoteKeys(b.html);
      return keys.some((k) => kept.has(k)) || (!keys.some((k) => dropped.has(k)) && within(b));
    }
  });
};

// The section's pages (pages firstPageId to lastPageId, in order) with only its own blocks:
// its first page's from its startPosition, its last page's up to its endPosition
export const sectionPages = (pages: BookPage[], section: ReadingSection): BookPage[] => (
  pages.map((page) => {
    const from = page.pageNumber === section.firstPageId ? section.startPosition : undefined;
    const to   = page.pageNumber === section.lastPageId ? section.endPosition : undefined;

    if (from === undefined && to === undefined) {
      return page;
    }
    else {
      return { ...page, blocks: blocksBetween(page.blocks, from ?? 0, to ?? Infinity) };
    }
  })
);
