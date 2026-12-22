// A book's reading sections: the stretches of pages a reader reading it by
// section (rather than a page at a time) is shown at once. They follow its
// table of contents (how its pages are cited: questions, chapters), or else
// its headings (SectionHeader blocks, nested by their h1-h6 level), going down
// the tree as far as needed for each to be short enough to read at once
// (MAX_SECTION_TEXT, by the text on its pages), a section too long even so
// cut into parts, and those too short run together. A page where one section
// ends and the next starts, partway down, is in both, each section saying
// where on it it starts or ends when it's found by a heading (a scanned
// book's), so that page is shown only in part. A book with fewer than two
// sections has none: it's read a page at a time. Pure functions; the pages'
// text lengths and headings are read by model/book_layouts.ts.
import type { ContentsEntry } from './contents.ts';
import type { CitationPart } from './summa_thml.ts';

// title: the section's (its heading's, its part's name), '' for what comes
// before the first. part: of a section cut into parts, which, of how many.
// startPosition: the position (page_blocks.position) on its first page of the
// block it starts with, its heading, when it starts partway down the page
// after another's text; endPosition: on its last page, of the next one's
// heading, where it ends partway down the page. Without them, it has those
// pages whole (a section from the contents is never cut in a page).
export type ReadingSection = {
  title: string,
  part?: { number: number, of: number },
  firstPageId: number,
  lastPageId: number,
  startPosition?: number,
  endPosition?: number,
};

// textLength: the length of the page's text (its blocks' HTML, but its
// running heads and footers)
export type SectionPage = { pageNumber: number, textLength: number };

// A SectionHeader block, in reading order. position: its page_blocks.position.
// first: nothing comes before it on its page (its running head aside).
// afterHeading: a heading comes right before it, on its page.
export type SectionHeading = {
  pageNumber: number, position: number, html: string, first: boolean, afterHeading: boolean,
};

// The most text a section has (about a dozen pages), unless it's a single
// page; and the least a section has unless it's run together with the next
export const MAX_SECTION_TEXT = 40_000;
export const MIN_SECTION_TEXT = 8_000;

// What a page counts for at least: a plate, a blank page, a page whose text
// isn't known
const MIN_PAGE_TEXT = 300;

// A part of the book's tree: a contents entry or a heading. start: the index
// of the page it starts on. atTop: it starts at the top of that page, nothing
// of the part before it on the page. position: a heading's, on that page.
type Node = {
  title: string, start: number, atTop: boolean, level: number, children: Node[], position?: number,
};

// Where in its first and last pages a stretch starts and ends (see
// ReadingSection's startPosition and endPosition): undefined for the page's
// top and its end
type Bounds = { start?: number, end?: number };

// A stretch of pages, by their indexes (`from` to `to`, both in), and where in
// the first and last it starts and ends
type Span = Bounds & { title: string, from: number, to: number, part?: { number: number, of: number } };

const textOf = (html: string) => html.replace(/<[^>]*>/g, ' ').replace(/\s+/g, ' ').trim();

const capitalized = (s: string) => s.charAt(0).toUpperCase() + s.slice(1);

// ---------------------------------------------------------------------------
// The tree
// ---------------------------------------------------------------------------

const startsWithParts = (parts: CitationPart[] | undefined, path: CitationPart[]) => (
  parts !== undefined && path.every((p, i) => parts[i]?.type === p.type && parts[i]?.value === p.value)
);

// The contents' entries as the tree's parts, each titled after those above it
// ("Book 2, Chapter 1": chapters are numbered again in each book). An entry
// starts at the top of its page when the page's first parts are its own
// (cited: the book's cited pages' parts, in page order).
const contentsTree = (
  entries: ContentsEntry[], index: Map<number, number>, cited: { pageId: number, parts: CitationPart[] }[],
): Node[] => {
  const firstParts = cited.reduce((m, c) => (m.has(c.pageId) ? m : m.set(c.pageId, c.parts)), new Map<number, CitationPart[]>());

  const nodesOf = (es: ContentsEntry[], path: CitationPart[], above: string): Node[] => es.flatMap((e) => {
    const start = index.get(e.pageId);
    const parts = [...path, { type: e.partType, value: Number(e.partValue) }];
    const own   = e.label ?? `${ capitalized(e.partType) } ${ e.partValue }`;
    const title = above.length > 0 ? `${ above }, ${ own }` : own;

    if (start === undefined) {
      return [];
    }
    else {
      return [{
        title,
        start,
        atTop:    startsWithParts(firstParts.get(e.pageId), parts),
        level:    parts.length,
        children: nodesOf(e.childEntries, parts, title),
      }];
    }
  });

  return nodesOf(entries, [], '');
};

// A heading's level: its h1-h6 tag's number, 3 (the commonest) when it has none
const headingLevel = (html: string) => Number(/^\s*<h([1-6])/i.exec(html)?.[1] ?? 3);

// Not a heading of the book's own: a page number or a mark alone, or a running
// head OCR'd as a heading (the same heading atop three pages or more)
const notOwnHeadings = (headings: SectionHeading[]): ((h: SectionHeading) => boolean) => {
  const tops   = headings.filter((h) => h.first).map((h) => textOf(h.html).toLowerCase());
  const counts = tops.reduce((m, t) => m.set(t, (m.get(t) ?? 0) + 1), new Map<string, number>());

  return (h) => {
    const text = textOf(h.html);
    return !/\p{L}{2}/u.test(text)
      || /^[[(]?\s*[ivxlc]{1,7}\s*[\])]?\.?$/i.test(text)
      || (h.first && (counts.get(text.toLowerCase()) ?? 0) >= 3);
  };
};

// The headings as the tree's parts, each in the nearest one before it of a
// higher level; a heading right after another ("CHAPTER III" / "The Will")
// adding to its title. One with only headings left out before it on its page
// starts at the page's top.
const headingTree = (headings: SectionHeading[], index: Map<number, number>): Node[] => {
  const skipped       = notOwnHeadings(headings);
  const roots: Node[] = [];
  let open: Node[]    = [];
  let last: Node | null = null;
  // the page whose headings so far, from its top, have all been left out
  let skippedFrom: number | null = null;

  for (const h of headings) {
    const start = index.get(h.pageNumber);
    const title = textOf(h.html);
    const first = h.first || (h.afterHeading && skippedFrom === h.pageNumber);

    if (start === undefined || skipped(h)) {
      skippedFrom = first ? h.pageNumber : null;
      continue;
    }
    else if (last !== null && h.afterHeading && last.start === start) {
      last.title = `${ last.title } — ${ title }`;
    }
    else {
      const level = headingLevel(h.html);
      const node: Node = { title, start, atTop: first, level, children: [], position: h.position };
      open        = open.filter((n) => n.level < level);
      (open.at(-1)?.children ?? roots).push(node);
      open        = [...open, node];
      last        = node;
    }
    skippedFrom = null;
  }

  return roots;
};

// ---------------------------------------------------------------------------
// The sections
// ---------------------------------------------------------------------------

// How much text pages `from` to `to` have, by the sums of their lengths before
// each (sums[i]: of the pages before page i)
const textBetween = (sums: number[]) => (from: number, to: number) => sums[to + 1]! - sums[from]!;

// A stretch's bounds, those undefined left out
const boundsOf = ({ start, end }: Bounds): Bounds => ({
  ...(start === undefined ? {} : { start }), ...(end === undefined ? {} : { end }),
});

// The section titled so of pages `from` to `to` (starting and ending in them
// at `bounds`), cut into parts when it's too long: as many as it takes, about
// as long as each other, at pages
const cutIntoParts = (
  title: string, from: number, to: number, text: (from: number, to: number) => number, bounds: Bounds = {},
): Span[] => {
  const count = Math.min(to - from + 1, Math.ceil(text(from, to) / MAX_SECTION_TEXT));

  if (count <= 1) {
    return [{ title, from, to, ...boundsOf(bounds) }];
  }
  else {
    const each  = text(from, to) / count;
    const spans: Span[] = [];
    let start   = from;
    for (let k = 1; k < count; k++) {
      // the last page of part k: where the text so far comes closest to k parts'
      let end = start;
      while (end + 1 < to - (count - k - 1) && Math.abs(text(from, end + 1) - k * each) <= Math.abs(text(from, end) - k * each)) {
        end++;
      }
      spans.push({
        title, from: start, to: end, part: { number: k, of: count }, ...boundsOf({ start: k === 1 ? bounds.start : undefined }),
      });
      start = end + 1;
    }
    return [...spans, { title, from: start, to, part: { number: count, of: count }, ...boundsOf({ end: bounds.end }) }];
  }
};

// Where a part before `next` ends: on the page before next's, else (next
// starting partway down a page) on next's page
const endBefore = (next: Node) => (next.atTop ? next.start - 1 : next.start);

// Where in that last page it ends: before next's heading, when next starts
// partway down it (undefined: at the page's end, or not known)
const endAt = (next: Node) => (next.atTop ? undefined : next.position);

// Where a part starts in its first page: at its heading, when it starts
// partway down the page
const startAt = (node: Node) => (node.atTop ? undefined : node.position);

// A part's sections, pages `from` to `to` (bounds: where it starts and ends in
// them): the part whole if it's short enough (or has no parts under it), else
// what comes before its first part under it and then those parts' sections
// (the first starting where the part does when nothing comes before it, so
// the part's heading isn't left out)
const sectionsOf = (
  node: Pick<Node, 'title' | 'children'>, from: number, to: number, text: (from: number, to: number) => number,
  bounds: Bounds,
): Span[] => {
  const first = node.children[0];

  if (first === undefined || text(from, to) <= MAX_SECTION_TEXT) {
    return cutIntoParts(node.title, from, to, text, bounds);
  }
  else if (first.start > from) {
    return [
      ...cutIntoParts(node.title, from, Math.max(from, endBefore(first)), text, { start: bounds.start, end: endAt(first) }),
      ...siblingSections(node.children, to, text, bounds.end),
    ];
  }
  else {
    return siblingSections(node.children, to, text, bounds.end, { start: bounds.start });
  }
};

// Parts side by side, each to where the next starts, the last to `to` (ending
// there at `end`); the first starting at firstStart's start when it's given,
// else at its own
const siblingSections = (
  nodes: Node[], to: number, text: (from: number, to: number) => number, end?: number,
  firstStart?: { start?: number },
): Span[] => (
  nodes.flatMap((n, k) => {
    const next  = nodes[k + 1];
    const last  = next === undefined ? to : Math.min(to, Math.max(n.start, endBefore(next)));
    const start = k === 0 && firstStart !== undefined ? firstStart.start : startAt(n);
    return sectionsOf(n, n.start, last, text, { start, end: next === undefined ? end : endAt(next) });
  })
);

// The sections with those too short run into the next (or the one before),
// as long as the two together aren't too long, and not across the start of a
// volume (volumeStarts: the indexes of the volumes' first pages)
const runTogether = (spans: Span[], text: (from: number, to: number) => number, volumeStarts: number[]): Span[] => (
  spans.reduce<Span[]>((kept, s) => {
    const before  = kept.at(-1);
    const short   = before !== undefined && (text(before.from, before.to) < MIN_SECTION_TEXT || text(s.from, s.to) < MIN_SECTION_TEXT);
    const fits    = before !== undefined && text(before.from, s.to) <= MAX_SECTION_TEXT;
    const crosses = before !== undefined && volumeStarts.some((v) => v > before.from && v <= s.from);

    if (before !== undefined && before.part === undefined && s.part === undefined && short && fits && !crosses) {
      return [...kept.slice(0, -1), {
        title: before.title.length > 0 ? before.title : s.title,
        from:  before.from,
        to:    s.to,
        ...boundsOf({ start: before.start, end: s.end }),
      }];
    }
    else {
      return [...kept, s];
    }
  }, [])
);

// The reading sections of a book with these pages (in page order), from its
// contents (when it has any; cited: its cited pages' parts, in page order),
// else its headings. volumeFirstPages: its volumes' first pages, no section
// running into another volume. [] for a book with fewer than two.
export const readingSectionsOf = (
  pages: SectionPage[],
  contents: ContentsEntry[],
  cited: { pageId: number, parts: CitationPart[] }[],
  headings: SectionHeading[],
  volumeFirstPages: number[] = [],
): ReadingSection[] => {
  const index = new Map(pages.map((p, i) => [p.pageNumber, i]));
  const sums  = pages.reduce((s, p) => [...s, s.at(-1)! + Math.max(MIN_PAGE_TEXT, p.textLength)], [0]);
  const text  = textBetween(sums);
  const roots = contents.length > 0 ? contentsTree(contents, index, cited) : headingTree(headings, index);
  const first = roots[0];

  if (first === undefined) {
    return [];
  }
  else {
    const last         = pages.length - 1;
    // what comes before the first part (a title page, a preface); when nothing does, the first
    // part from the top of the first page
    const front        = first.start > 0 ? cutIntoParts('', 0, Math.max(0, endBefore(first)), text, { end: endAt(first) }) : [];
    const volumeStarts = volumeFirstPages.flatMap((id) => index.get(id) ?? []);
    const parts        = siblingSections(roots, last, text, undefined, front.length > 0 ? undefined : {});
    const spans        = runTogether([...front, ...parts], text, volumeStarts);

    return spans.length < 2 ? [] : spans.map((s) => ({
      title:       s.title,
      ...(s.part === undefined ? {} : { part: s.part }),
      firstPageId: pages[s.from]!.pageNumber,
      lastPageId:  pages[s.to]!.pageNumber,
      ...(s.start === undefined ? {} : { startPosition: s.start }),
      ...(s.end === undefined ? {} : { endPosition: s.end }),
    }));
  }
};
