// A reader's notes marked on the page they quote: each note's quote found in
// the page's text (its letters and digits, case aside, so spacing, line
// breaks, hyphens and punctuation don't matter; and, when the whole isn't
// found, by its start and end, for a quote read with a few words otherwise,
// as a Kindle's or an OCR's), and marked by the CSS Custom Highlight API,
// which styles ranges of text (::highlight(tl-notes)) without changing the
// page's HTML. Every page shown (a column of each book open) adds its own;
// the active note (pointed at, or chosen) is marked more strongly.

// What's searched: a page's text, its letters and digits lowercased, each
// with the text node and offset it's at
type IndexedText = { key: string, at: { node: Text, offset: number }[] };

const KEY_CHAR = /[\p{L}\p{N}]/u;

// Elements whose text isn't the page's
const SKIPPED = 'script, style, .note-selection-offer';

// A quote's letters and digits, lowercased
export const quoteKey = (text: string): string => (
  [...text].filter((c) => KEY_CHAR.test(c)).join('').toLowerCase()
);

export const indexText = (root: Node): IndexedText => {
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, {
    acceptNode: (n) => (n.parentElement?.closest(SKIPPED) == null ? NodeFilter.FILTER_ACCEPT : NodeFilter.FILTER_REJECT),
  });
  const at: IndexedText['at'] = [];
  let key = '';

  for (let node = walker.nextNode() as Text | null; node !== null; node = walker.nextNode() as Text | null) {
    let offset = 0;
    for (const c of node.data) {
      if (KEY_CHAR.test(c)) {
        // (a letter lowercased may be two: each where the one was)
        for (const l of c.toLowerCase()) {
          key += l;
          at.push({node, offset});
        }
      }
      offset += c.length;
    }
  }
  return {key, at};
};

// The shortest quote marked; how much of one's start and end is looked for
// when the whole isn't found, and how much may be left off either (a
// footnote's marker, a word read otherwise); and how much longer than the
// quote the text between them may be
const MIN_KEY  = 4;
const ENDS     = 30;
const MAX_TRIM = 40;
const STRETCH  = 1.5;

// Where in a page's text a quote is: its first letter's index and its last's
const spanOf = (text: IndexedText, key: string): [number, number] | null => {
  const whole = text.key.indexOf(key);

  if (key.length < MIN_KEY) {
    return null;
  }
  else if (whole >= 0) {
    return [whole, whole + key.length - 1];
  }
  else if (key.length <= (ENDS + MAX_TRIM) * 2) {
    return null;
  }
  else {
    const trims = [...Array(MAX_TRIM + 1).keys()];
    const start = trims.map((t) => text.key.indexOf(key.slice(t, t + ENDS))).find((i) => i >= 0) ?? -1;
    const end   = start < 0
      ? -1
      : trims.map((t) => text.key.indexOf(key.slice(key.length - t - ENDS, key.length - t), start + ENDS))
        .find((i) => i >= 0) ?? -1;

    return start >= 0 && end >= 0 && end + ENDS - start <= key.length * STRETCH
      ? [start, end + ENDS - 1]
      : null;
  }
};

// The range of a page's text a quote is; null when it isn't found
export const rangeOfQuote = (text: IndexedText, quote: string): Range | null => {
  const span = spanOf(text, quoteKey(quote));

  if (span === null) {
    return null;
  }
  else {
    const first = text.at[span[0]]!;
    const last  = text.at[span[1]]!;
    const range = document.createRange();
    range.setStart(first.node, first.offset);
    // (past the last letter: a letter may be two code units)
    range.setEnd(last.node, last.offset + (last.node.data.codePointAt(last.offset)! > 0xFFFF ? 2 : 1));
    return range;
  }
};

// Whether the browser can mark text (every current one; not older ones)
export const canHighlight = (): boolean => typeof CSS !== 'undefined' && 'highlights' in CSS && typeof Highlight === 'function';

// Each page's marks, all of them marked together
const marked = new Map<symbol, { all: Range[], active: Range[] }>();

const markAll = () => {
  const all    = [...marked.values()].flatMap((m) => m.all);
  const active = [...marked.values()].flatMap((m) => m.active);
  CSS.highlights.set('tl-notes', new Highlight(...all));
  CSS.highlights.set('tl-note-active', new Highlight(...active));
};

// Mark a page's notes (owner: the page's), the active one more strongly; none
// to take its marks away
export const markNotes = (owner: symbol, all: Range[], active: Range[]): void => {
  if (canHighlight()) {
    if (all.length === 0 && active.length === 0) {
      marked.delete(owner);
    }
    else {
      marked.set(owner, {all, active});
    }
    markAll();
  }
};

// Where in the page a point (a click's) is: its text node and offset
export const caretAt = (x: number, y: number): { node: Node, offset: number } | null => {
  const position = typeof document.caretPositionFromPoint === 'function' ? document.caretPositionFromPoint(x, y) : null;
  const legacy   = position === null && 'caretRangeFromPoint' in document
    ? (document as Document & { caretRangeFromPoint: (x: number, y: number) => Range | null }).caretRangeFromPoint(x, y)
    : null;

  return position !== null
    ? {node: position.offsetNode, offset: position.offset}
    : legacy === null ? null : {node: legacy.startContainer, offset: legacy.startOffset};
};
