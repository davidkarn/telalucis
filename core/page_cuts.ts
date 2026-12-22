// A page cut where one text ends and another starts partway down it (an
// article of a journal issue starting under the end of the one before: see
// core/journal_articles.ts): its blocks from one position up to another, the
// running heads and footers of the page in either part. A footnote goes with
// the part whose text has its marker ("<sup>12</sup>"); one whose marker is in
// neither (or the OCR lost) goes by where it is, under the page's text: with
// the part that has the page's end. Positions are the blocks' places on the
// page, from 0. The reader cuts a section's pages the same way (see the web's
// core/section_pages.ts). Pure functions.

type Block = { label: string, html: string };

const SYMBOLS = '*†‡§¶';

const stripped = (html: string) => html.replace(/<[^>]*>/g, '');

// A marker as compared: its number or symbols, without a ")" or "." after it
const markerKey = (text: string): string => text.trim().replace(/[).]+$/, '');

const isMarker = (text: string): boolean => new RegExp(`^(\\d{1,3}|[${ SYMBOLS }]{1,3})$`).test(markerKey(text));

// The footnote markers in a block of text
const markersIn = (html: string): string[] => (
  [...html.matchAll(/<sup[^>]*>(.*?)<\/sup>/gis)].map((m) => stripped(m[1]!)).filter(isMarker).map(markerKey)
);

// The numbers a Footnote block's footnotes start with ("<p><sup>12</sup> Ibid.", "<p>12 Ibid.");
// none for a paragraph carrying on a footnote
export const footnoteKeys = (html: string): string[] => (
  html.split(/(?=<p[\s>])/i).flatMap((p) => {
    const sup  = /^\s*<p[^>]*>\s*<sup[^>]*>([^<]*)<\/sup>/i.exec(p);
    const lead = new RegExp(`^\\s*(\\d{1,3}|[${ SYMBOLS }]{1,3})[).]?(?=\\s)`).exec(stripped(p));

    if (sup !== null && isMarker(sup[1]!)) {
      return [markerKey(sup[1]!)];
    }
    else if (lead !== null) {
      return [lead[1]!];
    }
    else {
      return [];
    }
  })
);

const isRunning = (b: Block) => b.label === 'PageHeader' || b.label === 'PageFooter';

// Whether each of a page's blocks is in the part from position `from` up to (not including)
// `to` (see above)
export const inPart = <B extends Block>(blocks: B[], from: number, to: number): boolean[] => {
  const within  = (i: number) => i >= from && i < to;
  const text    = blocks.map((b, i) => ({ b, i })).filter(({ b }) => b.label !== 'Footnote' && !isRunning(b));
  const kept    = new Set(text.filter(({ i }) => within(i)).flatMap(({ b }) => markersIn(b.html)));
  const dropped = new Set(text.filter(({ i }) => !within(i)).flatMap(({ b }) => markersIn(b.html)));

  return blocks.map((b, i) => {
    if (isRunning(b)) {
      return true;
    }
    else if (b.label !== 'Footnote') {
      return within(i);
    }
    else {
      const keys = footnoteKeys(b.html);
      return keys.some((k) => kept.has(k)) || (!keys.some((k) => dropped.has(k)) && within(i));
    }
  });
};

// A page's blocks in the part from position `from` up to (not including) `to`
export const blocksBetween = <B extends Block>(blocks: B[], from: number, to: number): B[] => {
  const kept = inPart(blocks, from, to);
  return blocks.filter((_, i) => kept[i]);
};
