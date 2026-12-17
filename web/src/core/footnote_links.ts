// A page's footnote markers paired with its footnotes, so each can go to the
// other: a marker in the text ("<sup>12</sup>") with the footnote numbered so
// ("<p><sup>12</sup> Ibid.", "<p>12 Ibid.", "<p>12) Ibid.", "<p>* Abelard"),
// the first marker numbered so with the first footnote, the second with the
// second (a page where an article ends and the next starts, numbered from 1
// again). Markers without a footnote (a superscript that isn't one: "1<sup>st
// </sup>"), and footnotes without a marker (one whose marker the OCR missed,
// or carried on from the page before), are left alone. Pure functions; the
// page's elements are the caller's.

const SYMBOLS = '*†‡§¶';

// A marker as compared: its number or symbols, without a ")" or "." after it
export const markerKey = (text: string): string => text.trim().replace(/[).]+$/, '');

// Whether text is a marker: a number of three digits at most, or symbols
export const isMarker = (text: string): boolean => (
  new RegExp(`^(\\d{1,3}|[${ SYMBOLS }]{1,3})$`).test(markerKey(text))
);

// The marker a footnote's text starts with, written out ("12 Ibid." or "12)
// Ibid."), and how long it is; null when it doesn't start with one
export const leadingMarker = (text: string): { key: string, length: number } | null => {
  const m = new RegExp(`^(\\s*)(\\d{1,3}|[${ SYMBOLS }]{1,3})([).]?)(?=\\s)`).exec(text);
  return m === null ? null : { key: m[2]!, length: m[0].length };
};

// The markers' and the footnotes' pairs (by their indexes), given each's key
// in order; null for a footnote without one
export const footnotePairs = (markers: string[], footnotes: (string | null)[]): [number, number][] => {
  const used = new Set<number>();

  return markers.flatMap((marker, i): [number, number][] => {
    const key = markerKey(marker);
    const j   = footnotes.findIndex((f, k) => f !== null && !used.has(k) && markerKey(f) === key);

    if (j < 0) {
      return [];
    }
    else {
      used.add(j);
      return [[i, j]];
    }
  });
};
