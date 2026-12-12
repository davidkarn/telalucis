// The columns of the Patrologia Latina's scans: each page prints two, numbered
// at its top (its running head "47 HUGONIS DE S. VICTORE OPP. ... 48", or the
// numbers apart from it), the left one odd. Read from the running heads, the
// misread ones put right by their neighbours, and those of pages read without
// them filled in between pages read with them; plates and other pages printed
// without columns have none. Pure functions.
import type { SuryaPage } from '../types.ts';

const text = (html: string) => html.replace(/<[^>]+>/g, ' ').replace(/\s+/g, ' ').trim();

// The left column a page's running head gives, once for each number it
// gives (its left number, or its right one less one); none for none
export const headColumns = (scan: SuryaPage): number[] => {
  const width = scan.image_bbox[2] - scan.image_bbox[0];
  // (a number at the very edge is the facing page's, scanned with it)
  const heads = scan.blocks.filter((b) => (
    b.label === 'PageHeader' && b.bbox[2] > width * 0.04 && b.bbox[0] < width * 0.96
  ));

  return heads.flatMap((b) => {
    const t       = text(b.html);
    const left    = b.bbox[0] < width * 0.35;
    const right   = b.bbox[2] > width * 0.65;
    const alone   = /^(\d{1,4})$/.exec(t);
    const leading = /^(\d{1,4})\b/.exec(t);
    const ending  = /\b(\d{1,4})$/.exec(t);

    if (alone !== null) {
      const n      = Number(alone[1]);
      const centre = (b.bbox[0] + b.bbox[2]) / 2;
      return [centre < width / 2 ? n : n - 1];
    }
    else {
      return [
        ...(leading !== null && left ? [Number(leading[1])] : []),
        ...(ending !== null && right ? [Number(ending[1]) - 1] : []),
      ];
    }
  });
};

// How many pages either side lend a page their readings to choose from
const REACH = 6;
// What a reading costs not read on its page, and changing it from page to
// page: by a little (a plate, or a page printed without columns, put it back
// two) or by much (a misread digit: "4121" for 1121)
const UNREAD = 1;
const STEP   = 2;
const LEAP   = 100;
const SMALL  = 60;

// What a page's column is ahead of twice its place among the scans: the same
// from page to page until a plate or page printed without columns comes
const offsetsOf = (columns: number[], i: number) => columns.map((c) => c - 2 * i);

// Each scan's left column, in order (undefined for a page without columns).
// Each page's columns are read as how far they're ahead of the page's place
// (see offsetsOf), and the pages are given the readings that cost least in
// all (see UNREAD, STEP, LEAP), each chosen from its own and its
// neighbours': a misread page is given its neighbours', and a run of
// misread pages, a digit misread the same on each, theirs too. A page read
// without columns is given them only between pages given the same reading;
// those before the first page read and after the last have none, nor have
// pages scanned twice the second time (reading both columns of a page just
// before them, or a few columns back from it: see withoutRescans).
export const scanColumns = (scans: SuryaPage[]): (number | undefined)[] => {
  const heads   = scans.map(headColumns);
  // (a page reading both its columns as one just before it does is that page scanned again)
  const both    = heads.map((h) => (h.length >= 2 && h.every((c) => c === h[0]) ? h[0] : undefined));
  const again   = both.map((c, i) => c !== undefined && both.slice(Math.max(0, i - RESCANNED / 2), i).includes(c));
  const read    = heads.map((h, i) => (again[i] ? [] : [...new Set(offsetsOf(h, i))]));
  const choices = read.map((_, i) => (
    [...new Set(read.slice(Math.max(0, i - REACH), i + REACH + 1).flat())]
  ));
  const change  = (a: number, b: number) => (a === b ? 0 : Math.abs(a - b) <= SMALL ? STEP : LEAP);
  const miss    = (i: number, o: number) => (read[i]!.length === 0 || read[i]!.includes(o) ? 0 : UNREAD);

  // the least cost of each page's choices, and the choice before it on the way
  const costs: { cost: number, from: number }[][] = [];
  choices.forEach((offsets, i) => {
    costs.push(offsets.map((o) => {
      const before = i === 0 ? [] : costs[i - 1]!.map((c, k) => ({
        cost: c.cost + change(choices[i - 1]![k]!, o), from: k,
      }));
      const best   = before.length === 0
        ? { cost: 0, from: -1 }
        : before.reduce((a, b) => (b.cost < a.cost ? b : a));
      return { cost: best.cost + miss(i, o), from: best.from };
    }));
  });

  // back from the last page, from the cheapest choice of each page the way
  // back is broken at (one with nothing to choose from after it)
  const cheapest = (i: number) => costs[i]!.reduce((a, c, k, all) => (c.cost < all[a]!.cost ? k : a), 0);
  const chosen: (number | undefined)[] = choices.map(() => undefined);
  let at = -1;
  for (let i = choices.length - 1; i >= 0; i--) {
    at        = at === -1 ? cheapest(i) : at;
    chosen[i] = choices[i]![at];
    at        = costs[i]![at]?.from ?? -1;
  }

  const first   = read.findIndex((r) => r.length > 0);
  const last    = read.findLastIndex((r) => r.length > 0);
  const columns = chosen.map((o, i) => {
    const before = chosen[read.slice(0, i).findLastIndex((r) => r.length > 0)];
    const after  = chosen[read.findIndex((r, k) => k > i && r.length > 0)];
    if (o === undefined || i < first || i > last) {
      return undefined;
    }
    else if (again[i] || (read[i]!.length === 0 && before !== after)) {
      return undefined;
    }
    else {
      return o + 2 * i;
    }
  });

  return withoutStrays(withoutRescans(columns));
};

// How many columns read at a volume's beginning may be strays
const STRAYS = 12;

// The columns, those read on the pages before the volume's columns begin
// left out (of the first STRAYS read): those before a lower one, and those
// no page near agrees with (by its offset: see offsetsOf). Digits misread in
// prolegomena numbered in roman numerals (PL 214's Gesta: "XLI" read 32,
// "LXXXIX" 19, "CLI" 10, before column 1), or the columns an Elenchus lists
const withoutStrays = (columns: (number | undefined)[]): (number | undefined)[] => {
  const read    = columns.flatMap((c, k) => (c === undefined ? [] : [{ c, k }]));
  const front   = read.slice(0, STRAYS + 1);
  const before  = front.findLastIndex((r, i) => i > 0 && r.c < read[i - 1]!.c);
  const alone   = (r: { c: number, k: number }) => !read.some((o) => (
    o.k !== r.k && Math.abs(o.k - r.k) <= REACH && o.c - 2 * o.k === r.c - 2 * r.k
  ));
  const strays  = new Set([
    ...read.slice(0, Math.max(0, before)),
    ...front.slice(0, STRAYS).filter(alone),
  ].map((r) => r.k));

  return columns.map((c, k) => (strays.has(k) ? undefined : c));
};

// How far back a page scanned again may be
const RESCANNED = 8;

// The columns, those of a page scanned again (a few columns back from the
// page before it) left out: the first scan of it is kept
const withoutRescans = (columns: (number | undefined)[]): (number | undefined)[] => {
  let previous: number | undefined;
  return columns.map((c) => {
    if (c !== undefined && previous !== undefined && c <= previous && previous - c <= RESCANNED) {
      return undefined;
    }
    else {
      previous = c ?? previous;
      return c;
    }
  });
};

// A column's page: the scan of it among the scans' columns (see scanColumns),
// undefined for none
export const scanOfColumn = (columns: (number | undefined)[], column: number): number | undefined => {
  const at = columns.findIndex((c) => c === column || c === column - 1);
  return at === -1 ? undefined : at;
};
