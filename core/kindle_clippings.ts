// A Kindle's clippings ("My Clippings.txt"), kept as a reader's notes (see
// model/kindle_clippings.ts, api/kindle_import.service.ts and
// migrations/0052_create_kindle_clippings.ts). Pure functions.
//
// The file is a list of entries, each ended by a line of "==========":
//
//   Summa Theologiae (Thomas Aquinas)
//   - Your Highlight on page 12 | Location 170-172 | Added on Tuesday, March 5, 2024 10:12:33 AM
//
//   the text highlighted
//
// A Kindle only ever adds to it: a note changed, or a highlight made longer,
// is a new entry (the note at the same location, the highlight overlapping
// the old), and one deleted stays. So the latest of the entries that overlap
// is the one kept, and one no longer in the file isn't deleted. A note typed
// on a highlight is its own entry, at the location the highlight ends; the
// two make one clipping (the note of the app: the highlight its quote, the
// note its body). Bookmarks are left out. Pages and locations are the
// Kindle's own (an e-book with no page list has pages it works out), so a
// clipping's page in a book held is found by its text.
import { plainQuote } from './notes.ts';

export type ClippingKind = 'highlight' | 'note' | 'bookmark';

// An entry of the file as it's written
export type ClippingEntry = {
  title: string,
  author: string,
  kind: ClippingKind,
  // the Kindle's page ("12", "xiv"); null when it gives none
  page: string | null,
  locationStart: number | null,
  locationEnd: number | null,
  // ISO; the Kindle's local time, taken for UTC
  addedAt: string | null,
  text: string,
};

// A highlight with the note typed on it, or a note on its own (quote ''),
// as it's kept. key: what it's known by from one reading of the file to the
// next, its book as the Kindle names it and where it starts there.
export type Clipping = {
  key: string,
  title: string,
  author: string,
  page: string | null,
  locationStart: number | null,
  locationEnd: number | null,
  addedAt: string | null,
  quote: string,
  body: string,
};

// The longest quote and note a note keeps (MAX_QUOTE_LENGTH and
// MAX_NOTE_LENGTH in core/notes.ts)
const MAX_QUOTE_LENGTH = 10_000;
const MAX_BODY_LENGTH  = 20_000;

const ENTRY_END = /\r?\n?==========\s*(?:\r?\n|$)/;

const MONTHS = [
  'january', 'february', 'march', 'april', 'may', 'june', 'july', 'august', 'september',
  'october', 'november', 'december',
];

// "Sunday, December 6, 2026 10:18:35 PM" as "2026-12-06T22:18:35.000Z"; null
// for one that isn't a date
export const addedAtOf = (raw: string): string | null => {
  const m     = /([a-z]+) (\d{1,2}), (\d{4}),? (\d{1,2}):(\d{2})(?::(\d{2}))?\s*([ap]m)?/i.exec(raw);
  const month = m === null ? -1 : MONTHS.indexOf(m[1]!.toLowerCase());

  if (m === null || month < 0) {
    return null;
  }
  else {
    const hour12 = Number(m[4]) % 12;
    const hour   = m[7] === undefined
      ? Number(m[4])
      : hour12 + (m[7].toLowerCase() === 'pm' ? 12 : 0);
    return new Date(Date.UTC(
      Number(m[3]), month, Number(m[2]), hour, Number(m[5]), Number(m[6] ?? 0),
    )).toISOString();
  }
};

// A book's line, "Title (Author)", as its title and author: the author is in
// the last brackets (which may hold brackets of their own: "(Taunton,
// Ethelred L. (Ethelred Luke), 1857-1907)")
export const titleAndAuthorOf = (line: string): { title: string, author: string } => {
  const text = line.replace(/^\uFEFF/, '').trim();
  let depth  = 0;
  let open   = -1;

  if (text.endsWith(')')) {
    for (let i = text.length - 1; i >= 0 && open < 0; i--) {
      depth += text[i] === ')' ? 1 : text[i] === '(' ? -1 : 0;
      open   = depth === 0 ? i : -1;
    }
  }

  const title = open > 0 ? text.slice(0, open).trim() : '';
  return title.length > 0
    ? { title, author: text.slice(open + 1, -1).trim() }
    : { title: text, author: '' };
};

const kindOf = (meta: string): ClippingKind | undefined => {
  const m = /your (highlight|note|bookmark)/i.exec(meta);
  return m === null ? undefined : m[1]!.toLowerCase() as ClippingKind;
};

// An entry's text; undefined for one that isn't an entry (or is in a
// Kindle's other languages, not read yet)
const entryOf = (raw: string): ClippingEntry | undefined => {
  const lines    = raw.replace(/^\uFEFF/, '').replace(/^\s*\r?\n/, '').split(/\r?\n/);
  const meta     = lines[1] ?? '';
  const kind     = kindOf(meta);
  const location = /location (\d+)(?:\s*-\s*(\d+))?/i.exec(meta);
  const page     = /page ([^\s|]+)/i.exec(meta);
  const added    = /added on (.*)$/i.exec(meta);

  if (kind === undefined || (lines[0] ?? '').trim().length === 0) {
    return undefined;
  }
  else {
    const start = location === null ? null : Number(location[1]);
    return {
      ...titleAndAuthorOf(lines[0]!),
      kind,
      page:          page === null ? null : page[1]!,
      locationStart: start,
      locationEnd:   location === null ? null : Number(location[2] ?? location[1]),
      addedAt:       added === null ? null : addedAtOf(added[1]!),
      text:          lines.slice(2).join('\n').trim(),
    };
  }
};

// The file's entries, in its order (the order they were made); and how many
// of its entries couldn't be read
export const parseClippings = (text: string): { entries: ClippingEntry[], unread: number } => {
  const raws    = text.split(ENTRY_END).filter((r) => r.trim().length > 0);
  const entries = raws.map(entryOf);
  return {
    entries: entries.filter((e) => e !== undefined),
    unread:  entries.filter((e) => e === undefined).length,
  };
};

// What a book is known by on the Kindle: its title and author
export const bookKeyOf = (c: { title: string, author: string }): string => `${ c.title }\u001F${ c.author }`;

// Two clippings' locations overlap (each with some)
const overlaps = (
  a: { locationStart: number | null, locationEnd: number | null },
  b: { locationStart: number | null, locationEnd: number | null },
): boolean => (
  a.locationStart !== null && a.locationEnd !== null && b.locationStart !== null && b.locationEnd !== null
    && a.locationStart <= b.locationEnd && b.locationStart <= a.locationEnd
);

const cleanQuote = (text: string): string => plainQuote(text).slice(0, MAX_QUOTE_LENGTH);
const cleanBody  = (text: string): string => text.trim().slice(0, MAX_BODY_LENGTH);

// A clipping's key: its book, and where it starts (a note on its own: where
// it is; with no location, its page and the start of its text)
const keyOf = (e: ClippingEntry): string => {
  const at = e.locationStart !== null
    ? `L${ e.locationStart }`
    : `P${ e.page ?? '' }:${ cleanQuote(e.text).slice(0, 40) }`;
  return `${ bookKeyOf(e) }\u001F${ e.kind === 'note' ? 'N' : 'H' }${ at }`;
};

const highlightOf = (e: ClippingEntry): Clipping => ({
  key:           keyOf(e),
  title:         e.title,
  author:        e.author,
  page:          e.page,
  locationStart: e.locationStart,
  locationEnd:   e.locationEnd,
  addedAt:       e.addedAt,
  quote:         cleanQuote(e.text),
  body:          '',
});

// The highlight a note at a location is typed on: the one ending there, else
// one holding it; with no location, the latest on its page
const highlightNoted = (highlights: Clipping[], note: ClippingEntry): Clipping | undefined => {
  const at = note.locationStart;

  return at === null
    ? highlights.findLast((h) => h.locationStart === null && note.page !== null && h.page === note.page)
    : highlights.find((h) => h.locationEnd === at)
      ?? highlights.find((h) => h.locationStart !== null && h.locationEnd !== null
        && h.locationStart <= at && at <= h.locationEnd);
};

// One book's entries, in the order they were made, as its clippings: a
// highlight overlapping one before it takes its place (keeping its key), and
// each note goes with its highlight, the latest at a place kept
const bookClippings = (entries: ClippingEntry[]): Clipping[] => {
  const highlights: Clipping[] = [];
  const lone                   = new Map<string, Clipping>();

  for (const e of entries.filter((x) => x.kind === 'highlight')) {
    const key  = keyOf(e);
    const i    = highlights.findIndex((h) => h.key === key || overlaps(h, e));
    const made = highlightOf(e);

    if (i >= 0) {
      highlights[i] = { ...made, key: highlights[i]!.key };
    }
    else {
      highlights.push(made);
    }
  }

  for (const e of entries.filter((x) => x.kind === 'note')) {
    const noted = highlightNoted(highlights, e);

    if (noted !== undefined) {
      noted.body = cleanBody(e.text);
    }
    else {
      lone.set(keyOf(e), { ...highlightOf(e), quote: '', body: cleanBody(e.text) });
    }
  }

  return [...highlights, ...lone.values()].filter((c) => c.quote.length > 0 || c.body.length > 0);
};

// The file's entries as clippings, a book's together, in the order the
// books first come in it (bookmarks left out)
export const mergeClippings = (entries: ClippingEntry[]): Clipping[] => (
  [...Map.groupBy(entries.filter((e) => e.kind !== 'bookmark'), bookKeyOf).values()].flatMap(bookClippings)
);

// A clipping as it was kept the last time: its row's id, and its note's
// (null: the reader deleted the note)
export type StoredClipping = Omit<Clipping, 'addedAt'> & { id: string, noteId: string | null };

export type SyncStep =
  | { create: Clipping }
  | { update: Clipping, id: string, noteId: string, quoteChanged: boolean, bodyChanged: boolean }
  | { unchanged: Clipping, id: string, noteId: string }
  // its note was deleted: not made again
  | { deleted: Clipping, id: string };

// What's done with each clipping of the file, given those kept before: one
// kept before (by its key, else by its book and overlapping location) is
// left alone when it's as it was, changed when not, and not made again when
// its note was deleted; any other is made
export const planSync = (stored: StoredClipping[], clippings: Clipping[]): SyncStep[] => {
  const byKey   = new Map(stored.map((s) => [s.key, s]));
  const claimed = new Set<string>();

  return clippings.map((c): SyncStep => {
    const keyed = byKey.get(c.key);
    const found = keyed !== undefined && !claimed.has(keyed.id)
      ? keyed
      : stored.find((s) => !claimed.has(s.id) && bookKeyOf(s) === bookKeyOf(c) && overlaps(s, c));

    if (found === undefined) {
      return { create: c };
    }
    else {
      claimed.add(found.id);
      const quoteChanged = found.quote !== c.quote;
      const bodyChanged  = found.body !== c.body;
      const same         = !quoteChanged && !bodyChanged && found.key === c.key && found.page === c.page
        && found.locationStart === c.locationStart && found.locationEnd === c.locationEnd;

      if (found.noteId === null) {
        return { deleted: c, id: found.id };
      }
      else if (same) {
        return { unchanged: c, id: found.id, noteId: found.noteId };
      }
      else {
        return { update: c, id: found.id, noteId: found.noteId, quoteChanged, bodyChanged };
      }
    }
  });
};

// Finding a clipping's page in a book held

// The fewest words a quote needs for its page to be looked for in the books
// of its title, and in all the books held (fewer would be found by chance)
export const MIN_TITLE_MATCH_WORDS = 4;
export const MIN_TEXT_MATCH_WORDS = 8;

// How much of a quote must be found together for it to be taken as found
// (some is lost to differences in OCR, and to words broken at a line's end)
export const MIN_MATCH_SCORE = 0.5;

// A title's words as compared: lowercase, anything but letters (a-z) and
// numbers as a space (as model/kindle_clippings.ts does in SQL)
export const titleWords = (s: string): string => s.toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim();

// The forms a Kindle's title of a book is compared in: whole, and its main
// title (before a ":" or ";"), what's in brackets left out ("(Penguin
// Classics)")
export const titleForms = (title: string): string[] => {
  const bare = title.replace(/\([^()]*\)/g, ' ');
  const main = bare.split(/[:;]/)[0] ?? bare;
  return [...new Set([titleWords(bare), titleWords(main)])].filter((f) => f.length > 0);
};

// Text's words as compared: letters alone, accents and case gone, a word
// broken at a line's end ("specu- lative") made whole, and footnote markers
// and numbers left out
export const textWords = (text: string): string[] => (
  text
    .normalize('NFKD')
    .replace(/\p{M}/gu, '')
    .toLowerCase()
    .replace(/\[\^\d+\]/g, ' ')
    .replace(/(\p{L})[-­]\s+(\p{L})/gu, '$1$2')
    .split(/[^\p{L}]+/u)
    .filter((w) => w.length > 0)
);

// A quote's words for a text search (tsquery): those of three letters or
// more, at most `limit`
export const searchWordsOf = (quote: string, limit: number): string[] => (
  [...new Set(textWords(quote).filter((w) => w.length >= 3))].slice(0, limit)
);

export type PageText = { pageNumber: number, text: string };

const SHINGLE = 3;

// Where a quote is in a few pages of a book (in order): the page it starts
// on, and how much of it was found there (1: all of it, word for word). The
// quote's runs of three words are each looked for; each found says where the
// quote would start, and the page most of them agree on is taken. Undefined
// when none is found.
export const locateQuote = (
  quote: string, pages: PageText[],
): { pageNumber: number, score: number } | undefined => {
  const quoteWords = textWords(quote);
  const words      = pages.flatMap((p) => textWords(p.text).map((w) => ({ w, page: p.pageNumber })));
  const joined     = ` ${ words.map((x) => x.w).join(' ') } `;
  const exact      = quoteWords.length === 0 ? -1 : joined.indexOf(` ${ quoteWords.join(' ') } `);

  if (quoteWords.length === 0 || words.length === 0) {
    return undefined;
  }
  else if (exact >= 0) {
    // the word the quote starts at: as many as the spaces before it
    const at = joined.slice(0, exact + 1).split(' ').length - 2;
    return { pageNumber: words[at]!.page, score: 1 };
  }
  else if (quoteWords.length < SHINGLE) {
    return undefined;
  }
  else {
    const shingle = (ws: string[], i: number) => ws.slice(i, i + SHINGLE).join(' ');
    const plain   = words.map((x) => x.w);
    const where   = new Map<string, number[]>();

    for (let i = 0; i + SHINGLE <= plain.length; i++) {
      const s = shingle(plain, i);
      where.set(s, [...where.get(s) ?? [], i]);
    }

    const count = quoteWords.length - SHINGLE + 1;
    const votes = new Map<number, number>();

    for (let i = 0; i < count; i++) {
      const pagesVoted = new Set((where.get(shingle(quoteWords, i)) ?? [])
        .map((at) => words[Math.max(0, at - i)]!.page));
      for (const page of pagesVoted) {
        votes.set(page, (votes.get(page) ?? 0) + 1);
      }
    }

    const best = [...votes].sort((a, b) => b[1] - a[1] || a[0] - b[0])[0];
    return best === undefined
      ? undefined
      : { pageNumber: best[0], score: Math.round(best[1] / count * 100) / 100 };
  }
};
