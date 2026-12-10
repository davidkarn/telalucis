// A reader's notes on pages of the library (see pages/notes.ts and
// components/note_selection.ts). Pure functions.
import { match } from 'ts-pattern'

// The longest quote a note keeps (MAX_QUOTE_LENGTH in the API's core/notes.ts)
export const MAX_QUOTE_LENGTH = 10_000;

// Where a note's page is: its printed page number, else (none, or a running
// head taken for one: "QUAESTIONES DISPUTATAE DE ANIMA") its scan's page
export const pagePlace = (p: { printedPageNumber: string, pageNumber: number }): string => {
  const printed = p.printedPageNumber.trim();

  if (/^\d+$/.test(printed)) {
    return `Page ${printed}`;
  }
  else if (printed.length === 0 || printed.length > 24 || /^[^a-z]*[A-Z]{4}[^a-z]*$/.test(printed)) {
    return `Scan page ${p.pageNumber}`;
  }
  else {
    return printed;
  }
};

// Text selected on a page, as it's quoted: its lines' spacing made plain, a
// blank line kept between paragraphs (as the API keeps it)
export const selectedQuote = (text: string): string => (
  text
    .replace(/\r\n?/g, '\n')
    .split(/\n\s*\n/)
    .map((para) => para.replace(/\s+/g, ' ').trim())
    .filter((para) => para.length > 0)
    .join('\n\n')
);

// Where a Kindle clipping is on the Kindle: "Kindle page 20, location 206-211"
export const kindlePlace = (k: {
  page: string | null, locationStart: number | null, locationEnd: number | null,
}): string => {
  const location = match(k)
    .with({locationStart: null}, () => null)
    .when((x) => x.locationEnd === null || x.locationEnd === x.locationStart, (x) => `location ${x.locationStart}`)
    .otherwise((x) => `location ${x.locationStart}–${x.locationEnd}`);
  const parts    = [k.page === null ? null : `page ${k.page}`, location].filter((p) => p !== null);

  return parts.length === 0 ? 'Kindle' : `Kindle ${parts.join(', ')}`;
};

// What syncing a Kindle's clippings did, said briefly: "12 notes added, 1 changed; 498 not
// found in the library"
export const kindleImportSummary = (r: {
  created: number, updated: number, unchanged: number, deleted: number, unmatched: number,
}): string => {
  const changes = [
    r.created > 0 ? `${r.created} ${r.created === 1 ? 'note' : 'notes'} added` : null,
    r.updated > 0 ? `${r.updated} changed` : null,
  ].filter((c) => c !== null);
  const done    = changes.length > 0 ? changes.join(', ') : 'Nothing new';
  const missing = r.unmatched > 0 ? `; ${r.unmatched} not found in the library (kept on no book)` : '';

  return `${done}${missing}.`;
};

type Filter = {q: string, title: string, author: string, tag: string, after: string, unprinted: string};

// The filters of the notes listed, from the page's URL (?q=, ?title=, ?author=, ?tag=; '' for
// none)
export const notesFilterFrom = (params: URLSearchParams): Filter => ({
  q:      params.get('q') ?? '',
  title:  params.get('title') ?? '',
  author: params.get('author') ?? '',
  tag:    params.get('tag') ?? '',
  after:  params.get('after') ?? '',
  unprinted: params.get('unprinted') ?? '',
});

export const hasNotesFilter = (filter: Filter): boolean => (
  Object.values(filter).some((v) => v.length > 0)
);

// The page's search params with one changed (null: left out)
export const withParam = (params: URLSearchParams, key: string, value: string | null): URLSearchParams => {
  const after = new URLSearchParams(params);
  if (value === null) {
    after.delete(key);
  }
  else {
    after.set(key, value);
  }
  return after;
};

// A note's book's title and author, as filtered by: a note on no book has the Kindle's
export const noteBookOf = (note: {
  bookId: string | null, bookTitle: string, bookAuthor: string,
  kindle: {title: string, author: string} | null,
}): {title: string, author: string} => (
  note.bookId === null && note.kindle !== null
    ? {title: note.kindle.title, author: note.kindle.author}
    : {title: note.bookTitle, author: note.bookAuthor}
);
