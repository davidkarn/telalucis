// The year each book held was published (books.published_year): a journal
// article's, its issue's; a book scanned on archive.org, the date
// archive.org gives the item (the edition scanned). Books from neither (the
// Fathers' and Migne's texts, CCEL's and Wikisource's) are left unknown.
// Pure functions; fill-publication-years reads and saves them.

// The years taken as a book's: none earlier than printing, none to come
const EARLIEST = 1450;

// The year a date as archive.org gives it names ("1911", "1953-04-01T00:00:00Z",
// "[c1934]", "1890-1900": the first), when it's a year a book could have
// been published in by `thisYear`; its year field first, when it has one
export const yearOf = (date: unknown, year: unknown, thisYear: number): number | null => {
  const valid = (y: number) => (Number.isInteger(y) && y >= EARLIEST && y <= thisYear ? y : null);
  const given = typeof year === 'number' ? valid(year) : typeof year === 'string' ? valid(Number(year)) : null;
  const text  = Array.isArray(date) ? date.join(' ') : typeof date === 'string' ? date : '';
  const found = /(?<!\d)(1[4-9]\d\d|20\d\d)(?!\d)/.exec(text);

  if (given !== null) {
    return given;
  }
  else if (found !== null) {
    return valid(Number(found[1]));
  }
  else {
    return null;
  }
};

// The archive.org item a book may be: its url's, or its id (the books
// imported from archive.org's scans are named for their items); null for
// one named otherwise (Migne's "pl-...", CCEL's "npnf...")
export const archiveIdOf = (book: { id: string, url: string | null }): string | null => {
  const fromUrl = /archive\.org\/details\/([^/?#]+)/.exec(book.url ?? '');

  if (fromUrl !== null) {
    return decodeURIComponent(fromUrl[1]!);
  }
  else if ((book.url ?? '').length > 0 || /^(?:pl|pg|anf|npnf)\d*-/.test(book.id)) {
    return null;
  }
  else {
    return /^[A-Za-z0-9._-]+$/.test(book.id) ? book.id : null;
  }
};
