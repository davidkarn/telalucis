// Syncing books from one database to another (sync-books: from the local
// database, where books are imported, to the production one, where people
// read them). A book is copied whole, replacing the target's copy: its row,
// its pages and their blocks, passages and places, its citations and their
// groups, its part names, parallel texts, authors, other ids and names,
// categories and copyright check. A book whose only changes are its
// citations' links (relinking sets their reference_book_id, author and title
// and their groups) has only those copied, and one whose row alone has
// changed (its year filled in, say) its row, and one whose copyright checks
// alone have, those. Users' tables (notes, page views,
// ...) are left alone: a book's row is updated, never deleted, as page_views
// cascade from it. Rows keep their ids, so the target's library tables must
// be written only by syncing. Pure data and functions; model/book_sync.ts
// reads and writes them.

// Which of a table's rows are a book's: those whose column is its id, or
// whose column is the id of a row of another table whose column is
export type BookScope =
  | { column: string }
  | { column: string, via: { table: string, column: string } };

export type SyncTable = {
  table: string,
  scope: BookScope,
  // the indexed columns its rows are read in the order of, a batch at a time
  // (none: all at once)
  key?: string[],
  batch?: number,
  // a boolean column: the target's rows with it set are kept, and none of
  // the book's inserted while one is (copyright checks made by hand there)
  kept?: string,
  // a column referencing another table: rows are inserted only where the
  // target has the row referenced (categories, which aren't synced)
  references?: { column: string, table: string },
};

const ofBook = { column: 'book_id' };

// A book's tables, in the order they're inserted (and deleted in reverse)
export const BOOK_TABLES: SyncTable[] = [
  { table: 'pages', scope: ofBook, key: ['page_number'], batch: 5000 },
  { table: 'page_blocks', scope: ofBook, key: ['page_number', 'position'], batch: 2000 },
  { table: 'citations', scope: { column: 'source_book_id' } },
  {
    table: 'citation_groups',
    scope: { column: 'citation_id', via: { table: 'citations', column: 'source_book_id' } },
  },
  { table: 'book_pages_to_citations', scope: ofBook, key: ['page_number', 'id'], batch: 10000 },
  { table: 'passages', scope: ofBook, key: ['position'], batch: 200 },
  { table: 'book_part_names', scope: ofBook },
  { table: 'parallel_texts', scope: ofBook },
  {
    table: 'parallel_blocks',
    scope: { column: 'parallel_text_id', via: { table: 'parallel_texts', column: 'book_id' } },
  },
  { table: 'book_authors', scope: ofBook },
  { table: 'alternate_ids', scope: ofBook },
  { table: 'alternate_book_names', scope: ofBook },
  {
    table:      'book_categories',
    scope:      ofBook,
    references: { column: 'category_id', table: 'categories' },
  },
  { table: 'copyright_status_check', scope: ofBook, kept: 'manual' },
];

// A book's citations' links: its citations updated in place, their groups
// replaced
export const LINK_TABLES = {
  citations: BOOK_TABLES.find((t) => t.table === 'citations')!,
  groups:    BOOK_TABLES.find((t) => t.table === 'citation_groups')!,
};

// The book row's columns the target keeps where the book's is null (the
// covers save-cover saved there)
export const KEPT_BOOK_COLUMNS = ['cover_photo_path'];

// The book row's columns not compared (a book whose row differs in them alone
// is the same): its times, the target's own when it was made before they
// were kept (see migrations/0071_add_book_and_citation_times.ts)
export const UNCOMPARED_BOOK_COLUMNS = ['created_at', 'updated_at'];

// The tables shared by books that a book's rows reference, copied (updated
// or inserted by id) before it: its collection, journal issue and journal,
// and its authors (whose other names are replaced)
export const SHARED_TABLES = ['collections', 'journals', 'journal_issues', 'authors'];

// A summary of one part of a book's rows in a database (see
// model/book_sync.ts): its row, its pages, its blocks' count and last id,
// ..., and its citations' links. Parts a book has no rows of are left out.
export type Fingerprint = { bookId: string, part: string, value: string };

// The parts that change when a book's citations are relinked (linked: of
// the quick fingerprints, below)
export const LINK_PARTS = new Set(['links', 'groups', 'linked']);

// The parts of a quick fingerprint (sync-books --new, comparing only which
// books there are and when their citations last changed, not all their
// rows): `present`, the same for every book (a book in both is the same,
// unless its citations' `linked` differs: their count and latest
// updated_at). A book changed otherwise isn't seen (--changed sees it).
export const PRESENT_PART = 'present';
export const LINKED_PART  = 'linked';

// The part that is the book's row alone (its title, its year, ...)
export const ROW_PARTS = new Set(['book']);

// The part that is its copyright checks (copyright_status_check)
export const CHECK_PARTS = new Set(['copyright']);

// Its copyright checks' table
export const CHECK_TABLE = BOOK_TABLES.find((t) => t.table === 'copyright_status_check')!;

// A part's value where the target keeps its rows (see SyncTable.kept): not
// compared
export const KEPT_VALUE = 'kept';

export type SyncPlan = {
  // books to copy whole: new to the target, or changed
  books: string[],
  // books whose row alone has changed (and their links, it may be)
  rows: string[],
  // books whose citations' links alone have changed (and their row, it may
  // be)
  links: string[],
  // books whose copyright checks alone have changed (and the others, it may
  // be)
  checks: string[],
  // the target's books not in the source (left alone)
  targetOnly: string[],
};

const byBook = (prints: Fingerprint[]): Map<string, Map<string, string>> => prints.reduce(
  (books, p) => books.set(p.bookId, (books.get(p.bookId) ?? new Map()).set(p.part, p.value)),
  new Map<string, Map<string, string>>(),
);

// Whether two books' parts of a kind differ
const differ = (
  source: Map<string, string>, target: Map<string, string>, of: (part: string) => boolean,
): boolean => [...new Set([...source.keys(), ...target.keys()])]
  .filter((part) => of(part) && target.get(part) !== KEPT_VALUE)
  .some((part) => source.get(part) !== target.get(part));

const contentPart = (part: string) => !LINK_PARTS.has(part) && !ROW_PARTS.has(part) && !CHECK_PARTS.has(part);

// Which books to sync, comparing the source's books' fingerprints with the
// target's, of the books given (every book when none are)
export const syncPlan = (
  source: Fingerprint[], target: Fingerprint[], only?: string[],
): SyncPlan => {
  const sources = byBook(source);
  const targets = byBook(target);
  const wanted  = only === undefined ? [...sources.keys()] : only.filter((id) => sources.has(id));
  const books   = new Set(wanted.filter((id) => !targets.has(id) || differ(sources.get(id)!, targets.get(id)!, contentPart)));
  const partly  = (of: (part: string) => boolean) => wanted
    .filter((id) => !books.has(id) && differ(sources.get(id)!, targets.get(id)!, of));

  return {
    books:      [...books].sort(),
    rows:       partly((part) => ROW_PARTS.has(part)).sort(),
    links:      partly((part) => LINK_PARTS.has(part)).sort(),
    checks:     partly((part) => CHECK_PARTS.has(part)).sort(),
    targetOnly: [...targets.keys()].filter((id) => !sources.has(id)).sort(),
  };
};
