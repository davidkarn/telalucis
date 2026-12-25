import type { DictionaryWord, PageWords } from '../../core/latin_words';
// The BookSummary schema in ../api.yaml
export type BookSummary = {
  id: string,
  title: string,
  author: string,
  url?: string,
  coverPhotoPath?: string,  // relative to the site root: <img src={`/${coverPhotoPath}`}>
  pageCount: number,
  citedByCount: number,  // citations in other books that reference this one
};

export type BookList = { meta: { count: number }, items: BookSummary[] };

// The AuthorSummary schema in ../api.yaml: an author with books in the collection.
// citedByCount: citations in other books of any of their books
export type AuthorSummary = { id: string, name: string, bookCount: number, citedByCount: number };

export type AuthorList = { meta: { count: number }, items: AuthorSummary[] };

// The JournalSummary schema in ../api.yaml: a journal, how many issues and articles it has, and the
// years its issues span (null when it has none)
export type JournalSummary = {
  id: string, name: string, issueCount: number, articleCount: number,
  firstYear: number | null, lastYear: number | null,
};

export type JournalList = { meta: { count: number }, items: JournalSummary[] };

// The JournalIssueSummary schema in ../api.yaml: an issue of a journal, the period it covers
// ("1939-04-01" to "1939-05-31"), its volume and number (null when not known; number may be
// "5-6", "contents", "index", "supplement"), and how many articles it has
export type JournalIssueSummary = {
  id: string, journalId: string, journalName: string, startDate: string, endDate: string,
  volume: string | null, number: string | null, articleCount: number,
};

export type JournalIssueList = { meta: { count: number }, items: JournalIssueSummary[] };

// GET /books/{bookId}: every page in reading order. pageId is the scan's page number; printedPageNumber
// is the number printed on the page, '' when it has none. citedByCount: citations in other books that cite
// this page (its foreignCitations); null until counted (GET /books/{bookId}'s placeholder, see
// fetchPageOrder). For a short book with volumes, every volume's pages are listed, each
// volume's preceded by an entry with isVolume true: its first page's id, its name as printedPageNumber,
// citedByCount null (see core/page_order.ts).
export type PageOrderEntry = {
  pageId: number, printedPageNumber: string, citedByCount: number | null, isVolume?: true,
};
// A table of contents entry: a part the book's pages are cited by ("question 2"), and the parts
// under it. pageId is the page to go to: the page cited by exactly its parts, or else the first
// page under it, in the volume of its top-level entry (for a book with volumes, maybe not the one
// open), and printedPageNumber that page's printed number. Empty for books cited by printed page
// number.
export type ContentsEntry = {
  partType: string,
  partValue: string,
  pageId: number,
  printedPageNumber: string,
  // its proper name ("Isaias", "Prima Pars"), when it has one
  label?: string,
  childEntries: ContentsEntry[],
};
// A stretch of a book's pages read at once, by a reader reading it a section at a time (see
// core/reading_sections.ts): its title ('' for what comes before the first), and which part of
// how many for one cut into parts. A page where one ends and the next starts is in both:
// startPosition, where on its first page it starts (its heading's block's position), when that's
// partway down; endPosition, where on its last page the next one starts (see core/section_pages.ts).
export type ReadingSection = {
  title: string,
  part?: { number: number, of: number },
  firstPageId: number,
  lastPageId: number,
  startPosition?: number,
  endPosition?: number,
};
// One of a book's volumes: a distinct first citation part of its pages ("book 2"), numbered from 1
// in page order. firstPageId and lastPageId are the volume's first and last pages.
export type VolumeSummary = {
  volume: number,
  partType: string,
  partValue: string,
  firstPageId: number,
  lastPageId: number,
  pageCount: number,
  // its proper name ("Isaias", "Prima Pars"), when it has one
  label?: string,
};
// GET /books/{bookId}: opened to one volume, the pageOrder holding only its pages, and contents
// the whole book's (a volume's entries at its top level). volumes is empty for a book without
// volumes, which is always opened to volume 1.
// A text that can be shown beside a book's own, in any language: its original,
// a translation of it, or another version. license and attribution: what must
// be shown with it.
export type ParallelText = {
  id: string,
  language: string,
  relation: 'original' | 'translation' | 'version',
  title: string | null,
  translator: string | null,
  source: string,
  edition: string | null,
  url: string | null,
  license: string | null,
  attribution: string | null,
};

// GET /books/{bookId}/pages/{pageId}/parallel/{parallelTextId}: the parallel text's blocks on
// the page, each beside the page's blocks fromPosition to toPosition (their places in the page's
// blocks, from 0); both null for one matched to the page as a whole
export type ParallelPage = {
  parallelText: ParallelText,
  pageNumber: number,
  blocks: { html: string, fromPosition: number | null, toPosition: number | null }[],
};

// GET .../words and GET /latin/words/{key}: shared with the API (see core/latin_words.ts)
export type {
  DictionaryWord, InflectedForm, LewisShortEntry, LexiconEntry, LsSense, PageWords, TokenReading,
  WiktionaryEntry, WordReading, WordSummary,
} from '../../core/latin_words';

export type Book = BookSummary & {
  // a translation of the Bible: its pages a chapter each, its verses a block each
  isBible: boolean,
  // its authors as the authors table has them, for links to their pages (empty for none linked)
  authors: { id: string, name: string }[],
  // the language of the book's own text ("en", "la"); null when not known
  language: string | null,
  // the texts that can be shown beside it
  parallelTexts: ParallelText[],
  // the journal issue it's an article in; null for a book
  journalIssue: JournalIssueSummary | null,
  // the collection it's printed in ("Patrologia Latina") and its volumes there; null for none
  collection: { name: string, firstVolume: number, lastVolume: number } | null,
  // pageOrder lists every page of the book, not only the open volume's
  allPagesListed: boolean,
  volume: number,
  volumes: VolumeSummary[],
  pageOrder: PageOrderEntry[],
  contents: ContentsEntry[],
  // its reading sections, in page order; empty for a book read a page at a time only
  sections: ReadingSection[],
};

export type CitationLocation = { type: string, value: number };

export type Citation = {
  id: string,
  // footnotePage is the pageId of the citing page in source.bookId
  source: { bookId: string, footnoteIdentifier: string, footnotePage: string },
  author: string,
  title: string,
  locationsCited: CitationLocation[],
};

// GET /citations/{citationId}/sourcePage: the HTML of the page a citation's footnote is on (its
// blocks' HTML in reading order, one per line, without running headers and footers, and with only
// this citation's footnote)
export type CitationSourcePage = { citationId: string, sourcePageText: string };

// A citation in a page's footnotes, with the book in the collection it points
// at and the page of it cited (pageId null when none is found); cited is null
// when it points at no book shown
export type FootnoteCitation = Citation & {
  cited: { bookId: string, pageId: number | null } | null,
};

// position: its place on the page, from 0
export type PageBlock = {
  label: 'SectionHeader' | 'Text' | 'PageHeader' | 'PageFooter' | 'Footnote',
  position: number,
  html: string,
  citations: FootnoteCitation[],
};

export type BookPage = {
  bookId: string,
  pageNumber: number,
  printedPageNumber: string,
  blocks: PageBlock[],
};

// The title and author of a book a citation is in
export type CitingBook = { bookId: string, title: string, author: string };

// GET /books/{bookId}/pages/{pageId}/citations: the citations in other books that point to the page,
// and the title and author of each book one is in
export type PageCitations = {
  bookId: string,
  pageNumber: number,
  foreignCitations: Citation[],
  foreignCitationTitles: CitingBook[],
  // by citation id: the words of the citing book around its footnote's marker, from the paragraph
  // where it's printed ("…the Philosopher says (Ethic. ii, 7) that modesty is…"); none for a
  // citation whose marker isn't found
  sourceSnippets: Record<string, string>,
};

// Throws the API's message when it gives one ("This book is likely still under copyright...")
const getJson = async <T>(path: string): Promise<T> => {
  const res = await fetch(`/api${path}`);
  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new Error(message ?? `GET ${path} failed: ${res.status} ${res.statusText}`);
  }
  else {
    return res.json();
  }
};

// query: search titles and authors; authorId: only that author's books; journalIssueId: only that
// journal issue's articles, in the order they're printed; language: only books in it ('la')
export const fetchBooks = async (
  opts: {
    offset?: number, length?: number, query?: string, authorId?: string, journalIssueId?: string,
    language?: string, categoryIds?: string[],
  } = {}
): Promise<BookList> => {
  const params = new URLSearchParams();
  if (opts.offset !== undefined) params.set('offset', String(opts.offset));
  if (opts.length !== undefined) params.set('length', String(opts.length));
  if (opts.query) params.set('query', opts.query);
  if (opts.authorId !== undefined) params.set('authorId', opts.authorId);
  if (opts.journalIssueId !== undefined) params.set('journalIssueId', opts.journalIssueId);
  if (opts.language !== undefined) params.set('language', opts.language);
  if (opts.categoryIds !== undefined && opts.categoryIds.length > 0) params.set('categoryIds', opts.categoryIds.join(','));

  return getJson(`/books?${params}`);
};

// A book in one of a book's overview lists, with the count it's listed by (its citations of the
// book, the book's of it, or all its citations)
export type OverviewBook = { id: string, title: string, author: string, count: number };

// GET /books/{bookId}/overview: what the book's own page shows besides its text
export type BookOverview = {
  translator: string | null,
  authors: { id: string, name: string }[],
  categories: { id: string, group: string, name: string }[],
  // the books citing it most, those it cites most, and the most cited sharing its subjects
  citedBy: OverviewBook[],
  cites: OverviewBook[],
  related: OverviewBook[],
};

export const fetchBookOverview = (bookId: string, length: number): Promise<BookOverview> => (
  getJson(`/books/${encodeURIComponent(bookId)}/overview?length=${length}`)
);

// GET /categories/{categoryId}: a category, and facets, the other categories its books (and those
// of the categories `with`) are in, with how many of them each holds
export type CategoryDetails = {
  id: string, name: string, group: string, description: string,
  parentId: string | null, parentName: string | null,
};
export type CategoryFacet = { id: string, name: string, group: string, bookCount: number };
export type CategoryWithFacets = {
  category: CategoryDetails, narrowedBy: CategoryDetails[], facets: CategoryFacet[],
};

export const fetchCategory = (categoryId: string, withIds: string[]): Promise<CategoryWithFacets> => (
  getJson(`/categories/${encodeURIComponent(categoryId)}`
    + (withIds.length > 0 ? `?with=${withIds.map(encodeURIComponent).join(',')}` : ''))
);

// GET /categories: the groups of books' categories named (all, when none are), in that order,
// each with its categories holding books, the most books first (`length` of them at most)
export type CategoryCount = { id: string, name: string, bookCount: number };
export type GroupOfCategories = { name: string, categories: CategoryCount[] };

export const fetchCategoryGroups = (
  groups: string[], length?: number,
): Promise<{ groups: GroupOfCategories[] }> => {
  const params = new URLSearchParams();
  if (groups.length > 0) params.set('groups', groups.join(','));
  if (length !== undefined) params.set('length', String(length));
  return getJson(`/categories${params.size > 0 ? `?${params}` : ''}`);
};

// GET /books/most-cited: the books the library's citations cite most, the most first (their
// citedByCount); language: only books in it ('la')
export const fetchMostCited = (
  opts: { length: number, language?: string }
): Promise<{ items: BookSummary[] }> => {
  const params = new URLSearchParams({length: String(opts.length)});
  if (opts.language !== undefined) params.set('language', opts.language);

  return getJson(`/books/most-cited?${params}`);
};

export const fetchJournals = (): Promise<JournalList> => getJson('/journals');

export const fetchJournal = (journalId: string): Promise<JournalSummary> => (
  getJson(`/journals/${encodeURIComponent(journalId)}`)
);

// A page of a journal's issues, in date order
export const fetchJournalIssues = (
  journalId: string, opts: { offset: number, length: number }
): Promise<JournalIssueList> => (
  getJson(`/journals/${encodeURIComponent(journalId)}/issues?offset=${opts.offset}&length=${opts.length}`)
);

export const fetchJournalIssue = (journalId: string, issueId: string): Promise<JournalIssueSummary> => (
  getJson(`/journals/${encodeURIComponent(journalId)}/issues/${encodeURIComponent(issueId)}`)
);

// query: only authors going by a name containing it
export const fetchAuthors = (
  opts: { offset: number, length: number, query: string }
): Promise<AuthorList> => {
  const params = new URLSearchParams();
  params.set('offset', String(opts.offset));
  params.set('length', String(opts.length));
  if (opts.query) params.set('query', opts.query);

  return getJson(`/authors?${params}`);
};

export const fetchAuthor = (authorId: string): Promise<AuthorSummary> => (
  getJson(`/authors/${encodeURIComponent(authorId)}`)
);

// opened to `volume`, or else to the first volume holding `pageId`, or else to volume 1
export const fetchBook = (
  bookId: string, opts: { volume?: number, pageId?: number } = {}
): Promise<Book> => {
  const params = new URLSearchParams();
  if (opts.volume !== undefined) params.set('volume', String(opts.volume));
  if (opts.pageId !== undefined) params.set('pageId', String(opts.pageId));

  return getJson(`/books/${encodeURIComponent(bookId)}?${params}`);
};

// GET /books/{bookId}/pageOrder: the book's pageOrder with each page's citations counted, replacing
// the placeholder in GET /books/{bookId} (its citedByCounts null)
export type CountedPageOrder = {
  volume: number,
  pageOrder: PageOrderEntry[],
  allPagesListed: boolean,
};

export const fetchPageOrder = (bookId: string, volume: number): Promise<CountedPageOrder> => (
  getJson(`/books/${encodeURIComponent(bookId)}/pageOrder?volume=${volume}`)
);

export const fetchPageCitations = (bookId: string, pageId: number): Promise<PageCitations> => (
  getJson(`/books/${encodeURIComponent(bookId)}/pages/${pageId}/citations`)
);

export const fetchParallelPage = (
  bookId: string, parallelTextId: string, pageId: number,
): Promise<ParallelPage> => getJson(
  `/books/${encodeURIComponent(bookId)}/pages/${pageId}/parallel/${encodeURIComponent(parallelTextId)}`
);

export const fetchPage = (bookId: string, pageId: number): Promise<BookPage> =>
  getJson(`/books/${encodeURIComponent(bookId)}/pages/${pageId}`);

// A book's pages `from` to `to` (a reading section's): those there, in page order
export const fetchPages = (bookId: string, from: number, to: number): Promise<BookPage[]> =>
  getJson(`/books/${encodeURIComponent(bookId)}/pages?from=${from}&to=${to}`);

// A page's Latin words, read by the Latin dictionaries (see core/latin_words.ts): the page's
// own text's, or a Latin parallel text's on it. Asked for beside the page, not after it.
export const fetchPageWords = (bookId: string, pageId: number): Promise<PageWords> =>
  getJson(`/books/${encodeURIComponent(bookId)}/pages/${pageId}/words`);

export const fetchParallelPageWords = (
  bookId: string, parallelTextId: string, pageId: number,
): Promise<PageWords> => getJson(
  `/books/${encodeURIComponent(bookId)}/pages/${pageId}/parallel/${encodeURIComponent(parallelTextId)}/words`
);

// Every Latin dictionary's entries for a word's lookup key
export const fetchLatinWord = (key: string): Promise<DictionaryWord> =>
  getJson(`/latin/words/${encodeURIComponent(key)}`);

export const fetchCitationSourcePage = (citationId: string): Promise<CitationSourcePage> =>
  getJson(`/citations/${encodeURIComponent(citationId)}/sourcePage`);

// The admin panel (/tl-admin): the AdminSession, QueueStatus and AdminDashboard schemas in
// ../api.yaml. Signing in sets an HttpOnly session cookie, which the browser sends with these.
// passwordSignIn and googleSignIn: the ways of signing in that are set up
export type AdminSession = { signedIn: boolean, passwordSignIn: boolean, googleSignIn: boolean };

export type QueueStatus =
  'pending' | 'queued' | 'inProgress' | 'processingContents' | 'imported' | 'importedAndCrawled' | 'complete'
  | 'removed';

export type AdminDashboard = {
  statusCounts: { status: QueueStatus, count: number }[],  // every status, in pipeline order
  nextUp: {  // the next books to be OCR'd
    id: string,
    title: string,
    author: string,
    archiveUrl: string | null,
    pdfUrl: string | null,
    status: QueueStatus,
  }[],
};

// A failed request's HTTP status, for telling a wrong password (401) from the panel being closed
// (503)
export class ApiError extends Error {
  readonly status: number;

  constructor(status: number, message: string) {
    super(message);
    this.status = status;
  }
}

const requestJson = async <T>(method: 'GET' | 'POST' | 'PATCH', path: string, body?: unknown): Promise<T> => {
  const res = await fetch(`/api${path}`, {
    method,
    ...(body === undefined ? {} : {
      headers: { 'Content-Type': 'application/json' },
      body:    JSON.stringify(body),
    }),
  });

  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `${method} ${path} failed: ${res.status} ${res.statusText}`);
  }
  else {
    return res.json();
  }
};

// A book's e-book files: its EPUB, made when asked for, and its .mobi (for older Kindles), made in
// the background: POST asks for it, GET downloads it once it's ready
// POST /views: a page of a book shown to the reader, for analytics (anonymous:
// see core/page_views.ts). Sent without waiting, and kept on when the reader
// leaves; a view that isn't recorded is no matter to them.
export const recordPageView = (bookId: string, pageNumber: number): void => {
  fetch('/api/views', {
    method:    'POST',
    headers:   {'Content-Type': 'application/json'},
    body:      JSON.stringify({bookId, pageNumber}),
    keepalive: true,
  }).catch(() => undefined);
};

export const ebookUrl = (bookId: string, format: 'epub' | 'mobi') => (
  `/api/books/${encodeURIComponent(bookId)}/ebook.${format}`
);

// The MobiStatus schema: ready to download, waiting behind `ahead` others, being converted, or
// failed (asking again tries again)
export type MobiStatus =
  | { status: 'ready' }
  | { status: 'queued', ahead: number }
  | { status: 'converting' }
  | { status: 'failed', error: string };

export const requestMobi = (bookId: string): Promise<MobiStatus> => (
  requestJson('POST', `/books/${encodeURIComponent(bookId)}/ebook.mobi`)
);

// GET /search: the BlockSearchResults and BlockSearchResult schemas in ../api.yaml. A block of
// text found by the search term's words, its meaning (the passage it's in), or both. snippet:
// HTML, a fragment or two of its text, the term's words in <mark> (see core/search.ts).
export type BlockSearchResult = {
  blockId: string,
  label: 'Text' | 'SectionHeader' | 'Footnote',
  html: string,
  snippet: string,
  score: number,
  foundBy: ('words' | 'meaning')[],
  page: { pageNumber: number, printedPageNumber: string },
  book: { id: string, title: string, author: string },
  authors: { id: string, name: string }[],
  journalIssue: {
    id: string, journalId: string, journalName: string, startDate: string, endDate: string,
    volume: string | null, number: string | null,
  } | null,
};

export type BlockSearchResults = {
  // count: how many were found, at most 300; searchedBy.meaning: false when the API's embeddings
  // server couldn't be reached, and meaningUnavailable why
  meta: {
    count: number,
    searchedBy: { words: boolean, meaning: boolean },
    meaningUnavailable?: string,
  },
  items: BlockSearchResult[],
};

export const fetchSearch = (opts: { q: string, offset: number, length: number }): Promise<BlockSearchResults> => {
  const params = new URLSearchParams({q: opts.q, offset: String(opts.offset), length: String(opts.length)});
  return requestJson('GET', `/search?${params}`);
};

// Readers signed in with Google: the User and CurrentUser schemas in ../api.yaml. The session is
// an HttpOnly cookie the browser sends with every request.
export type User = {
  id: string, email: string, emailVerified: boolean, name: string, pictureUrl: string | null,
};

export type CurrentUser = { user: User | null, isAdmin: boolean, googleSignInAvailable: boolean };

export const fetchCurrentUser = (): Promise<CurrentUser> => requestJson('GET', '/auth/me');

export const signOut = (): Promise<CurrentUser> => requestJson('POST', '/auth/logout');

// Changes the name the signed-in reader goes by
export const updateMyName = (name: string): Promise<CurrentUser> => (
  requestJson('PATCH', '/auth/me', { name })
);

// Where to send the browser to sign in with Google, coming back to returnTo (a path on this site)
export const googleSignInUrl = (returnTo: string) => (
  `/api/auth/google?returnTo=${encodeURIComponent(returnTo)}`
);

export const fetchAdminSession = (): Promise<AdminSession> => requestJson('GET', '/admin/session');

export const adminLogin = (username: string, password: string): Promise<AdminSession> =>
  requestJson('POST', '/admin/login', { username, password });

export const adminLogout = (): Promise<AdminSession> => requestJson('POST', '/admin/logout');

export const fetchAdminDashboard = (): Promise<AdminDashboard> => requestJson('GET', '/admin/dashboard');

// The AdminAnalytics schema: readers' sessions (a visitor's views with no gap over
// sessionGapMinutes, ending at midnight UTC at the latest), the books and pages most read, and
// the accounts, conversations and notes made, over the last `days` days. daily: every day, the
// earliest first. totals: those there are now; period: those of the days.
export type AnalyticsSpread = { mean: number | null, median: number | null };

export type AnalyticsDay = {
  day: string,
  sessions: number,
  views: number,
  visitors: number,
  pagesPerSession: number | null,
  booksPerSession: number | null,
  accounts: number,
  conversations: number,
  notes: number,
};

export type AdminAnalytics = {
  days: number,
  sessionGapMinutes: number,
  totals: { accounts: number, conversations: number, notes: number },
  period: { sessions: number, views: number, accounts: number, conversations: number, notes: number },
  perSession: { pages: AnalyticsSpread, books: AnalyticsSpread },
  pagesPerSession: { label: string, sessions: number }[],
  daily: AnalyticsDay[],
  topBooks: { bookId: string, title: string, author: string, views: number, visitors: number }[],
  topPages: {
    bookId: string, title: string, pageNumber: number, printedPageNumber: string | null,
    views: number, visitors: number,
  }[],
};

export const fetchAdminAnalytics = (days: number): Promise<AdminAnalytics> => (
  requestJson('GET', `/admin/analytics?days=${days}`)
);

// The AdminImportStats schema: the queued books, and their pages, scanned (OCR'd), imported and
// crawled over the last `days` days. daily: every day, the earliest first; booksSoFar: the books
// by the day's end. undated: the books whose day isn't known, in the totals (and booksSoFar) only;
// uncounted: those whose pages aren't counted yet.
export type ImportMilestone = 'scanned' | 'imported' | 'crawled';

export type ImportStatsDay = {
  day: string,
  books: Record<ImportMilestone, number>,
  pages: Record<ImportMilestone, number>,
  booksSoFar: Record<ImportMilestone, number>,
};

export type AdminImportStats = {
  days: number,
  totals: Record<ImportMilestone, { books: number, pages: number }>,
  period: Record<ImportMilestone, { books: number, pages: number }>,
  undated: Record<ImportMilestone, number>,
  uncounted: Record<ImportMilestone, number>,
  daily: ImportStatsDay[],
};

export const fetchAdminImportStats = (days: number): Promise<AdminImportStats> => (
  requestJson('GET', `/admin/import-stats?days=${days}`)
);

// The CitationInsights schema: the footnote extraction insights, most widely applying (score 1)
// first, then the unscored. givenToModel: scored up to maxPromptScore, or not scored yet.
export type CitationInsights = {
  maxPromptScore: number,
  insights: { id: string, insight: string, score: number | null, givenToModel: boolean }[],
};

export const fetchAdminCitationInsights = (): Promise<CitationInsights> => (
  requestJson('GET', '/admin/citation-insights')
);

// The AdminCitation schema: a citation, the book it's in, and the book it's matched to, if any.
// sourceFootnotePage is a pageId of sourceBookId. referenceBookTitle is null when it isn't matched,
// or is matched to an alternate id ("bible") rather than a book.
export type AdminCitation = {
  id: string,
  author: string,
  title: string,
  // the journal or other collection the work is in, and its issue cited; null for none
  collection: string | null,
  issue: string | null,
  location: string,
  raw: string,
  sourceBookId: string,
  sourceBookTitle: string | null,
  sourceFootnotePage: number,
  referenceBookId: string | null,
  referenceBookTitle: string | null,
};

export type CitationMatch = 'all' | 'matched' | 'unmatched';

export type AdminCitationList = { meta: { count: number }, items: AdminCitation[] };

// query: search titles, authors, collections, issues and raw text. sourceBookId: only those in this book's footnotes
// ('' for any book). matched: whether they're matched to a book.
export const fetchAdminCitations = (opts: {
  query: string, sourceBookId: string, matched: CitationMatch, offset: number, length: number,
}): Promise<AdminCitationList> => {
  const params = new URLSearchParams({
    matched: opts.matched, offset: String(opts.offset), length: String(opts.length),
  });
  if (opts.query.length > 0) params.set('query', opts.query);
  if (opts.sourceBookId.length > 0) params.set('sourceBookId', opts.sourceBookId);

  return requestJson('GET', `/admin/citations?${params}`);
};

// The AdminBook schema: a book with its citation counts. citationsTo: citations pointing at it (or
// one of its alternate ids); citationsFrom: those in its own footnotes; unmatchedFrom: those of its
// own not matched to the book they cite.
export type AdminBook = {
  id: string,
  title: string,
  author: string,
  citationsTo: number,
  citationsFrom: number,
  unmatchedFrom: number,
};

// by title, or by the citations from the book, the most first
export type BookSort = 'title' | 'citationsFrom' | 'unmatchedFrom';

export type AdminBookList = { meta: { count: number }, items: AdminBook[] };

// query: search titles and authors
export const fetchAdminBooks = (opts: {
  query: string, sort: BookSort, offset: number, length: number,
}): Promise<AdminBookList> => {
  const params = new URLSearchParams({
    sort: opts.sort, offset: String(opts.offset), length: String(opts.length),
  });
  if (opts.query.length > 0) params.set('query', opts.query);

  return requestJson('GET', `/admin/books?${params}`);
};

// The AdminQueuedBook schema: a book queued for import, id its place in the queue (after those
// moved to the top), and the book it was imported as, once it is
export type AdminQueuedBook = {
  id: string,
  title: string,
  author: string,
  status: QueueStatus,
  archiveUrl: string | null,
  importedBookId: string | null,
  importedBookTitle: string | null,
  prioritizedAt: string | null,  // ISO 8601: when it was moved to the top of the queue, if it was
  deprioritizedAt: string | null,  // to the bottom, if it was (and not to the top since)
  createdAt: string,  // when it was queued
  updatedAt: string,  // when it last changed (its status, most often)
};

export type AdminQueuedBookList = { meta: { count: number }, items: AdminQueuedBook[] };

// by status, in the order a book goes through them, or by when they were created or last updated,
// the latest first
export type QueuedBookSort = 'status' | 'created' | 'updated';

// query: search titles and authors. status: only those with it ('all' for every status).
export const fetchAdminQueuedBooks = (opts: {
  query: string, status: QueueStatus | 'all', sort: QueuedBookSort, offset: number, length: number,
}): Promise<AdminQueuedBookList> => {
  const params = new URLSearchParams({
    status: opts.status, sort: opts.sort, offset: String(opts.offset), length: String(opts.length),
  });
  if (opts.query.length > 0) params.set('query', opts.query);

  return requestJson('GET', `/admin/queued-books?${params}`);
};

// What a reader's chat message or its answer was flagged for: a message off the collection
// answered by our own reply, an answer giving its instructions away (replaced), a long answer
// citing no passage (noted), a message refused for coming too fast
export type ChatFlagKind = 'outside' | 'leaked' | 'uncited' | 'too_fast';

// A reader whose chat messages were flagged (GET /admin/chat-readers)
export type ChatReader = {
  userId: string, name: string, email: string,
  flags: Record<ChatFlagKind, number>, lastFlaggedAt: string, messagesThisWeek: number,
  suspendedAt: string | null, suspensionReason: string,
};

export type ChatReaderList = { meta: { count: number }, items: ChatReader[] };

export type ChatFlag = {
  id: string, kind: ChatFlagKind, content: string, conversationId: string | null, createdAt: string,
};

// suspended: only the readers whose chat is suspended
export const fetchChatReaders = (opts: {
  suspended: boolean, offset: number, length: number,
}): Promise<ChatReaderList> => (
  requestJson('GET', `/admin/chat-readers?${new URLSearchParams({
    suspended: String(opts.suspended), offset: String(opts.offset), length: String(opts.length),
  })}`)
);

export const fetchChatReaderFlags = (userId: string): Promise<{ items: ChatFlag[] }> => (
  requestJson('GET', `/admin/chat-readers/${encodeURIComponent(userId)}/flags`)
);

// Suspend a reader's chat with the reason they're shown, or lift it (reason null)
export const setChatSuspension = (userId: string, reason: string | null): Promise<unknown> => (
  reason === null
    ? requestJson('POST', `/admin/chat-readers/${encodeURIComponent(userId)}/unsuspend`)
    : requestJson('POST', `/admin/chat-readers/${encodeURIComponent(userId)}/suspend`, {reason})
);

// Move a queued book to the top of the queue: it's taken next of those with its status
export const moveQueuedBookToTop = (id: string): Promise<{ id: string }> => (
  requestJson('POST', `/admin/queued-books/${encodeURIComponent(id)}/move-to-top`)
);

// Move a queued book to the bottom of the queue: it's taken last of those with its status
export const moveQueuedBookToBottom = (id: string): Promise<{ id: string }> => (
  requestJson('POST', `/admin/queued-books/${encodeURIComponent(id)}/move-to-bottom`)
);

// Put a book stuck importing back in the queue, for process-ocred-books to import again
export const resetQueuedBookImport = (id: string): Promise<{ id: string, status: 'inProgress' }> => (
  requestJson('POST', `/admin/queued-books/${encodeURIComponent(id)}/reset-import`)
);

// From the most to the least likely to be in the public domain (core/copyright_status.ts)
export const COPYRIGHT_STATUSES = [
  'likely_public_domain', 'probably_public_domain', 'doubtful_public_domain', 'likely_copyrighted',
] as const;
export type CopyrightStatus = typeof COPYRIGHT_STATUSES[number];

// Which books the admin's copyright list shows: all, those never checked, or with a status
export type CopyrightFilter = 'all' | 'unchecked' | CopyrightStatus;
export type CopyrightSort = 'title' | 'status' | 'checked';

// The AdminBookCopyright schema: a book and its latest copyright status check (status, notes,
// manual and checkedAt null when never checked). manual: set by hand in the admin panel;
// shownInSearches: whether the library's searches list it (not when likely copyrighted).
export type AdminBookCopyright = {
  bookId: string,
  title: string,
  author: string,
  status: CopyrightStatus | null,
  notes: string | null,
  manual: boolean | null,
  checkedAt: string | null,
  shownInSearches: boolean,
};

export type AdminBookCopyrightList = { meta: { count: number }, items: AdminBookCopyright[] };

export const fetchAdminBookCopyrights = (opts: {
  query: string, status: CopyrightFilter, sort: CopyrightSort, offset: number, length: number,
}): Promise<AdminBookCopyrightList> => {
  const params = new URLSearchParams({
    status: opts.status, sort: opts.sort, offset: String(opts.offset), length: String(opts.length),
  });
  if (opts.query.length > 0) params.set('query', opts.query);

  return requestJson('GET', `/admin/copyright?${params}`);
};

// Set a book's copyright status by hand
export const setAdminBookCopyright = (
  bookId: string, status: CopyrightStatus, notes: string
): Promise<AdminBookCopyright> => (
  requestJson('POST', `/admin/copyright/${encodeURIComponent(bookId)}`, { status, notes })
);

// The ChatPassage schema in ../api.yaml: a passage an answer was given, as it was then. n: its
// number in the conversation, which the answer's links point to ("[ST I q76 a1](3)")
export type ChatPassage = {
  n: number,
  passageId: string,
  bookId: string,
  title: string,
  author: string,
  pageNumber: number,
  endPageNumber: number,
  printedPageNumber: string,
  text: string,
};

// The ChatMessage schema: content is markdown; error, why an answer stopped short
export type ChatMessage = {
  id: string,
  role: 'user' | 'assistant',
  content: string,
  passages: ChatPassage[],
  error: string | null,
  createdAt: string,
};

export type ConversationSummary = { id: string, title: string, createdAt: string, updatedAt: string };

// The ChatUsage schema: the messages sent today (a UTC day), by the reader and by everyone
export type ChatUsage = { used: number, limit: number, appUsed: number, appLimit: number, resetsAt: string };

export type ConversationList = { items: ConversationSummary[], usage: ChatUsage };

export type Conversation = { conversation: ConversationSummary, messages: ChatMessage[] };

// The ChatEvent schema: an event of a streamed answer
export type ChatEvent =
  | { type: 'conversation', conversation: ConversationSummary, message: ChatMessage, usage: ChatUsage }
  | { type: 'passages', passages: ChatPassage[], searchedByMeaning: boolean }
  | { type: 'searching', description: string }
  | { type: 'text', text: string }
  | { type: 'done', message: ChatMessage }
  | { type: 'error', message: string };

export const fetchConversations = (): Promise<ConversationList> => requestJson('GET', '/chats');

export const fetchConversation = (conversationId: string): Promise<Conversation> => (
  requestJson('GET', `/chats/${encodeURIComponent(conversationId)}`)
);

export const deleteConversation = async (conversationId: string): Promise<void> => {
  const res = await fetch(`/api/chats/${encodeURIComponent(conversationId)}`, { method: 'DELETE' });
  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `Couldn't delete the conversation: ${res.status}`);
  }
};

// The NoteFolder and Note schemas in ../api.yaml: a reader's folder of notes, and a note on a
// page (the text they selected there, and what they wrote of it; folderId null for none)
export type NoteFolder = {
  id: string, name: string,
  // the folder it's in; null at the top
  parentId: string | null,
  // what the card ids of the notes made in it begin with ("THEO")
  cardCode: string,
  // its own notes, and with those of the folders in it
  noteCount: number, totalCount: number,
  createdAt: string,
};

// The KindlePlace schema: a Kindle clipping's book as the Kindle names it, and its place there
export type KindlePlace = {
  title: string, author: string, page: string | null, locationStart: number | null,
  locationEnd: number | null,
};

// bookId and pageNumber: null for a Kindle clipping's not found in a book held; kindle: null for
// a note made here
export type Note = {
  id: string,
  folderId: string | null,
  bookId: string | null,
  bookTitle: string,
  bookAuthor: string,
  pageNumber: number | null,
  printedPageNumber: string,
  kindle: KindlePlace | null,
  // '' for none
  title: string,
  quote: string,
  // what the reader wrote: as plain text, and as HTML (cleaned by the API; cleaned again before
  // it's shown: core/note_html.ts)
  body: string,
  bodyHtml: string,
  tags: string[],
  // counted up on every change (an app syncing notes tells changes by it)
  version: number,
  createdAt: string,
  updatedAt: string,
  // its id as an index card, given when it's made and never changed ("THEO-14"); and whether
  // it's been printed as cards: never, as it is, or changed since
  cardId: string,
  printed: 'never' | 'printed' | 'changed',
};

// The notes listed: all of them (null), those in no folder ('unfiled'), or a folder's
export type NotesFolder = string | null;

// A request answered with nothing (204), as a DELETE is
// POST /contact: a message to the site's owner, or a report of an error on a page (its words
// quoted, its book's id and page number); website: the form's hidden field, empty but for robots
export type ContactForm = {
  name: string, email: string, message: string, website: string,
  report: { quote: string, bookId: string, pageNumber: number } | null,
};

export const sendContactMessage = async (form: ContactForm): Promise<void> => {
  const res = await fetch('/api/contact', {
    method:  'POST',
    headers: { 'Content-Type': 'application/json' },
    body:    JSON.stringify(form.report === null ? { ...form, report: undefined } : form),
  });
  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `Couldn't send the message: ${res.status} ${res.statusText}`);
  }
};

// POST /book-suggestions: a book suggested for the library (its title, author and where it may
// be found; the name and email of who suggests it, if given); website: the form's hidden field
export type BookSuggestionForm = {
  title: string, author: string, url: string, name: string, email: string, website: string,
};

export const suggestBook = async (form: BookSuggestionForm): Promise<void> => {
  const res = await fetch('/api/book-suggestions', {
    method:  'POST',
    headers: { 'Content-Type': 'application/json' },
    body:    JSON.stringify(form),
  });
  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `Couldn't send the suggestion: ${res.status} ${res.statusText}`);
  }
};

const requestNoContent = async (method: 'DELETE', path: string): Promise<void> => {
  const res = await fetch(`/api${path}`, { method });
  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `${method} ${path} failed: ${res.status} ${res.statusText}`);
  }
};

// What the notes listed are narrowed to ('' for nothing): words each must have (in its quote,
// text, or its book's title or author), and text its book's title and author must have
// after: a date (YYYY-MM-DD), the notes made on it or after, in the reader's time; unprinted:
// '1' for only those never printed as cards, or changed since ('' for any)
export type NotesFilter = {
  q: string, title: string, author: string, tag: string, after: string, unprinted: string,
};

// The start of a day (YYYY-MM-DD) in the reader's time, as the API takes it
const startOfDay = (date: string): string => {
  const [y, m, d] = date.split('-').map(Number);
  return new Date(y!, m! - 1, d!).toISOString();
};

// GET /notes: the notes of a folder (see NotesFolder) filtered, at most 1000, the latest first,
// and how many there are in all
// (nested: a folder's notes with those of the folders in it)
export const fetchNotes = (
  folder: NotesFolder, filter: NotesFilter, nested = false,
): Promise<{ items: Note[], total: number }> => {
  const params = new URLSearchParams([
    ...(folder === null ? [] : [['folder', folder]]),
    ...(nested ? [['nested', '1']] : []),
    ...Object.entries(filter).filter(([, v]) => v.length > 0)
      .map(([k, v]) => [k, k === 'after' && /^\d{4}-\d{2}-\d{2}$/.test(v) ? startOfDay(v) : v]),
  ]);
  const query  = params.size > 0 ? `?${params}` : '';
  return requestJson('GET', `/notes${query}`);
};

// GET /notes/books: the books the reader's notes are on (a note on no book: the Kindle's)
export type NotesBook = { title: string, author: string, noteCount: number };

export const fetchNotesBooks = (): Promise<{ items: NotesBook[] }> => requestJson('GET', '/notes/books');

// GET /notes/tags: the tags of the reader's notes, with how many notes have each
export type NotesTag = { tag: string, noteCount: number };

export const fetchNotesTags = (): Promise<{ items: NotesTag[] }> => requestJson('GET', '/notes/tags');

// The EvernoteImport schema: an Evernote export being imported, and how it's gone so far
export type EvernoteImport = {
  id: string, fileName: string, status: 'running' | 'done' | 'failed', notes: number,
  created: number, updated: number, unchanged: number, deleted: number, skippedFiles: number,
  error: string | null, createdAt: string,
};

// POST /notes/evernote-import: an .enex file imported, in the background, into a folder (null:
// one named after the file); GET /notes/evernote-imports/{id}: how it's going
export const importEvernote = async (file: File, folderId: string | null): Promise<EvernoteImport> => {
  const form = new FormData();
  form.append('file', file);
  const path = folderId === null ? '/notes/evernote-import' : `/notes/evernote-import?folder=${encodeURIComponent(folderId)}`;
  const res  = await fetch(`/api${path}`, { method: 'POST', body: form });

  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `Couldn't import the file: ${res.status} ${res.statusText}`);
  }
  else {
    return res.json();
  }
};

export const fetchEvernoteImport = (importId: string): Promise<EvernoteImport> => (
  requestJson('GET', `/notes/evernote-imports/${encodeURIComponent(importId)}`)
);

// POST /notes/move and /notes/delete: some of the reader's notes moved to a folder (null: none),
// or deleted
export const moveNotes = (noteIds: string[], folderId: string | null): Promise<{ moved: number }> => (
  requestJson('POST', '/notes/move', { noteIds, folderId })
);

export const deleteNotes = (noteIds: string[]): Promise<{ deleted: number }> => (
  requestJson('POST', '/notes/delete', { noteIds })
);

// POST /notes/printed: notes marked printed as cards, as they are now
export const markNotesPrinted = (noteIds: string[]): Promise<{ printed: number }> => (
  requestJson('POST', '/notes/printed', { noteIds })
);

export const createNote = (note: {
  bookId: string, pageNumber: number, quote: string, body: string, folderId: string | null,
}): Promise<Note> => requestJson('POST', '/notes', note);

export type NoteChange = {
  body?: string, bodyHtml?: string, title?: string, tags?: string[], folderId?: string | null,
};

export const updateNote = (noteId: string, change: NoteChange): Promise<Note> => (
  requestJson('PATCH', `/notes/${encodeURIComponent(noteId)}`, change)
);

// GET /notes/on-page: the reader's notes on a page of a book, the earliest first
export const fetchPageNotes = (bookId: string, pageNumber: number): Promise<{ items: Note[] }> => (
  requestJson('GET', `/notes/on-page?book=${encodeURIComponent(bookId)}&page=${pageNumber}`)
);

export const deleteNote = (noteId: string): Promise<void> => (
  requestNoContent('DELETE', `/notes/${encodeURIComponent(noteId)}`)
);

// The ApiToken schema: a personal token, for an app of the reader's to sync their notes with
// (an Obsidian vault); the token itself is given only when it's made
export type ApiToken = { id: string, name: string, createdAt: string, lastUsedAt: string | null };

export const fetchApiTokens = (): Promise<{ items: ApiToken[] }> => requestJson('GET', '/api-tokens');

export const createApiToken = (name: string): Promise<ApiToken & { token: string }> => (
  requestJson('POST', '/api-tokens', { name })
);

export const deleteApiToken = (tokenId: string): Promise<void> => (
  requestNoContent('DELETE', `/api-tokens/${encodeURIComponent(tokenId)}`)
);

// The KindleImport schema: what syncing a Kindle's clippings file did
export type KindleImport = {
  clippings: number, unread: number, created: number, updated: number, unchanged: number,
  deleted: number, matched: number, unmatched: number,
};

// POST /notes/kindle-import: a Kindle's "My Clippings.txt" synced into the reader's notes, those
// made put in a folder (null: their folder "Kindle")
export const importKindleClippings = async (text: string, folderId: string | null): Promise<KindleImport> => {
  const path = folderId === null ? '/notes/kindle-import' : `/notes/kindle-import?folder=${encodeURIComponent(folderId)}`;
  const res  = await fetch(`/api${path}`, {
    method:  'POST',
    headers: { 'Content-Type': 'text/plain; charset=utf-8' },
    body:    text,
  });

  if (!res.ok) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `Couldn't import the clippings: ${res.status} ${res.statusText}`);
  }
  else {
    return res.json();
  }
};

// POST /notes/kindle-rematch: the pages of the reader's Kindle notes on no book looked for again
export const rematchKindleClippings = (): Promise<{ matched: number, unmatched: number }> => (
  requestJson('POST', '/notes/kindle-rematch')
);

export const fetchNoteFolders = (): Promise<{ items: NoteFolder[] }> => requestJson('GET', '/note-folders');

// A folder made, at the top (parentId null) or in another
export const createNoteFolder = (name: string, parentId: string | null = null): Promise<NoteFolder> => (
  requestJson('POST', '/note-folders', {name, parentId})
);

// A folder renamed, moved into another (parentId; null: to the top), or given another card code
export const updateNoteFolder = (
  folderId: string, change: { name?: string, parentId?: string | null, cardCode?: string },
): Promise<NoteFolder> => requestJson('PATCH', `/note-folders/${encodeURIComponent(folderId)}`, change);

export const renameNoteFolder = (folderId: string, name: string): Promise<NoteFolder> => (
  updateNoteFolder(folderId, {name})
);

// What splitting a folder by book would do: a folder in it for each book of its notes (existing:
// one of that name is there already), how many notes move, and how many stay
export type SplitPreview = {
  folders: { name: string, existing: boolean, noteCount: number }[], moved: number, left: number,
};

export const fetchSplitPreview = (folderId: string, minNotes: number): Promise<SplitPreview> => (
  requestJson('GET', `/note-folders/${encodeURIComponent(folderId)}/split-by-book?min=${minNotes}`)
);

export const splitFolderByBook = (
  folderId: string, minNotes: number,
): Promise<{ created: number, moved: number, left: number }> => (
  requestJson('POST', `/note-folders/${encodeURIComponent(folderId)}/split-by-book`, {minNotes})
);

// The folders in a folder merged into it: their notes moved into it, and they deleted
export const mergeSubfolders = (folderId: string): Promise<{ moved: number, deleted: number }> => (
  requestJson('POST', `/note-folders/${encodeURIComponent(folderId)}/merge-subfolders`)
);

export const deleteNoteFolder = (folderId: string): Promise<void> => (
  requestNoContent('DELETE', `/note-folders/${encodeURIComponent(folderId)}`)
);

// Send a message (in a conversation, or starting one when conversationId is null), calling
// onEvent with each event of its answer as it comes. Throws ApiError when it's refused before
// answering (429 at a limit). signal: aborting it stops the answer.
export const sendChatMessage = async (
  body: { conversationId: string | null, content: string },
  onEvent: (event: ChatEvent) => void,
  signal?: AbortSignal,
): Promise<void> => {
  const res = await fetch('/api/chats/messages', {
    method:  'POST',
    headers: { 'Content-Type': 'application/json' },
    body:    JSON.stringify(body),
    ...(signal === undefined ? {} : { signal }),
  });

  if (!res.ok || res.body === null) {
    const message = await res.json().then((b) => b?.message, () => undefined);
    throw new ApiError(res.status, message ?? `Couldn't send the message: ${res.status} ${res.statusText}`);
  }
  else {
    const reader  = res.body.pipeThrough(new TextDecoderStream()).getReader();
    let buffered  = '';

    for (;;) {
      const { value, done } = await reader.read();
      if (done) {
        break;
      }
      else {
        buffered += value;
        const events = buffered.split('\n\n');
        buffered     = events.pop() ?? '';
        for (const event of events) {
          const data = event.split('\n').filter((l) => l.startsWith('data:')).map((l) => l.slice(5).trim()).join('');
          if (data.length > 0) {
            onEvent(JSON.parse(data) as ChatEvent);
          }
        }
      }
    }
  }
};
