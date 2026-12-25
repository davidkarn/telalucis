import { QueryClient, queryOptions } from '@tanstack/react-query'
import {
  fetchAdminAnalytics, fetchAdminImportStats, fetchAdminBooks, fetchAdminCitationInsights, fetchAdminCitations, fetchAdminDashboard,
  fetchAdminBookCopyrights, fetchAdminQueuedBooks, fetchChatReaders, fetchChatReaderFlags, fetchAdminSession, fetchCurrentUser, fetchSearch,
  fetchAuthor, fetchAuthors, fetchJournal, fetchJournalIssue, fetchJournalIssues, fetchJournals,
  fetchBook, fetchBooks, fetchMostCited, fetchBookOverview, fetchCategory, fetchCategoryGroups, fetchCitationSourcePage, fetchPage, fetchPages, fetchPageCitations, fetchParallelPage,
  fetchPageOrder,
  fetchConversations, fetchConversation, fetchEvernoteImport, fetchNoteFolders, fetchNotes, fetchNotesBooks, fetchNotesTags, fetchApiTokens, fetchPageNotes, fetchSplitPreview, fetchLatinWord, fetchPageWords, fetchParallelPageWords,
  type NotesFilter, type NotesFolder,
} from './api'
import { INITIAL_DATA_ID, initialDataOf } from './core/initial_data'

// The app's one QueryClient (see main.tsx). Books and pages don't change while they're open, so
// data stays fresh for a while and isn't refetched when the window regains focus.
export const queryClient = new QueryClient({
  defaultOptions: {
    queries: {
      staleTime:            5 * 60 * 1000,
      refetchOnWindowFocus: false,
      retry:                1,
    },
  },
});


// authorId: only that author's books; journalIssueId: only that journal issue's articles;
// language: only books in it ('la')
export const booksQuery = (
  opts: {
    offset: number, length: number, query: string, authorId?: string, journalIssueId?: string,
    language?: string, categoryIds?: string[],
  }
) => queryOptions({
  queryKey: ['books', opts],
  queryFn:  () => fetchBooks(opts),
});

// What a book's own page shows besides its text, length books in each list
export const bookOverviewQuery = (bookId: string, length: number) => queryOptions({
  queryKey: ['book', bookId, 'overview', length],
  queryFn:  () => fetchBookOverview(bookId, length),
});

// The groups of books' categories named (all, when none are), each with its categories by how
// many books they hold (`length` at most)
export const categoryGroupsQuery = (groups: string[], length?: number) => queryOptions({
  queryKey: ['category-groups', groups, length],
  queryFn:  () => fetchCategoryGroups(groups, length),
});

// A category, and the other categories to narrow it by (among the books in `withIds` too)
export const categoryQuery = (categoryId: string, withIds: string[]) => queryOptions({
  queryKey: ['category', categoryId, withIds],
  queryFn:  () => fetchCategory(categoryId, withIds),
});

// The books cited most (language: only those in it)
export const mostCitedQuery = (opts: { length: number, language?: string }) => queryOptions({
  queryKey: ['books', 'most-cited', opts],
  queryFn:  () => fetchMostCited(opts),
});

export const journalsQuery = () => queryOptions({
  queryKey: ['journals'],
  queryFn:  fetchJournals,
});

export const journalQuery = (journalId: string) => queryOptions({
  queryKey: ['journal', journalId],
  queryFn:  () => fetchJournal(journalId),
});

export const journalIssuesQuery = (journalId: string, opts: { offset: number, length: number }) => (
  queryOptions({
    queryKey: ['journalIssues', journalId, opts],
    queryFn:  () => fetchJournalIssues(journalId, opts),
  })
);

export const journalIssueQuery = (journalId: string, issueId: string) => queryOptions({
  queryKey: ['journalIssue', journalId, issueId],
  queryFn:  () => fetchJournalIssue(journalId, issueId),
});

export const authorsQuery = (opts: { offset: number, length: number, query: string }) => (
  queryOptions({
    queryKey: ['authors', opts],
    queryFn:  () => fetchAuthors(opts),
  })
);

export const authorQuery = (authorId: string) => queryOptions({
  queryKey: ['author', authorId],
  queryFn:  () => fetchAuthor(authorId),
});

const bookVolumeKey = (bookId: string, volume: number) => ['book', bookId, 'volume', volume];

// A book opened to `volume`; without one, to the volume holding `pageId` (volume 1 when it's
// undefined too), which is then cached as that volume as well
export const bookQuery = (bookId: string, volume?: number, pageId?: number) => (
  volume !== undefined || pageId === undefined
    ? queryOptions({
      queryKey: bookVolumeKey(bookId, volume ?? 1),
      queryFn:  () => fetchBook(bookId, { volume: volume ?? 1 }),
    })
    : queryOptions({
      queryKey: ['book', bookId, 'volumeOfPage', pageId],
      queryFn:  async() => {
        const book = await fetchBook(bookId, { pageId });
        queryClient.setQueryData(bookVolumeKey(bookId, book.volume), book);
        return book;
      },
    })
);

// A book volume's pageOrder with its pages' citations counted (see fetchPageOrder)
export const pageOrderQuery = (bookId: string, volume: number) => queryOptions({
  queryKey: ['book', bookId, 'volume', volume, 'pageOrder'],
  queryFn:  () => fetchPageOrder(bookId, volume),
});

// The citations of a page in other books (see fetchPageCitations)
export const pageCitationsQuery = (bookId: string, pageId: number) => queryOptions({
  queryKey: ['book', bookId, 'page', pageId, 'citations'],
  queryFn:  () => fetchPageCitations(bookId, pageId),
});

// A parallel text's blocks on a page, fetched only while it's shown
export const parallelPageQuery = (bookId: string, parallelTextId: string, pageId: number) => queryOptions({
  queryKey: ['book', bookId, 'page', pageId, 'parallel', parallelTextId],
  queryFn:  () => fetchParallelPage(bookId, parallelTextId, pageId),
});

// A page's Latin words (its own text's, or a Latin parallel text's): they don't change while
// the page is open
export const pageWordsQuery = (bookId: string, pageId: number) => queryOptions({
  queryKey:  ['book', bookId, 'page', pageId, 'words'],
  queryFn:   () => fetchPageWords(bookId, pageId),
  staleTime: Infinity,
});

export const parallelWordsQuery = (bookId: string, parallelTextId: string, pageId: number) => queryOptions({
  queryKey:  ['book', bookId, 'page', pageId, 'parallel', parallelTextId, 'words'],
  queryFn:   () => fetchParallelPageWords(bookId, parallelTextId, pageId),
  staleTime: Infinity,
});

// A Latin word's dictionary entries, by its lookup key
export const latinWordQuery = (key: string) => queryOptions({
  queryKey:  ['latin', 'word', key],
  queryFn:   () => fetchLatinWord(key),
  staleTime: Infinity,
});

export const pageQuery = (bookId: string, pageId: number) => queryOptions({
  queryKey: ['book', bookId, 'page', pageId],
  queryFn:  () => fetchPage(bookId, pageId),
});

// A reading section's pages, asked for at once: each then cached as pageQuery caches it, so a
// page of the section opened a page at a time is shown without being asked for again
export const sectionPagesQuery = (bookId: string, from: number, to: number) => queryOptions({
  queryKey: ['book', bookId, 'pages', from, to],
  queryFn:  async () => {
    const pages = await fetchPages(bookId, from, to);
    pages.forEach((page) => queryClient.setQueryData(pageQuery(bookId, page.pageNumber).queryKey, page));
    return pages;
  },
});

// The book and page the page's HTML came with (see core/initial_data.ts), cached as their
// queries would cache them, so they're shown without being asked for. The <script> holding them
// is removed once read: it's of the first page opened only.
export const seedInitialData = (): void => {
  const script  = document.getElementById(INITIAL_DATA_ID)
  const initial = initialDataOf(script?.textContent)
  script?.remove()

  if (initial.book !== undefined) {
    const { bookId, volume, pageId, data } = initial.book
    queryClient.setQueryData(bookQuery(bookId, volume, pageId).queryKey, data)
    queryClient.setQueryData(bookVolumeKey(bookId, data.volume), data)
  }
  if (initial.page !== undefined) {
    queryClient.setQueryData(pageQuery(initial.page.bookId, initial.page.pageId).queryKey, initial.page.data)
  }
}

// Fetched when a citation is expanded: a much cited page has hundreds of citations, each on a
// page of its own
export const citationSourcePageQuery = (citationId: string) => queryOptions({
  queryKey: ['citation', citationId, 'sourcePage'],
  queryFn:  () => fetchCitationSourcePage(citationId),
});

// A page of the blocks of text matching a search term (GET /search)
export const searchQuery = (opts: { q: string, offset: number, length: number }) => queryOptions({
  queryKey: ['search', opts],
  queryFn:  () => fetchSearch(opts),
});

// The signed-in reader, if any: fetched once a page load, and again after signing out
export const currentUserQuery = () => queryOptions({
  queryKey:  ['auth', 'me'],
  queryFn:   fetchCurrentUser,
  staleTime: Infinity,
  retry:     false,
});

// The admin panel: fetched again whenever it's opened, as the queue changes while the CLI runs
export const adminSessionQuery = () => queryOptions({
  queryKey:  ['admin', 'session'],
  queryFn:   fetchAdminSession,
  staleTime: 0,
  retry:     false,
});

export const adminDashboardQuery = () => queryOptions({
  queryKey:  ['admin', 'dashboard'],
  queryFn:   fetchAdminDashboard,
  staleTime: 0,
  retry:     false,
});

export const adminAnalyticsQuery = (days: number) => queryOptions({
  queryKey:  ['admin', 'analytics', days],
  queryFn:   () => fetchAdminAnalytics(days),
  staleTime: 0,
  retry:     false,
});

export const adminImportStatsQuery = (days: number) => queryOptions({
  queryKey:  ['admin', 'importStats', days],
  queryFn:   () => fetchAdminImportStats(days),
  staleTime: 0,
  retry:     false,
});

export const adminCitationInsightsQuery = () => queryOptions({
  queryKey:  ['admin', 'citationInsights'],
  queryFn:   fetchAdminCitationInsights,
  staleTime: 0,
  retry:     false,
});

export const adminCitationsQuery = (
  opts: Parameters<typeof fetchAdminCitations>[0]
) => queryOptions({
  queryKey:  ['admin', 'citations', opts],
  queryFn:   () => fetchAdminCitations(opts),
  staleTime: 0,
  retry:     false,
});

export const adminBooksQuery = (opts: Parameters<typeof fetchAdminBooks>[0]) => queryOptions({
  queryKey:  ['admin', 'books', opts],
  queryFn:   () => fetchAdminBooks(opts),
  staleTime: 0,
  retry:     false,
});

export const adminBookCopyrightsQuery = (
  opts: Parameters<typeof fetchAdminBookCopyrights>[0]
) => queryOptions({
  queryKey:  ['admin', 'bookCopyrights', opts],
  queryFn:   () => fetchAdminBookCopyrights(opts),
  staleTime: 0,
  retry:     false,
});

// The readers whose chat messages were flagged, and a reader's flags
export const chatReadersQuery = (opts: Parameters<typeof fetchChatReaders>[0]) => queryOptions({
  queryKey: ['admin', 'chat-readers', opts],
  queryFn:  () => fetchChatReaders(opts),
});

export const chatReaderFlagsQuery = (userId: string) => queryOptions({
  queryKey: ['admin', 'chat-readers', userId, 'flags'],
  queryFn:  () => fetchChatReaderFlags(userId),
});

export const adminQueuedBooksQuery = (
  opts: Parameters<typeof fetchAdminQueuedBooks>[0]
) => queryOptions({
  queryKey:  ['admin', 'queuedBooks', opts],
  queryFn:   () => fetchAdminQueuedBooks(opts),
  staleTime: 0,
  retry:     false,
});

// The signed-in reader's chats, and today's usage against the limits
export const conversationsQuery = () => queryOptions({
  queryKey:  ['chats'],
  queryFn:   fetchConversations,
  staleTime: 0,
});

export const conversationQuery = (conversationId: string) => queryOptions({
  queryKey:  ['chats', conversationId],
  queryFn:   () => fetchConversation(conversationId),
  staleTime: 0,
});

// The signed-in reader's notes: all of them (null), those in no folder ('unfiled'), or a
// folder's; and their folders. Everything about notes is under ['notes'], to refetch at once.
export const notesQuery = (folder: NotesFolder, filter: NotesFilter, nested = false) => queryOptions({
  queryKey:  ['notes', 'list', folder, filter, nested],
  queryFn:   () => fetchNotes(folder, filter, nested),
  staleTime: 0,
});

// The tags of the reader's notes, with how many notes have each
// The reader's notes on a page of a book (under ['notes'], so made or changed
// notes refresh them)
export const pageNotesQuery = (bookId: string, pageNumber: number) => queryOptions({
  queryKey:  ['notes', 'page', bookId, pageNumber],
  queryFn:   () => fetchPageNotes(bookId, pageNumber),
  staleTime: 60_000,
});

// The reader's personal tokens (for an app syncing their notes)
export const apiTokensQuery = () => queryOptions({
  queryKey: ['api-tokens'],
  queryFn:  fetchApiTokens,
});

export const notesTagsQuery = () => queryOptions({
  queryKey:  ['notes', 'tags'],
  queryFn:   fetchNotesTags,
  staleTime: 0,
});

// How an Evernote import is going: asked again each second while it runs
export const evernoteImportQuery = (importId: string) => queryOptions({
  queryKey:        ['notes', 'evernote-import', importId],
  queryFn:         () => fetchEvernoteImport(importId),
  refetchInterval: (q) => (q.state.data?.status === 'running' ? 1000 : false),
});

// The books the reader's notes are on, for the filters' suggestions
export const notesBooksQuery = () => queryOptions({
  queryKey:  ['notes', 'books'],
  queryFn:   fetchNotesBooks,
  staleTime: 0,
});

// What splitting a folder by book would do (with at least minNotes a book)
export const splitPreviewQuery = (folderId: string, minNotes: number) => queryOptions({
  queryKey:  ['notes', 'folders', folderId, 'split', minNotes],
  queryFn:   () => fetchSplitPreview(folderId, minNotes),
  staleTime: 0,
});

export const noteFoldersQuery = () => queryOptions({
  queryKey:  ['notes', 'folders'],
  queryFn:   fetchNoteFolders,
  staleTime: 0,
});
