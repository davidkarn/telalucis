import { Inject, Injectable } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { DB } from './database.module';
import type { Database } from './database';
import { NEXT_UP_STATUS, statusCounts, type QueueStatus } from '../core/queued_books';
import {
  QueuedBookImportsActions, QueuedBookImportsQueries, QueuedBookImportsScopes, type QueuedBookSort,
} from '../model/queued_book_imports';
import { byScore, isGivenToModel, MAX_PROMPT_SCORE } from '../core/footnote_extraction';
import { FootnoteExtractionInsightQueries } from '../model/footnote_extraction_insights';
import { CitationScopes, type CitationMatch } from '../model/citations';
import { DbScopes, withScopes } from '../model/model_utils';
import { ChatFlagActions, ChatFlagQueries } from '../model/chat_flags.ts';
import { BookScopes, BookSelectors, type BookSort } from '../model/books';
import {
  CopyrightStatusCheckActions, CopyrightStatusCheckQueries,
  type BookCopyrightStatus, type CopyrightFilter, type CopyrightSort,
} from '../model/copyright_status_checks';
import { shownInSearches, type CopyrightStatus } from '../core/copyright_status';
import {
  analyticsDays, analyticsSince, dailyAnalytics, periodTotals, SESSION_GAP_MINUTES, sessionBuckets,
  spread, type AnalyticsDay, type PeriodTotals, type SessionBucket, type Spread,
} from '../core/analytics.ts';
import { importStats, type ImportStats } from '../core/import_stats.ts';
import { ImportStatsQueries } from '../model/import_stats.ts';
import { AnalyticsQueries, type MadeTotals } from '../model/analytics.ts';
import { PageViewQueries } from '../model/page_views.ts';

// How many of the books next up the dashboard lists
const NEXT_UP_COUNT = 10;

// The AdminDashboard schema in api.yaml
export type AdminDashboard = {
  statusCounts: { status: QueueStatus, count: number }[],
  nextUp: {
    id: string,
    title: string,
    author: string,
    archiveUrl: string | null,
    pdfUrl: string | null,
    status: QueueStatus,
  }[],
};

// How many of the most read books and pages the analytics lists
const TOP_COUNT = 20;

// The AdminAnalytics schema in api.yaml (see core/analytics.ts). period:
// the sessions, views and things made over the days; totals: the accounts,
// conversations and notes there are now
export type AdminAnalytics = {
  days: number,
  sessionGapMinutes: number,
  totals: MadeTotals,
  period: PeriodTotals,
  perSession: { pages: Spread, books: Spread },
  pagesPerSession: SessionBucket[],
  daily: AnalyticsDay[],
  topBooks: { bookId: string, title: string, author: string, views: number, visitors: number }[],
  topPages: {
    bookId: string, title: string, pageNumber: number, printedPageNumber: string | null,
    views: number, visitors: number,
  }[],
};

// The AdminImportStats schema in api.yaml (see core/import_stats.ts)
export type AdminImportStats = ImportStats & { days: number };

// The CitationInsights schema in api.yaml
export type CitationInsights = {
  maxPromptScore: number,
  insights: { id: string, insight: string, score: number | null, givenToModel: boolean }[],
};

// The AdminCitations schema in api.yaml. sourceFootnotePage: the citing page, a pageId of
// sourceBookId. referenceBookTitle: null when the citation isn't matched, or is matched to an id
// that's no book in the collection itself (an alternate id, "bible").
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

// The AdminBook schema in api.yaml. citationsTo: citations in other books pointing at it (or one
// of its alternate ids); citationsFrom: those in its own footnotes; unmatchedFrom: those of its own
// not pointing at the book they cite.
export type AdminBook = {
  id: string,
  title: string,
  author: string,
  citationsTo: number,
  citationsFrom: number,
  unmatchedFrom: number,
};

// The AdminQueuedBook schema in api.yaml. importedBookId: the book it was imported as, once it is.
// prioritizedAt: when it was moved to the top of the queue, if it was; deprioritizedAt: to the
// bottom, if it was (and not to the top since).
export type AdminQueuedBook = {
  id: string,
  title: string,
  author: string,
  status: QueueStatus,
  archiveUrl: string | null,
  importedBookId: string | null,
  importedBookTitle: string | null,
  prioritizedAt: string | null,  // ISO 8601
  deprioritizedAt: string | null,  // ISO 8601
  createdAt: string,
  updatedAt: string,
};

// The AdminBookCopyright schema in api.yaml: a book and its latest copyright status check (status,
// notes, manual and checkedAt null when it was never checked). manual: set by hand here rather
// than judged by an LLM; shownInSearches: whether the library's searches list it.
export type AdminBookCopyright = {
  bookId: string,
  title: string,
  author: string,
  status: CopyrightStatus | null,
  notes: string | null,
  manual: boolean | null,
  checkedAt: string | null,  // ISO 8601
  shownInSearches: boolean,
};

const toAdminBookCopyright = (r: BookCopyrightStatus): AdminBookCopyright => ({
  bookId:          r.book_id,
  title:           r.title,
  author:          r.author,
  status:          r.status,
  notes:           r.notes,
  manual:          r.manual,
  checkedAt:       r.checked_at === null ? null : r.checked_at.toISOString(),
  shownInSearches: shownInSearches(r.status),
});

@Injectable()
export class AdminService {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  // The readers whose chat messages were flagged, the latest flagged first
  // (suspended: only those whose chat is suspended); see model/chat_flags.ts
  chatReaders(opts: { suspended: boolean, offset: number, length: number }) {
    return ChatFlagQueries.findFlaggedReaders(this.db, opts);
  }

  // A reader's latest flags
  chatReaderFlags(userId: string, length: number) {
    return ChatFlagQueries.findReaderFlags(this.db, userId, length);
  }

  // Suspend a reader's chat with the reason they're shown, or lift it (null);
  // whether there was such a reader
  setChatSuspension(userId: string, reason: string | null) {
    return ChatFlagActions.setSuspension(this.db, userId, reason);
  }

  // The analytics of the last `days` days, today (UTC) the last
  async analytics(days: number): Promise<AdminAnalytics> {
    const dayList = analyticsDays(new Date(), days);
    const since   = analyticsSince(dayList);

    const [sessions, views, accounts, conversations, notes] = await Promise.all([
      PageViewQueries.findSessions(this.db, since, SESSION_GAP_MINUTES),
      PageViewQueries.findDailyViews(this.db, since),
      AnalyticsQueries.findDailyMade(this.db, 'users', since),
      AnalyticsQueries.findDailyMade(this.db, 'conversations', since),
      AnalyticsQueries.findDailyMade(this.db, 'notes', since),
    ]);
    const [totals, topBooks, topPages]                      = await Promise.all([
      AnalyticsQueries.countMade(this.db),
      PageViewQueries.findTopBooks(this.db, since, TOP_COUNT),
      PageViewQueries.findTopPages(this.db, since, TOP_COUNT),
    ]);
    const visitors                                          = views.map((v) => ({ day: v.day, count: v.visitors }));
    const daily                                             = dailyAnalytics(dayList, { sessions, visitors, accounts, conversations, notes });

    return {
      days,
      sessionGapMinutes: SESSION_GAP_MINUTES,
      totals,
      period:            periodTotals(daily),
      perSession:        {
        pages: spread(sessions.map((s) => s.pages)),
        books: spread(sessions.map((s) => s.books)),
      },
      pagesPerSession: sessionBuckets(sessions),
      daily,
      topBooks:        topBooks.map((b) => ({
        bookId: b.book_id, title: b.title, author: b.author, views: b.views, visitors: b.visitors,
      })),
      topPages: topPages.map((p) => ({
        bookId:            p.book_id,
        title:             p.title,
        pageNumber:        p.page_number,
        printedPageNumber: p.printed_page_number,
        views:             p.views,
        visitors:          p.visitors,
      })),
    };
  }

  async importStats(days: number): Promise<AdminImportStats> {
    const counts = await ImportStatsQueries.findMilestoneCounts(this.db);
    return { days, ...importStats(analyticsDays(new Date(), days), counts) };
  }

  async dashboard(): Promise<AdminDashboard> {
    const counts = await QueuedBookImportsQueries.countByStatus(this.db);
    const next   = await QueuedBookImportsQueries.findNextQueuedBooks(this.db, NEXT_UP_STATUS, NEXT_UP_COUNT);

    return {
      statusCounts: statusCounts(counts),
      nextUp:       next.map((b) => ({
        id:         b.id,
        title:      b.title,
        author:     b.author,
        archiveUrl: b.archive_url,
        pdfUrl:     b.pdf_url,
        status:     b.status,
      })),
    };
  }

  // Every footnote extraction insight with its score, most widely applying first, and whether it's
  // given the model when extracting citations (see core/footnote_extraction.ts)
  async citationInsights(): Promise<CitationInsights> {
    const insights = await FootnoteExtractionInsightQueries.findInsights(this.db);

    return {
      maxPromptScore: MAX_PROMPT_SCORE,
      insights:       byScore(insights).map((i) => ({
        id:           i.id,
        insight:      i.insight,
        score:        i.score,
        givenToModel: isGivenToModel(i.score),
      })),
    };
  }

  // A page of the citations, by author then title: those whose title, author, collection, issue or
  // raw text contains
  // `query`, in the book sourceBookId (any, without one), matched to the book they cite or not;
  // and how many there are in all
  async citations(opts: {
    query: string, sourceBookId: string | undefined, match: CitationMatch, offset: number, length: number,
  }): Promise<{ items: AdminCitation[], count: number }> {
    const filtered = () => withScopes(this.db.selectFrom('citations'), [
      CitationScopes.matchingSearch(opts.query),
      CitationScopes.inBook(opts.sourceBookId),
      CitationScopes.withMatch(opts.match),
    ]);

    const rows = await withScopes(filtered(), [
      CitationScopes.sortedByAuthorAndTitle(),
      DbScopes.offsetAndLimitScope(opts.offset, opts.length),
    ])
      .leftJoin('books as source', 'source.id', 'citations.source_book_id')
      .leftJoin('books as reference', 'reference.id', 'citations.reference_book_id')
      .select([
        'citations.id', 'citations.author', 'citations.title', 'citations.collection', 'citations.issue',
        'citations.location', 'citations.raw',
        'citations.source_book_id', 'citations.source_footnote_page', 'citations.reference_book_id',
        'source.title as source_title', 'reference.title as reference_title',
      ])
      .execute();

    const total = await filtered()
      .select((eb) => eb.fn.countAll<string>().as('count'))
      .executeTakeFirstOrThrow();

    return {
      items: rows.map((r) => ({
        id:                 r.id,
        author:             r.author,
        title:              r.title,
        collection:         r.collection,
        issue:              r.issue,
        location:           r.location,
        raw:                r.raw,
        sourceBookId:       r.source_book_id,
        sourceBookTitle:    r.source_title ?? null,
        sourceFootnotePage: r.source_footnote_page,
        referenceBookId:    r.reference_book_id,
        referenceBookTitle: r.reference_title ?? null,
      })),
      count: Number(total.count),
    };
  }

  // A page of the books, those whose title or author contains `query`, sorted by title or by
  // their citations, the most first; and how many there are in all
  async books(opts: {
    query: string, sort: BookSort, offset: number, length: number,
  }): Promise<{ items: AdminBook[], count: number }> {
    const rows = await withScopes(this.db.selectFrom('books'), [
      BookScopes.scopedToQuery(opts.query),
      BookScopes.sortedBy(opts.sort),
      DbScopes.offsetAndLimitScope(opts.offset, opts.length),
    ])
      .select((eb) => [
        'books.id', 'books.title', 'books.author',
        BookSelectors.citedByCount(eb),
        BookSelectors.citationsFromCount(eb),
        BookSelectors.unmatchedFromCount(eb),
      ])
      .execute();

    const total = await withScopes(this.db.selectFrom('books'), [BookScopes.scopedToQuery(opts.query)])
      .select((eb) => eb.fn.countAll<string>().as('count'))
      .executeTakeFirstOrThrow();

    return {
      items: rows.map((r) => ({
        id:            r.id,
        title:         r.title,
        author:        r.author,
        citationsTo:   Number(r.cited_by_count ?? 0),
        citationsFrom: Number(r.citations_from_count ?? 0),
        unmatchedFrom: Number(r.unmatched_from_count ?? 0),
      })),
      count: Number(total.count),
    };
  }

  // A page of the queued books, by status (in pipeline order) or by when they were created or
  // updated, then queue order: those whose title or author contains `query`, with `status` (any,
  // without one); and how many there are in all
  async queuedBooks(opts: {
    query: string, status: QueueStatus | undefined, sort: QueuedBookSort, offset: number, length: number,
  }): Promise<{ items: AdminQueuedBook[], count: number }> {
    const filtered = () => withScopes(this.db.selectFrom('queued_book_imports'), [
      QueuedBookImportsScopes.matchingSearch(opts.query),
      QueuedBookImportsScopes.withStatus(opts.status),
    ]);

    const rows = await withScopes(filtered(), [
      QueuedBookImportsScopes.sortedBy(opts.sort),
      DbScopes.offsetAndLimitScope(opts.offset, opts.length),
    ])
      .leftJoin('books as imported', 'imported.id', 'queued_book_imports.imported_book_id')
      .select([
        'queued_book_imports.id', 'queued_book_imports.title', 'queued_book_imports.author',
        'queued_book_imports.status', 'queued_book_imports.archive_url',
        'queued_book_imports.imported_book_id', 'imported.title as imported_title',
        'queued_book_imports.prioritized_at', 'queued_book_imports.deprioritized_at',
        'queued_book_imports.created_at', 'queued_book_imports.updated_at',
      ])
      .execute();

    const total = await filtered()
      .select((eb) => eb.fn.countAll<string>().as('count'))
      .executeTakeFirstOrThrow();

    return {
      items: rows.map((r) => ({
        id:                r.id,
        title:             r.title,
        author:            r.author,
        status:            r.status,
        archiveUrl:        r.archive_url,
        importedBookId:    r.imported_book_id,
        importedBookTitle: r.imported_title ?? null,
        prioritizedAt:     r.prioritized_at === null ? null : r.prioritized_at.toISOString(),
        deprioritizedAt:   r.deprioritized_at === null ? null : r.deprioritized_at.toISOString(),
        createdAt:         r.created_at.toISOString(),
        updatedAt:         r.updated_at.toISOString(),
      })),
      count: Number(total.count),
    };
  }

  // Move a queued book to the top of the queue; false when there's no such book
  moveQueuedBookToTop(id: string): Promise<boolean> {
    return QueuedBookImportsActions.moveQueuedBookToTop(this.db, id);
  }

  // Move a queued book to the bottom of the queue; false when there's no such book
  moveQueuedBookToBottom(id: string): Promise<boolean> {
    return QueuedBookImportsActions.moveQueuedBookToBottom(this.db, id);
  }

  // Put a book stuck importing back in the queue, to be imported again (see
  // QueuedBookImportsActions.resetStuckImport)
  resetStuckImport(id: string): Promise<'reset' | 'notFound' | 'notImporting'> {
    return QueuedBookImportsActions.resetStuckImport(this.db, id);
  }

  // A page of the books with their latest copyright status checks, those whose title or author
  // contains `query`, filtered by status and sorted by title, status or when last checked; and
  // how many there are in all
  async bookCopyrights(opts: {
    query: string, filter: CopyrightFilter, sort: CopyrightSort, offset: number, length: number,
  }): Promise<{ items: AdminBookCopyright[], count: number }> {
    const { rows, count } = await CopyrightStatusCheckQueries.findBookStatuses(this.db, opts);
    return { items: rows.map(toAdminBookCopyright), count };
  }

  // Set a book's copyright status by hand: a check of its own, its latest. null when there's no
  // such book.
  async setBookCopyright(
    bookId: string, status: CopyrightStatus, notes: string
  ): Promise<AdminBookCopyright | null> {
    const book = await this.db.selectFrom('books').select('books.id')
      .where('books.id', '=', bookId)
      .executeTakeFirst();

    if (book === undefined) {
      return null;
    }
    else {
      await CopyrightStatusCheckActions.saveCheck(this.db, { bookId, status, notes }, true);
      const { rows } = await CopyrightStatusCheckQueries.findBookStatuses(this.db, {
        query: '', filter: 'all', sort: 'title', offset: 0, length: 1, bookId,
      });
      return rows[0] === undefined ? null : toAdminBookCopyright(rows[0]);
    }
  }
}
