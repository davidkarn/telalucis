// What GET /books/{bookId}/pages/{pageId}/citations answers for a page,
// cached whole in page_citations_cache
// (migrations/0061_create_page_citations_cache.ts). Filled a page at a time
// as they're asked for; cleared with page_cited_counts_cache
// (PageCitedCountsCacheActions.clearCachedCounts, which every change to the
// citations, pages or copyright statuses calls).
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';

// A page's cached answer; undefined when it isn't cached
const findCachedCitations = async(
  db: Kysely<Database>, bookId: string, pageNumber: number
): Promise<unknown> => (
  (await db.selectFrom('page_citations_cache')
    .select('page_citations_cache.citations')
    .where('page_citations_cache.book_id', '=', bookId)
    .where('page_citations_cache.page_number', '=', pageNumber)
    .executeTakeFirst())?.citations
);

// Cache a page's answer, replacing any cached
const saveCachedCitations = (
  db: Kysely<Database>, bookId: string, pageNumber: number, citations: unknown
) => (
  db.insertInto('page_citations_cache')
    .values({ book_id: bookId, page_number: pageNumber, citations: JSON.stringify(citations) })
    .onConflict((oc) => oc.columns(['book_id', 'page_number']).doUpdateSet((eb) => ({
      citations:  eb.ref('excluded.citations'),
      created_at: eb.fn('now'),
    })))
    .execute()
);

export const PageCitationsCacheQueries = { findCachedCitations };
export const PageCitationsCacheActions = { saveCachedCitations };
