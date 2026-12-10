// The citations of each cited book counted (BookSql.citedCountsSql), cached in
// book_cited_counts_cache (migrations/0059_create_book_cited_counts_cache.ts).
// Filled whole, the first time it's asked for after being emptied; emptied
// with page_cited_counts_cache (PageCitedCountsCacheActions.clearCachedCounts,
// which every change to what's counted calls).
import { sql, type Kysely, type RawBuilder } from 'kysely';
import type { Database } from '../api/database.ts';
import { BookSql } from './books.ts';

// Fill the cache when it's empty. The table is locked first, so a filling
// waits for a clearing still in its transaction (and counts what it left),
// and a second filling waits for the first, then finds it full.
const fillCachedCounts = async(db: Kysely<Database>): Promise<void> => {
  const cached = await db.selectFrom('book_cited_counts_cache').select('book_id').limit(1)
    .executeTakeFirst();

  if (cached === undefined) {
    await db.transaction().execute(async(trx) => {
      await sql`lock table book_cited_counts_cache in share row exclusive mode`.execute(trx);
      await sql`insert into book_cited_counts_cache (book_id, n)
        select cited.book_id, cited.n from ${ BookSql.citedCountsSql() } cited
        where not exists (select 1 from book_cited_counts_cache)`.execute(trx);
    });
  }
};

// SQL: the cached counts, as a table of (book_id, n); filled first by
// fillCachedCounts
const cachedCountsSql = (): RawBuilder<{ book_id: string, n: number }> => (
  sql<{ book_id: string, n: number }>`(select book_id, n from book_cited_counts_cache)`
);

export const BookCitedCountsCacheActions = { fillCachedCounts };
export const BookCitedCountsCacheSql = { cachedCountsSql };
