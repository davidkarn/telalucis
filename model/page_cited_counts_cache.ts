// The citations of each of a book's pages counted (citedCountsByPage in model/page_citations.ts),
// cached in page_cited_counts_cache. A change to what's counted clears the books it changes
// (clearCachedCountsOf), which refill a book at a time as their counts are asked for: new or
// relinked citations (the books they pointed at and point at now), a book's pages or page
// citation parts saved again (the book), or a copyright status set (the books its citations
// point at: withheld books' citations aren't counted).
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';

// A book's cached counts, by page number; null when they aren't cached
const findCachedCounts = async(
  db: Kysely<Database>, bookId: string
): Promise<Map<number, number> | null> => {
  const row = await db.selectFrom('page_cited_counts_cache')
    .select('page_cited_counts_cache.counts')
    .where('page_cited_counts_cache.book_id', '=', bookId)
    .executeTakeFirst();

  return row === undefined
    ? null
    : new Map(Object.entries(row.counts).map(([page, n]) => [Number(page), n]));
};

// Cache a book's counts, replacing any cached
const saveCachedCounts = (db: Kysely<Database>, bookId: string, counts: Map<number, number>) => (
  db.insertInto('page_cited_counts_cache')
    .values({ book_id: bookId, counts: JSON.stringify(Object.fromEntries(counts)) })
    .onConflict((oc) => oc.column('book_id').doUpdateSet((eb) => ({
      counts:     eb.ref('excluded.counts'),
      created_at: eb.fn('now'),
    })))
    .execute()
);

// Clear every book's cached counts, and the other caches that change with
// them: the counts of each book's citations (model/book_cited_counts_cache.ts)
// and each page's citations (model/page_citations_cache.ts). For a change no
// action makes (alternate ids changed by hand, say); the actions clear only
// the books they change (clearCachedCountsOf).
const clearCachedCounts = async(db: Kysely<Database>): Promise<void> => {
  await db.deleteFrom('page_cited_counts_cache').execute();
  await db.deleteFrom('book_cited_counts_cache').execute();
  await db.deleteFrom('page_citations_cache').execute();
};

// The ids these citations point at (their reference_book_id), or those a book's own citations
// (in its footnotes) do: the books a change to them changes, before and after it
const findCitedIds = async(
  db: Kysely<Database>, of: { citationIds: string[] } | { sourceBookId: string },
): Promise<string[]> => {
  const rows = await ('citationIds' in of
    ? sql<{ id: string }>`select distinct reference_book_id as id from citations
        where id = any(${ of.citationIds }::bigint[]) and reference_book_id is not null`
    : sql<{ id: string }>`select distinct reference_book_id as id from citations
        where source_book_id = ${ of.sourceBookId } and reference_book_id is not null`
  ).execute(db);

  return rows.rows.map((r) => r.id);
};

// Clear the caches of the books whose citations changed (ids citations point at, each also
// the book it's an alternate id of): their pages' counts and citations, and count their
// citations again (the counts of every book's, when they're cached: emptied, the whole cache
// fills again when next asked for). db: the transaction making the change, so they're
// cleared with it.
const clearCachedCountsOf = async(db: Kysely<Database>, ids: string[]): Promise<void> => {
  const cited = [...new Set(ids)];

  if (cited.length === 0) {
    return;
  }
  else if (!db.isTransaction) {
    await db.transaction().execute((trx) => clearCachedCountsOf(trx, cited));
  }
  else {
    const books = (await sql<{ id: string }>`
      select unnest(${ cited }::text[]) as id
      union select book_id from alternate_ids where alternate_id = any(${ cited }::text[])`
      .execute(db)).rows.map((r) => r.id);

    // as fillCachedCounts (model/book_cited_counts_cache.ts) locks it, so a filling waits for
    // this and counts what it left; first, so two changes clearing the same books wait for one
    // another here rather than deadlocking on the rows below
    await sql`lock table book_cited_counts_cache in share row exclusive mode`.execute(db);
    await db.deleteFrom('page_cited_counts_cache').where('book_id', 'in', books).execute();
    await db.deleteFrom('page_citations_cache').where('book_id', 'in', books).execute();
    const filled = await db.selectFrom('book_cited_counts_cache').select('book_id').limit(1)
      .executeTakeFirst();

    if (filled !== undefined) {
      await db.deleteFrom('book_cited_counts_cache').where('book_id', 'in', books).execute();
      // BookSql.citedCountsSql, for these books only
      await sql`insert into book_cited_counts_cache (book_id, n)
        select coalesce(alternate_ids.book_id, citations.reference_book_id), count(*)::int
        from citations
        left join alternate_ids on alternate_ids.alternate_id = citations.reference_book_id
        where citations.reference_book_id in (
            select unnest(${ books }::text[])
            union select alternate_id from alternate_ids where book_id = any(${ books }::text[]))
          and coalesce(alternate_ids.book_id, citations.reference_book_id) = any(${ books }::text[])
        group by 1`.execute(db);
    }
  }
};

export const PageCitedCountsCacheQueries = { findCachedCounts, findCitedIds };
export const PageCitedCountsCacheActions = { saveCachedCounts, clearCachedCounts, clearCachedCountsOf };
