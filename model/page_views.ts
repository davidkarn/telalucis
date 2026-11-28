// The pages of books readers open (page_views), each with an anonymous id of
// its visitor, and each day's salt for those ids (analytics_salts), deleted
// after its day (see core/page_views.ts and
// migrations/0039_create_page_views.ts).
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';

// The day's salt (`day`: "2026-11-28"): the one kept, else `fresh`, kept now.
// The salts of other days are deleted, so ids from before can't be made again.
const findOrCreateSalt = async(db: Kysely<Database>, day: string, fresh: string): Promise<string> => {
  await db.insertInto('analytics_salts')
    .values({ day, salt: fresh })
    .onConflict((oc) => oc.column('day').doNothing())
    .execute();
  await db.deleteFrom('analytics_salts').where('day', '!=', day).execute();

  return (await db.selectFrom('analytics_salts')
    .select('salt')
    .where('day', '=', day)
    .executeTakeFirstOrThrow()).salt;
};

export type PageView = { bookId: string, pageNumber: number, visitorId: string, signedIn: boolean };

// Keeps a view of a book's page; nothing for a book there's none of. Whether
// it was kept.
const savePageView = async(db: Kysely<Database>, view: PageView): Promise<boolean> => {
  const result = await sql`
    insert into page_views (book_id, page_number, visitor_id, signed_in)
    select b.id, ${ view.pageNumber }, ${ view.visitorId }, ${ view.signedIn }
    from books b where b.id = ${ view.bookId }
  `.execute(db);

  return Number(result.numAffectedRows ?? 0) > 0;
};

export const PageViewActions = { findOrCreateSalt, savePageView };

export type DayViews = { day: string, views: number, visitors: number };
export type BookViews = {
  book_id: string, title: string, author: string, views: number, visitors: number,
};
export type BookPageViews = {
  book_id: string, title: string, page_number: number, printed_page_number: string | null,
  views: number, visitors: number,
};

// SQL: the view `v` is since `since`
const isSince = (since: Date) => sql`v.viewed_at >= ${ since }`;

// Each day's views and visitors since `since`, the latest first (a visitor
// is counted once in a day's)
const findDailyViews = (db: Kysely<Database>, since: Date): Promise<DayViews[]> => (
  sql<DayViews>`
    select to_char(v.viewed_at at time zone 'UTC', 'YYYY-MM-DD') as day,
      count(*)::int as views, count(distinct v.visitor_id)::int as visitors
    from page_views v
    where ${ isSince(since) }
    group by 1 order by 1 desc
  `.execute(db).then((r) => r.rows)
);

// The books most viewed since `since`, with their views and visitors (a
// visitor counted once a day: ids change each day)
const findTopBooks = (db: Kysely<Database>, since: Date, limit: number): Promise<BookViews[]> => (
  sql<BookViews>`
    select v.book_id, b.title, b.author, count(*)::int as views,
      count(distinct (v.visitor_id, (v.viewed_at at time zone 'UTC')::date))::int as visitors
    from page_views v
    join books b on b.id = v.book_id
    where ${ isSince(since) }
    group by v.book_id, b.title, b.author
    order by views desc, v.book_id
    limit ${ limit }
  `.execute(db).then((r) => r.rows)
);

// The pages most viewed since `since`
const findTopPages = (db: Kysely<Database>, since: Date, limit: number): Promise<BookPageViews[]> => (
  sql<BookPageViews>`
    select v.book_id, b.title, v.page_number, pg.printed_page_number, count(*)::int as views,
      count(distinct (v.visitor_id, (v.viewed_at at time zone 'UTC')::date))::int as visitors
    from page_views v
    join books b on b.id = v.book_id
    left join pages pg on pg.book_id = v.book_id and pg.page_number = v.page_number
    where ${ isSince(since) }
    group by v.book_id, b.title, v.page_number, pg.printed_page_number
    order by views desc, v.book_id, v.page_number
    limit ${ limit }
  `.execute(db).then((r) => r.rows)
);

export const PageViewQueries = { findDailyViews, findTopBooks, findTopPages };
