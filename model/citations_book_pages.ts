// The pages citations cite (citations_book_pages, migrations/0067_create_citations_book_pages.ts):
// a row for each page of the cited book a citation's group cites, worked out once, when the
// citation, its groups, its link or the cited book's pages change, rather than each time a page's
// citations are asked for. Every action changing those calls one of the refreshes below, in its
// transaction (see model/page_cited_counts_cache.ts for the caches cleared beside them);
// build-citations-book-pages rebuilds it all.
//
// A citation cites a page of a book (the book it points at, or one whose alternate id it points
// at) when one of its groups (citation_groups) has every part of one of the page's
// book_pages_to_citations rows, its first part first (parts: how many the row has), or has a
// "page" part equal to the page's printed number when that's a number (parts: 0). Which
// citations are shown (not those in withheld books, nor a book's own) is left to the readers.
import { sql, type Kysely, type RawBuilder } from 'kysely';
import type { Database } from '../api/database.ts';
import { CITATION_RANGE } from './citations.js';
import { PageCitedCountsCacheActions } from './page_cited_counts_cache.ts';

const groupPartPairs = sql.join(CITATION_RANGE.map((n) => (
  sql`(${ sql.ref(`grp.part${ n }_type`) }, ${ sql.ref(`grp.part${ n }_value`) })`
)));

const groupPartRows = sql`(values ${ sql.join(CITATION_RANGE.map((n) => (
  sql`(${ sql.ref(`grp.part${ n }_type`) }, ${ sql.ref(`grp.part${ n }_value`) })`
))) })`;

// SQL: every part of the book_pages_to_citations row `bpc` is one of the group `grp`'s
const rowPartsInGroup = sql.join(CITATION_RANGE.map((n) => {
  const type  = sql.ref(`bpc.citation_part_${ n }_type`);
  const value = sql.ref(`bpc.citation_part_${ n }_value`);
  return sql`(${ type } is null or (${ type }, ${ value }) in (${ groupPartPairs }))`;
}), sql` and `);

// SQL: how many parts the row `bpc` has
const rowPartCount = sql.join(CITATION_RANGE.map((n) => (
  sql`(${ sql.ref(`bpc.citation_part_${ n }_type`) } is not null)::int`
)), sql` + `);

// SQL: the rows of the citations `citations` (a condition on the table c) cite, of the cited
// book `book` only when given: (citation_id, source_book_id, book_id, page_number, group_id,
// parts), each once, with the most parts it's found by
const citedPagesSql = (citations: RawBuilder<boolean>, book?: string): RawBuilder<unknown> => sql`
  with cited as (
    select c.id, c.source_book_id, c.reference_book_id as book_id
    from citations c
    where c.reference_book_id is not null and ${ citations }
    union
    select c.id, c.source_book_id, a.book_id
    from citations c
    join alternate_ids a on a.alternate_id = c.reference_book_id
    where ${ citations }
  ),
  cited_books as (
    select * from cited ${ book === undefined ? sql`` : sql`where cited.book_id = ${ book }` }
  )
  select citation_id, source_book_id, book_id, page_number, group_id, max(parts) as parts
  from (
    select cited.id as citation_id, cited.source_book_id, bpc.book_id, bpc.page_number,
      grp.id as group_id, ${ rowPartCount } as parts
    from cited_books cited
    join citation_groups grp on grp.citation_id = cited.id
    join book_pages_to_citations bpc
      on bpc.book_id = cited.book_id
      and bpc.citation_part_1_type = grp.part1_type
      and bpc.citation_part_1_value = grp.part1_value
    where ${ rowPartsInGroup }
    union all
    select cited.id, cited.source_book_id, p.book_id, p.page_number, grp.id, 0
    from cited_books cited
    join citation_groups grp on grp.citation_id = cited.id
    cross join lateral ${ groupPartRows } part(type, value)
    join pages p
      on p.book_id = cited.book_id
      and p.printed_page_number = part.value::text
    where part.type = 'page' and p.printed_page_number ~ '^[0-9]+$'
  ) found
  group by citation_id, source_book_id, book_id, page_number, group_id`;

const insertCitedPages = (db: Kysely<Database>, citations: RawBuilder<boolean>, book?: string) => (
  sql`insert into citations_book_pages
    (citation_id, source_book_id, book_id, page_number, group_id, parts)
    ${ citedPagesSql(citations, book) }`.execute(db)
);

// Work out again the pages these citations cite: after they're saved, linked or relinked, or
// their groups replaced
const refreshCitations = async(db: Kysely<Database>, citationIds: string[]): Promise<void> => {
  if (citationIds.length > 0) {
    const ids = sql<boolean>`c.id = any(${ citationIds }::bigint[])`;

    await sql`delete from citations_book_pages
      where citation_id = any(${ citationIds }::bigint[])`.execute(db);
    await insertCitedPages(db, ids);
  }
};

// Work out again the pages a book's own citations (in its footnotes) cite: after they're saved
const refreshCitationsInBook = async(db: Kysely<Database>, bookId: string): Promise<void> => {
  await sql`delete from citations_book_pages where source_book_id = ${ bookId }`.execute(db);
  await insertCitedPages(db, sql<boolean>`c.source_book_id = ${ bookId }`);
};

// Work out again which citations cite each of a book's pages: after its pages, its
// book_pages_to_citations rows or its alternate ids change
const refreshCitedBook = async(db: Kysely<Database>, bookId: string): Promise<void> => {
  await sql`delete from citations_book_pages where book_id = ${ bookId }`.execute(db);
  await insertCitedPages(db, sql<boolean>`c.reference_book_id in (
    select ${ bookId }::text
    union select alternate_id from alternate_ids where book_id = ${ bookId })`, bookId);
};

// The books' cited pages worked out again (every book's when none are given), a cited book at a
// time, each in its own transaction with its pages' cached citations cleared; how many rows each
// got
const rebuild = async(
  db: Kysely<Database>, bookIds: string[] = [],
  onBook: (bookId: string, rows: number) => void = () => undefined,
): Promise<void> => {
  const books = bookIds.length > 0
    ? bookIds
    : (await db.selectFrom('books').select('id').orderBy('id').execute()).map((b) => b.id);

  for (const id of books) {
    await db.transaction().execute(async(trx) => {
      await refreshCitedBook(trx, id);
      await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [id]);
    });
    const n = await db.selectFrom('citations_book_pages')
      .select((eb) => eb.fn.countAll<string>().as('n'))
      .where('book_id', '=', id)
      .executeTakeFirstOrThrow();
    onBook(id, Number(n.n));
  }
};

export const CitationsBookPagesSql = { citedPagesSql };
export const CitationsBookPagesActions = {
  refreshCitations, refreshCitationsInBook, refreshCitedBook, rebuild,
};
