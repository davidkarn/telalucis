// Database reads for the citations of a book's pages: those in other books
// that cite a page, how many cite each of a book's pages, and the citing
// books' titles and authors.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { AlternateIdsSql } from './alternate_ids.ts';
import { CopyrightStatusCheckSql } from './copyright_status_checks.ts';

// Citations in other books of a book's page (pointing at the book or one of its alternate ids, see
// model/alternate_ids.ts): those a group of which cites it by its printed number or by the parts
// of one of its book_pages_to_citations rows, as worked out in citations_book_pages (see
// model/citations_book_pages.ts). Callers choose the columns.
const citationsOfPage = (db: Kysely<Database>, bookId: string, pageNumber: number) => (
  db.selectFrom('citations')
    .where('citations.id', 'in', (eb) => eb.selectFrom('citations_book_pages')
      .select('citations_book_pages.citation_id')
      .where('citations_book_pages.book_id', '=', bookId)
      .where('citations_book_pages.page_number', '=', pageNumber))
    // not those in withheld books (likely under copyright), whose pages can't be shown
    .where(CopyrightStatusCheckSql.isShownInSearches('citations.source_book_id'))
    .orderBy('citations.source_book_id')
    .orderBy('citations.source_footnote_page')
    .orderBy('citations.id')
);

// How many citations in other books cite each of a book's pages (as citationsOfPage finds them,
// the foreignCitations of GET /books/{bookId}/pages/{pageId}), not its own nor those in withheld
// books (likely under copyright), read from citations_book_pages's page index alone. Pages no
// citation cites are left out. GET .../pageOrder caches it (page_cited_counts_cache).
const citedCountsByPage = async(
  db: Kysely<Database>, bookId: string
): Promise<Map<number, number>> => {
  const rows = await sql<{ page_number: number, n: string }>`
    select cited.page_number, count(distinct cited.citation_id) as n
    from citations_book_pages cited
    where cited.book_id = ${ bookId }
      and cited.source_book_id not in ${ AlternateIdsSql.idsCitedAs(bookId) }
      and cited.source_book_id not in ${ CopyrightStatusCheckSql.withheldBookIds() }
    group by cited.page_number`.execute(db);

  return new Map(rows.rows.map((r) => [r.page_number, Number(r.n)]));
};

const findBooks = async(db: Kysely<Database>, bookIds: string[]) => {
  if (bookIds.length === 0) {
    return new Map<string, { id: string, title: string, author: string }>();
  }
  else {
    const rows = await db.selectFrom('books')
      .select(['books.id', 'books.title', 'books.author'])
      .where('books.id', 'in', bookIds)
      .execute();

    return new Map(rows.map((r) => [r.id, r]));
  }
};

export const PageCitationQueries = { citationsOfPage, citedCountsByPage, findBooks };
