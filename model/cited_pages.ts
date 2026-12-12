// The books and pages that citations point at, for linking a footnote's
// citation to the page it cites: the citation's book (its reference_book_id,
// or the book that id is an alternate id of), and the page of it that the
// citation's first place on one is found on (in citations_book_pages, as
// citationsOfPage finds a page's citations the other way): the one found by
// the most parts (a page's own row over one of a whole question or chapter),
// else by a "page" part equal to its printed number. Withheld books (likely
// under copyright), whose pages can't be shown, aren't linked.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { CopyrightStatusCheckSql } from './copyright_status_checks.ts';

export type CitedPage = { citationId: string, bookId: string, pageId: number | null };

// The books and pages these citations point at; those pointing at no book in
// the collection, at their own book or at a withheld one are left out
export const findCitedPages = async(
  db: Kysely<Database>, citationIds: string[],
): Promise<CitedPage[]> => {
  if (citationIds.length === 0) {
    return [];
  }
  else {
    const { rows } = await sql<{ citation_id: string, book_id: string, page_id: number | null }>`
      select distinct on (c.id) c.id as citation_id, b.id as book_id, found.page_number as page_id
      from citations c
      join books b on b.id = coalesce(
        (select a.book_id from alternate_ids a where a.alternate_id = c.reference_book_id limit 1),
        c.reference_book_id)
      -- its first group's page, the one found by the most parts, the first of those
      left join citations_book_pages found on found.citation_id = c.id and found.book_id = b.id
      where c.id = any(${ citationIds }::bigint[])
        and b.id <> c.source_book_id
        and b.id not in ${ CopyrightStatusCheckSql.withheldBookIds() }
      order by c.id, found.group_id, found.parts desc, found.page_number
    `.execute(db);

    return rows.map((r) => ({ citationId: r.citation_id, bookId: r.book_id, pageId: r.page_id }));
  }
};

export const CitedPageQueries = { findCitedPages };
