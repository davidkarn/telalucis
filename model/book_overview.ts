// What a book's own page shows about it besides its text (GET
// /books/{bookId}/overview): its authors and categories, the books that cite
// it most and those it cites most, and the most-cited books in its subjects.
// Books likely under copyright (see shownInSearches in core) are left out of
// the lists.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { AlternateIdsSql } from './alternate_ids.ts';
import { BookCitedCountsCacheActions, BookCitedCountsCacheSql } from './book_cited_counts_cache.ts';
import { CopyrightStatusCheckSql } from './copyright_status_checks.ts';

// The groups of categories a book's likeness to others is judged by: what it's
// about, not its language, era or audience
export const LIKENESS_GROUPS = ['Subject', 'School of thought'];

export type OverviewBook = { id: string, title: string, author: string, count: number };

export type BookCategory = { id: string, group: string, name: string };

export type BookAuthor = { id: string, name: string };

type BookRow = { id: string, title: string, author: string, n: number };

const bookOf = (r: BookRow): OverviewBook => ({ id: r.id, title: r.title, author: r.author, count: Number(r.n) });

// A book's authors, as the authors table has them, in the order it lists them
const findAuthors = async(db: Kysely<Database>, bookId: string): Promise<BookAuthor[]> => (
  (await db.selectFrom('book_authors')
    .innerJoin('authors', 'authors.id', 'book_authors.author_id')
    .select(['authors.id', 'authors.name'])
    .where('book_authors.book_id', '=', bookId)
    .orderBy('authors.name')
    .execute())
    .map((a) => ({ id: String(a.id), name: a.name }))
);

// A book's categories with their groups, by group and name
const findCategories = async(db: Kysely<Database>, bookId: string): Promise<BookCategory[]> => (
  (await sql<BookCategory>`
    select c.id::text, g.name as "group", c.name
    from book_categories bc
    join categories c on c.id = bc.category_id
    join category_groups g on g.id = c.group_id
    where bc.book_id = ${ bookId }
    order by g.name, c.name
  `.execute(db)).rows
);

// The books whose citations cite the book most (by its id or its alternate
// ids), the most first
const findCitingBooks = async(db: Kysely<Database>, bookId: string, length: number): Promise<OverviewBook[]> => (
  (await sql<BookRow>`
    select b.id, b.title, b.author, cited.n
    from (
      select citations.source_book_id as book_id, count(*)::int as n
      from citations
      where citations.reference_book_id in ${ AlternateIdsSql.idsCitedAs(bookId) }
        and citations.source_book_id <> ${ bookId }
      group by 1
    ) cited
    join books b on b.id = cited.book_id
    where ${ CopyrightStatusCheckSql.isShownInSearches('b.id') }
    order by cited.n desc, b.title
    limit ${ length }
  `.execute(db)).rows.map(bookOf)
);

// The books the book's citations cite most (each by its id or an alternate
// id), the most first
const findCitedBooks = async(db: Kysely<Database>, bookId: string, length: number): Promise<OverviewBook[]> => (
  (await sql<BookRow>`
    select b.id, b.title, b.author, cited.n
    from (
      select coalesce(alternate_ids.book_id, citations.reference_book_id) as book_id, count(*)::int as n
      from citations
      left join alternate_ids on alternate_ids.alternate_id = citations.reference_book_id
      where citations.source_book_id = ${ bookId } and citations.reference_book_id is not null
      group by 1
    ) cited
    join books b on b.id = cited.book_id
    where b.id <> ${ bookId } and ${ CopyrightStatusCheckSql.isShownInSearches('b.id') }
    order by cited.n desc, b.title
    limit ${ length }
  `.execute(db)).rows.map(bookOf)
);

// The most-cited books sharing the book's subjects and schools of thought
// (LIKENESS_GROUPS): ranked by how many they share, each worth the log of
// their citations (a book sharing two, cited 6 times, under one sharing
// one, cited 900)
const findRelatedBooks = async(db: Kysely<Database>, bookId: string, length: number): Promise<OverviewBook[]> => {
  await BookCitedCountsCacheActions.fillCachedCounts(db);
  return (await sql<BookRow & { shared: number }>`
    with mine as (
      select bc.category_id
      from book_categories bc
      join categories c on c.id = bc.category_id
      join category_groups g on g.id = c.group_id
      where bc.book_id = ${ bookId } and g.name in (${ sql.join(LIKENESS_GROUPS) })
    )
    select b.id, b.title, b.author, cited.n, count(*)::int as shared
    from books b
    join book_categories bc on bc.book_id = b.id and bc.category_id in (select category_id from mine)
    join ${ BookCitedCountsCacheSql.cachedCountsSql() } cited on cited.book_id = b.id
    where b.id <> ${ bookId }
      and b.id not in (select alternate_id from alternate_ids where book_id = ${ bookId })
      and ${ CopyrightStatusCheckSql.isShownInSearches('b.id') }
    group by b.id, b.title, b.author, cited.n
    order by count(*) * ln(cited.n + 1) desc, cited.n desc, b.title
    limit ${ length }
  `.execute(db)).rows.map(bookOf);
};

export const BookOverviewQueries = {
  findAuthors, findCategories, findCitingBooks, findCitedBooks, findRelatedBooks,
};
