// Saving a whole book: its books row, pages and page blocks.
import { sql, type Kysely, type RawBuilder } from 'kysely';
import type { Database } from '../api/database.ts';
import type { Page } from '../types.ts';
import { placesOf } from '../core/citation_groups.ts';
import { languageOfBlocks } from '../core/text_language.ts';
import { groupRow } from './citation_groups.ts';
import { AlternateIdsSql } from './alternate_ids.ts';
import { AuthorActions } from './authors.ts';
import { BookLayoutActions } from './book_layouts.ts';
import { CitationsBookPagesActions } from './citations_book_pages.ts';
import { PageCitedCountsCacheActions, PageCitedCountsCacheQueries } from './page_cited_counts_cache.ts';
import { likePattern, type DbExprBuilder, type DbSelectQuery } from './model_utils.ts';

const CHUNK = 500;

const chunks = <T>(rows: T[]): T[][] => (
  Array.from({
    length: Math.ceil(rows.length / CHUNK) },
             (_, i) => rows.slice(i * CHUNK, (i + 1) * CHUNK)
  )
);

// The books of one author (authors.id)
// The books of an author, one of them or the only one (book_authors)
const byAuthor = <O>(authorId: string | undefined) => (query: DbSelectQuery<'books', O>) => (
  authorId === undefined ? query : query.where(({ exists, selectFrom }) => exists(
    selectFrom('book_authors').select('book_authors.book_id')
      .whereRef('book_authors.book_id', '=', 'books.id')
      .where('book_authors.author_id', '=', authorId)
  ))
);

// The articles of a journal issue (see model/journals.ts)
const inJournalIssue = <O>(journalIssueId: string | undefined) => (query: DbSelectQuery<'books', O>) => (
  journalIssueId === undefined ? query : query.where('books.journal_issue_id', '=', journalIssueId)
);

// A journal issue's articles in the order they're printed: by the page they
// start on, the end of their ids ("..._p45"); other books after them
const sortedByJournalPage = <O>() => (query: DbSelectQuery<'books', O>) => (
  query.orderBy(sql`nullif(substring(books.id from '_p([0-9]+)$'), '')::int nulls last`)
);

const sortedForDisplay = <O>() => (query: DbSelectQuery<'books', O>) => (
  query.orderBy('books.title').orderBy('books.id')
);

// Books in every one of the categories (book_categories), none given: all
const inCategories = <O>(categoryIds: string[] | undefined) => (query: DbSelectQuery<'books', O>) => (
  (categoryIds ?? []).reduce((q, categoryId) => q.where(({ exists, selectFrom }) => exists(
    selectFrom('book_categories').select('book_categories.book_id')
      .whereRef('book_categories.book_id', '=', 'books.id')
      .where('book_categories.category_id', '=', categoryId)
  )), query)
);

// Books in a language ('la', 'en'), as books.language gives it
const inLanguage = <O>(language: string | undefined) => (query: DbSelectQuery<'books', O>) => (
  language === undefined ? query : query.where('books.language', '=', language)
);

const scopedToQuery = <O>(searchQuery: string) => (query: DbSelectQuery<'books', O>) => {
  if (searchQuery) {
    const pattern = likePattern(searchQuery);

    return query.where((eb) => eb.or([
      eb('books.title', 'ilike', pattern),
      eb('books.author', 'ilike', pattern)
    ]));
  }
  else {
    return query;
  }
};


// Citations in other books of the book, pointing at it or one of its alternate ids
const citedByCount = (eb: DbExprBuilder<'books'>, name: string = 'cited_by_count') => (
  eb.selectFrom('citations')
    .select(eb.fn.countAll<string>().as('n'))
    .where('citations.reference_book_id', 'in',
           AlternateIdsSql.idsCitedAsColumn('books.id'))
    .as(name)
);

// The citations in a book's own footnotes; with unmatched, only those not pointing at the book
// they cite (no reference_book_id). Expressions, to select (citationsFromCount) or sort by.
const citationsFrom = (eb: DbExprBuilder<'books'>, unmatched = false) => {
  const all = eb.selectFrom('citations')
    .select(eb.fn.countAll<string>().as('n'))
    .whereRef('citations.source_book_id', '=', 'books.id');

  return unmatched ? all.where('citations.reference_book_id', 'is', null) : all;
};

const citationsFromCount = (eb: DbExprBuilder<'books'>, name: string = 'citations_from_count') => (
  citationsFrom(eb).as(name)
);

const unmatchedFromCount = (eb: DbExprBuilder<'books'>, name: string = 'unmatched_from_count') => (
  citationsFrom(eb, true).as(name)
);

// How a list of books is sorted: by title, or by its citations, the most first
export const BOOK_SORTS = ['title', 'citationsFrom', 'unmatchedFrom'] as const;
export type BookSort = typeof BOOK_SORTS[number];

const sortedBy = <O>(sort: BookSort) => (query: DbSelectQuery<'books', O>) => {
  if (sort === 'citationsFrom') {
    return query.orderBy((eb) => citationsFrom(eb), 'desc').orderBy('books.title').orderBy('books.id');
  }
  else if (sort === 'unmatchedFrom') {
    return query.orderBy((eb) => citationsFrom(eb, true), 'desc').orderBy('books.title').orderBy('books.id');
  }
  else {
    return query.orderBy('books.title').orderBy('books.id');
  }
};

const pageCount = (eb: DbExprBuilder<'books'>, name: string = 'page_count') => (
  eb.selectFrom('pages')
    .select(eb.fn.countAll<string>().as('n'))
    .whereRef('pages.book_id', '=', 'books.id')
    .as(name)
);




// Save a book, replacing any earlier copy, in one transaction. The books row is upserted, so other
// books' citations of it keep their reference_book_id; its pages are deleted and inserted again,
// which also deletes their blocks, the citations in them and their cached insights. The blocks'
// citations are saved with them: a citation_groups row per place each locationsCited group cites
// (a range is a row per place; see core/citation_groups.ts).
// translator: who translated it; left as it was when not given (importers that don't know one).
// journal_issue_id: the journal issue it's in (an article, or an issue saved whole); likewise.
// Its authors (book_authors) are those its author names ("X and Y" two), each added when no
// author goes by that name yet (see model/authors.ts).
// language: its text's; when not given or null, Latin when its text is (see
// core/text_language.ts), else left as it was.
const saveBook = (
  db: Kysely<Database>,
  book: {
    id: string, title: string, author: string, url: string | null, translator?: string | null,
    journal_issue_id?: string | null, language?: string | null,
  },
  pages: Page[],
) => db.transaction().execute(async(trx) => {
  const authorIds = await AuthorActions.findOrCreateAuthors(trx, book.author);
  const language  = book.language ?? languageOfBlocks(pages.flatMap((p) => p.blocks)) ?? book.language;

  await trx.insertInto('books')
    .values({ ...book, language })
    .onConflict((oc) => oc.column('id').doUpdateSet((eb) => ({
      title:     eb.ref('excluded.title'),
      author:    eb.ref('excluded.author'),
      url:       eb.ref('excluded.url'),
      ...(book.translator === undefined ? {} : { translator: eb.ref('excluded.translator') }),
      ...(book.journal_issue_id === undefined ? {} : { journal_issue_id: eb.ref('excluded.journal_issue_id') }),
      ...(language === undefined ? {} : { language: eb.ref('excluded.language') }),
    })))
    .execute();

  await AuthorActions.replaceBookAuthors(trx, book.id, authorIds);

  // the books its citations pointed at, whose pages' cached citations change
  const citedBefore = await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: book.id });
  await trx.deleteFrom('pages').where('book_id', '=', book.id).execute();

  for (const chunk of chunks(pages)) {
    await trx.insertInto('pages')
      .values(chunk.map((p) => ({
        book_id:             book.id,
        page_number:         p.pageNumber,
        printed_page_number: p.printedPageNumber,
      })))
      .execute();
  }

  const blocks = pages.flatMap((p) => p.blocks.map((b, position) => ({
    book_id:     book.id,
    page_number: p.pageNumber,
    position,
    bbox_x0:     b.bbox[0],
    bbox_y0:     b.bbox[1],
    bbox_x1:     b.bbox[2],
    bbox_y1:     b.bbox[3],
    label:       b.label,
    html:        b.html,
  })));

  for (const chunk of chunks(blocks)) {
    await trx.insertInto('page_blocks').values(chunk).execute();
  }

  // the blocks' ids, to attach their citations to
  const blockIds = new Map((await trx.selectFrom('page_blocks')
    .select(['id', 'page_number', 'position'])
    .where('book_id', '=', book.id)
    .execute()).map((b) => [b.page_number + ':' + b.position, b.id]));

  const citations = pages.flatMap((p) => p.blocks.flatMap((b, position) => b.citations.map((c) => ({
    blockId:  blockIds.get(p.pageNumber + ':' + position)!,
    citation: c,
  }))));
  let groups      = 0;

  for (const chunk of chunks(citations)) {
    // RETURNING gives the ids in the order the rows were given
    const ids = await trx.insertInto('citations')
      .values(chunk.map(({ blockId, citation: c }) => ({
        page_block_id:              blockId,
        source_book_id:             c.source.bookId,
        source_footnote_identifier: c.source.footnoteIdentifier,
        source_footnote_page:       c.source.footnotePage,
        reference_book_id:          c.referenceBookId,
        author:                     c.author,
        title:                      c.title,
        location:                   c.location,
        raw:                        c.raw,
      })))
      .returning('id')
      .execute();

    // a row per place each location group cites (see core/citation_groups.ts)
    const groupRows = chunk.flatMap(({ citation: c }, i) => c.locationsCited
      .flatMap((group) => placesOf(group).places)
      .map((place) => groupRow(ids[i]!.id, place)));

    for (const groupChunk of chunks(groupRows)) {
      await trx.insertInto('citation_groups').values(groupChunk).execute();
      groups += groupChunk.length;
    }
  }

  // its pages (and the citations in them) are counted anew, and it's laid out anew
  await CitationsBookPagesActions.refreshCitedBook(trx, book.id);
  await CitationsBookPagesActions.refreshCitationsInBook(trx, book.id);
  await BookLayoutActions.refreshLayout(trx, book.id);
  await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [
    book.id, ...citedBefore,
    ...await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: book.id }),
  ]);

  return { pages: pages.length, blocks: blocks.length, citations: citations.length, groups };
});

// The ids, titles and authors of the books but one: those it may cite
const findOtherBookNames = (db: Kysely<Database>, bookId: string) => (
  db.selectFrom('books')
    .select(['id', 'title', 'author'])
    .where('id', '<>', bookId)
    .execute()
);

// The ids, titles and authors of these books, or of every book when none are
// given
const findBookNames = (db: Kysely<Database>, bookIds?: string[]) => {
  const query = db.selectFrom('books').select(['id', 'title', 'author']);
  return bookIds === undefined ? query.execute() : query.where('id', 'in', bookIds).execute();
};

const findBookIds = async(db: Kysely<Database>): Promise<Set<string>> => (
  new Set((await db.selectFrom('books').select('id').execute()).map((b) => b.id))
);

// The books whose language isn't known
const findIdsWithoutLanguage = async(db: Kysely<Database>): Promise<string[]> => (
  (await db.selectFrom('books').select('id').where('language', 'is', null).orderBy('id').execute())
    .map((b) => b.id)
);

// A book's blocks, their labels and HTML, for telling its language (see
// core/text_language.ts)
const findBlocksText = (db: Kysely<Database>, bookId: string) => (
  db.selectFrom('page_blocks')
    .select(['label', 'html'])
    .where('book_id', '=', bookId)
    .execute()
);

// Delete a book, and with it its pages, blocks and citations, its row in the
// queue of books to import (queued_book_imports.imported_book_id), and the
// links to it of other books' citations (set to null); and the cached citations of its pages and
// those its citations pointed at
const deleteBook = (db: Kysely<Database>, bookId: string) => db.transaction().execute(async(trx) => {
  const cited = await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: bookId });

  await trx.deleteFrom('books').where('id', '=', bookId).execute();
  await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [bookId, ...cited]);
});

// coverPhotoPath: relative to the frontend's root ("covers/<file>")
const setCoverPhotoPath = (db: Kysely<Database>, bookId: string, coverPhotoPath: string) => (
  db.updateTable('books')
    .set({ cover_photo_path: coverPhotoPath })
    .where('id', '=', bookId)
    .execute()
);

const setLanguage = async(db: Kysely<Database>, bookIds: string[], language: string): Promise<void> => {
  if (bookIds.length > 0) {
    await db.updateTable('books').set({ language }).where('id', 'in', bookIds).execute();
  }
};

// SQL: how many citations cite each book, by its id or one of its alternate
// ids (book_id, n): to join a query of books to, for the most cited
const citedCountsSql = (): RawBuilder<{ book_id: string, n: number }> => sql<{ book_id: string, n: number }>`(
  select coalesce(alternate_ids.book_id, citations.reference_book_id) as book_id, count(*)::int as n
  from citations
  left join alternate_ids on alternate_ids.alternate_id = citations.reference_book_id
  where citations.reference_book_id is not null
  group by 1)`;

export const BookScopes = {
  sortedForDisplay, scopedToQuery, sortedBy, byAuthor, inJournalIssue, sortedByJournalPage, inLanguage,
  inCategories,
};
export const BookSql = { citedCountsSql };
export const BookActions = { saveBook, setCoverPhotoPath, setLanguage, deleteBook };
export const BookSelectors = { citedByCount, citationsFromCount, unmatchedFromCount, pageCount };
// A page with its book's title and author; undefined for one not held
const findPageWithBook = async(
  db: Kysely<Database>, bookId: string, pageNumber: number,
): Promise<{ title: string, author: string, printedPageNumber: string } | undefined> => {
  const row = await db.selectFrom('pages')
    .innerJoin('books', 'books.id', 'pages.book_id')
    .select(['books.title', 'books.author', 'pages.printed_page_number'])
    .where('pages.book_id', '=', bookId)
    .where('pages.page_number', '=', pageNumber)
    .executeTakeFirst();
  return row === undefined
    ? undefined
    : { title: row.title, author: row.author, printedPageNumber: row.printed_page_number };
};

export const BookQueries = {
  findOtherBookNames, findBookNames, findBookIds, findIdsWithoutLanguage, findBlocksText, findPageWithBook,
};
