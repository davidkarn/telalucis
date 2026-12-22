// The journal articles saved before a page where one ends and the next starts
// was put in both (see withSharedPages in core/journal_articles.ts): each
// issue's articles, in page order, and their first pages' blocks, to find the
// moves (sharedPageMove); and the move of an article's end from the next one's
// first page onto a page of its own.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { SavedArticle, SavedBlock, SharedPageMove } from '../core/journal_articles.ts';
import { BookLayoutActions } from './book_layouts.ts';

export type IssueArticles = { issueId: string, articles: SavedArticle[] };

// Each issue's articles (of the journal `journalId`, or every journal's), in
// the order of their first pages
const findIssueArticles = async(db: Kysely<Database>, journalId?: string): Promise<IssueArticles[]> => {
  const rows   = (await sql<SavedArticle & { issueId: string }>`
    select b.journal_issue_id::text as "issueId", b.id as "bookId", b.title,
      min(p.page_number)::int as "firstPage", max(p.page_number)::int as "lastPage"
    from books b
    join pages p on p.book_id = b.id
    join journal_issues i on i.id = b.journal_issue_id
    where ${ journalId === undefined ? sql`true` : sql`i.journal_id = ${ journalId }` }
    group by b.journal_issue_id, b.id, b.title
    order by b.journal_issue_id, min(p.page_number), b.id
  `.execute(db)).rows;
  const issues = [...new Set(rows.map((r) => r.issueId))];

  return issues.map((issueId) => ({
    issueId,
    articles: rows.filter((r) => r.issueId === issueId)
      .map((r) => ({ bookId: r.bookId, title: r.title, firstPage: r.firstPage, lastPage: r.lastPage })),
  }));
};

// A page's printed number and blocks, in order; undefined for no such page
const findPage = async(
  db: Kysely<Database>, bookId: string, pageNumber: number,
): Promise<{ printedPageNumber: string, blocks: SavedBlock[] } | undefined> => {
  const [page, blocks] = await Promise.all([
    db.selectFrom('pages').select('printed_page_number')
      .where('book_id', '=', bookId).where('page_number', '=', pageNumber)
      .executeTakeFirst(),
    db.selectFrom('page_blocks').select(['id', 'label', 'html'])
      .where('book_id', '=', bookId).where('page_number', '=', pageNumber)
      .orderBy('position')
      .execute(),
  ]);

  return page === undefined ? undefined : { printedPageNumber: page.printed_page_number, blocks };
};

// Number the blocks `ids` (in that order) of a page from 0: by way of negative positions, as no
// two blocks of a page may share one
const renumber = async(db: Kysely<Database>, ids: string[]) => {
  for (const [k, id] of ids.entries()) {
    await db.updateTable('page_blocks').set({ position: -1 - k }).where('id', '=', id).execute();
  }
  for (const [k, id] of ids.entries()) {
    await db.updateTable('page_blocks').set({ position: k }).where('id', '=', id).execute();
  }
};

// Move an article's end onto a page of its own (see SharedPageMove), in one
// transaction: the page added to its book, the blocks moved there with the
// citations in them and the page's running heads and footers copied, in their
// order; the blocks left numbered again; and both books' layouts worked out
// again
const moveArticleEnd = (db: Kysely<Database>, move: SharedPageMove): Promise<void> => (
  db.transaction().execute(async(trx) => {
    const page  = { book_id: move.toBookId, page_number: move.pageNumber };
    const shown = await trx.selectFrom('page_blocks').selectAll()
      .where('id', 'in', [...move.moved, ...move.copied])
      .orderBy('position')
      .execute();

    await trx.insertInto('pages').values({ ...page, printed_page_number: move.printedPageNumber }).execute();

    for (const [k, block] of shown.entries()) {
      if (move.moved.includes(block.id)) {
        await trx.updateTable('page_blocks').set({ ...page, position: k }).where('id', '=', block.id).execute();
      }
      else {
        await trx.insertInto('page_blocks').values({
          ...page,
          position: k,
          label:    block.label,
          html:     block.html,
          bbox_x0:  block.bbox_x0,
          bbox_y0:  block.bbox_y0,
          bbox_x1:  block.bbox_x1,
          bbox_y1:  block.bbox_y1,
        }).execute();
      }
    }

    // (once the blocks moved are off the page)
    await renumber(trx, move.kept);

    if (move.moved.length > 0) {
      await trx.updateTable('citations').set({ source_book_id: move.toBookId })
        .where('page_block_id', 'in', move.moved)
        .execute();
    }
    await BookLayoutActions.refreshLayout(trx, move.fromBookId);
    await BookLayoutActions.refreshLayout(trx, move.toBookId);
  })
);

export const SharedArticlePageQueries = { findIssueArticles, findPage };
export const SharedArticlePageActions = { moveArticleEnd };
