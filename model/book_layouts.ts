// Each book's layout, its volumes and table of contents (book_layouts; see
// core/book_layout.ts), stored. Every action changing a book's pages, its
// book_pages_to_citations rows or its part names calls refreshLayout in its
// transaction; a book without one (never opened since the table was made, or
// changed outside those actions) gets it worked out when it's read
// (findOrSaveLayout). build-book-layouts works out every book's again.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { bookLayoutOf, type BookLayout } from '../core/book_layout.ts';
import { findCitedPages } from './book_pages_to_citations.ts';
import { BookPartNameQueries } from './book_part_names.ts';

// A book's stored layout; undefined when it has none
const findLayout = async(db: Kysely<Database>, bookId: string): Promise<BookLayout | undefined> => {
  const row = await db.selectFrom('book_layouts')
    .select(['book_layouts.volumes', 'book_layouts.contents'])
    .where('book_layouts.book_id', '=', bookId)
    .executeTakeFirst();

  return row === undefined ? undefined : { volumes: row.volumes, contents: row.contents };
};

// A book's layout worked out from its rows
const layoutFromRows = async(db: Kysely<Database>, bookId: string): Promise<BookLayout> => {
  const pages = await db.selectFrom('pages')
    .select(['pages.page_number', 'pages.printed_page_number'])
    .where('pages.book_id', '=', bookId)
    .orderBy('pages.page_number')
    .execute();

  return bookLayoutOf(
    pages.map((p) => ({ pageNumber: p.page_number, printedPageNumber: p.printed_page_number })),
    await findCitedPages(db, bookId),
    await BookPartNameQueries.findPartNames(db, bookId),
  );
};

// An insert of a book's layout, of nothing when the book isn't there (the
// layout references it: deleted while its layout was worked out, say)
const insertLayout = (db: Kysely<Database>, bookId: string, layout: BookLayout) => (
  db.insertInto('book_layouts')
    .columns(['book_id', 'volumes', 'contents'])
    .expression(db.selectFrom('books')
      .select([
        'books.id',
        sql<string>`${ JSON.stringify(layout.volumes) }::json`.as('volumes'),
        sql<string>`${ JSON.stringify(layout.contents) }::json`.as('contents'),
      ])
      .where('books.id', '=', bookId))
);

// A book's layout: its stored one, else worked out and stored. Stored only if
// none has been since (an action's refreshLayout, committed while this was
// worked out from the rows before it, is kept).
const findOrSaveLayout = async(db: Kysely<Database>, bookId: string): Promise<BookLayout> => {
  const stored = await findLayout(db, bookId);

  if (stored !== undefined) {
    return stored;
  }
  else {
    const layout = await layoutFromRows(db, bookId);
    await insertLayout(db, bookId, layout)
      .onConflict((oc) => oc.column('book_id').doNothing())
      .execute();
    return layout;
  }
};

// Work out a book's layout again and store it: after its pages, its
// book_pages_to_citations rows or its part names change. Nothing when the book
// isn't there.
const refreshLayout = async(db: Kysely<Database>, bookId: string): Promise<void> => {
  await insertLayout(db, bookId, await layoutFromRows(db, bookId))
    .onConflict((oc) => oc.column('book_id').doUpdateSet((eb) => ({
      volumes:    eb.ref('excluded.volumes'),
      contents:   eb.ref('excluded.contents'),
      created_at: eb.fn('now'),
    })))
    .execute();
};

// The books' layouts worked out again (every book's when none are given), each
// in its own transaction; how many volumes each has
const rebuild = async(
  db: Kysely<Database>, bookIds: string[] = [],
  onBook: (bookId: string, volumes: number) => void = () => undefined,
): Promise<void> => {
  const books = bookIds.length > 0
    ? bookIds
    : (await db.selectFrom('books').select('id').orderBy('id').execute()).map((b) => b.id);

  for (const id of books) {
    await db.transaction().execute((trx) => refreshLayout(trx, id));
    onBook(id, (await findLayout(db, id))?.volumes.length ?? 0);
  }
};

export const BookLayoutQueries = { findLayout, findOrSaveLayout };
export const BookLayoutActions = { refreshLayout, rebuild };
