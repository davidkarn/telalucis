// How a book's pages are cited: book_pages_to_citations rows (see
// migrations/0007_create_book_pages_to_citations.ts).
import type { Insertable, Kysely } from 'kysely';
import type { BookPagesToCitationsTable, Database } from '../api/database.ts';
import type { CitationPart } from '../core/summa_thml.ts';
import { BookLayoutActions } from './book_layouts.ts';
import { CitationsBookPagesActions } from './citations_book_pages.ts';
import { PageCitedCountsCacheActions } from './page_cited_counts_cache.ts';

const MAX_PARTS = 8;

// Rows per insert, well under Postgres's 65535 parameters
const CHUNK = 500;

// A book's pages with their labels (printed page numbers), in order
export const findPageLabels = (db: Kysely<Database>, bookId: string) => (
  db.selectFrom('pages')
    .select(['pages.page_number', 'pages.printed_page_number'])
    .where('pages.book_id', '=', bookId)
    .orderBy('pages.page_number')
    .execute()
);

const toRow = (
  bookId: string, pageNumber: number, parts: CitationPart[], edition: string | null = null,
): Insertable<BookPagesToCitationsTable> => {
  if (!parts.length || parts.length > MAX_PARTS) {
    throw new Error(`page ${ pageNumber }: a citation has 1 to ${ MAX_PARTS } parts, not ${ parts.length }`);
  }
  else {
    const row: Record<string, string | number | null> = { book_id: bookId, page_number: pageNumber, edition };
    for (let n = 1; n <= MAX_PARTS; n++) {
      row[`citation_part_${ n }_type`]  = parts[n - 1]?.type ?? null;
      row[`citation_part_${ n }_value`] = parts[n - 1]?.value ?? null;
    }
    return row as unknown as Insertable<BookPagesToCitationsTable>;
  }
};

// Replace a book's page citations with these (each of an edition's
// numbering, when the book is cited by more than one's: see
// migrations/0047_page_citation_editions.ts), in one transaction, clearing the book's cached
// counts of its pages' citations (counted by these) and working out its layout (its volumes and
// contents, made from these) again. Returns how many were saved.
export const replacePageCitations = (
  db: Kysely<Database>, bookId: string,
  pages: { pageNumber: number, parts: CitationPart[], edition?: string | null }[],
) => db.transaction().execute(async(trx) => {
  const rows = pages.map((p) => toRow(bookId, p.pageNumber, p.parts, p.edition ?? null));

  await trx.deleteFrom('book_pages_to_citations').where('book_id', '=', bookId).execute();
  for (let i = 0; i < rows.length; i += CHUNK) {
    await trx.insertInto('book_pages_to_citations').values(rows.slice(i, i + CHUNK)).execute();
  }
  await CitationsBookPagesActions.refreshCitedBook(trx, bookId);
  await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [bookId]);
  await BookLayoutActions.refreshLayout(trx, bookId);

  return rows.length;
});

// Each part's columns, named once (not again for each of a large book's rows)
const PART_COLUMNS = Array.from({ length: MAX_PARTS }, (_, i) => ({
  type:  `citation_part_${ i + 1 }_type`,
  value: `citation_part_${ i + 1 }_value`,
}));

// The columns findCitedPages reads: not the row's id and book, which a large book (the
// Salmanticenses' 69,000 rows) would send again in each row, doubling what's sent and parsed
const CITED_PAGE_COLUMNS = [
  'page_number', 'edition', ...PART_COLUMNS.flatMap((c) => [c.type, c.value]),
] as (keyof BookPagesToCitationsTable)[];

// A book's pages' citation parts, one entry per book_pages_to_citations row, in page order (see
// core/contents.ts and core/volumes.ts); empty when the book has no rows
export const findCitedPages = async(
  db: Kysely<Database>, bookId: string
): Promise<{ pageId: number, parts: CitationPart[], edition: string | null }[]> => {
  const rows = await db.selectFrom('book_pages_to_citations')
    .select(CITED_PAGE_COLUMNS)
    .where('book_id', '=', bookId)
    .orderBy('page_number')
    .orderBy('id')
    .execute();

  return rows.map((row) => {
    const r                     = row as unknown as Record<string, string | number | null>;
    const parts: CitationPart[] = [];
    for (const column of PART_COLUMNS) {
      const type  = r[column.type];
      const value = r[column.value];
      if (typeof type === 'string' && typeof value === 'number') {
        parts.push({ type, value });
      }
    }
    return { pageId: r['page_number'] as number, parts, edition: r['edition'] as string | null };
  });
};

export const BookPagesToCitationsActions = { replacePageCitations };
