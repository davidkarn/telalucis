// Citations in other books of a book: reading them, and pointing them at the book with new locations.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { MAX_GROUP_PARTS, type PlaceGroup } from '../core/citation_groups.ts';
import type { CitationPart } from '../core/summa_thml.ts';
import { groupRow } from './citation_groups.ts';
import { CitationsBookPagesActions } from './citations_book_pages.ts';
import { PageCitedCountsCacheActions, PageCitedCountsCacheQueries } from './page_cited_counts_cache.ts';

// Rows per insert, well under Postgres's 65535 parameters
const CHUNK = 500;

const chunks = <T>(rows: T[]): T[][] => (
  Array.from({ length: Math.ceil(rows.length / CHUNK) }, (_, i) => rows.slice(i * CHUNK, (i + 1) * CHUNK))
);

// Every citation outside a book, in reading order (by source book, footnote page, then id), so a
// citation comes after the one an "Ibid." in it refers back to
export const findCitationsFromOtherBooks = (db: Kysely<Database>, bookId: string) => (
  db.selectFrom('citations')
    .select([
      'citations.id', 'citations.source_book_id', 'citations.source_footnote_page', 'citations.author',
      'citations.title', 'citations.location', 'citations.raw', 'citations.reference_book_id',
    ])
    .where('citations.source_book_id', '<>', bookId)
    .orderBy('citations.source_book_id')
    .orderBy('citations.source_footnote_page')
    .orderBy('citations.id')
    .execute()
);

// Every citation, in reading order as findCitationsFromOtherBooks
export const findAllCitations = (db: Kysely<Database>) => (
  db.selectFrom('citations')
    .select([
      'citations.id', 'citations.source_book_id', 'citations.source_footnote_page', 'citations.author',
      'citations.title', 'citations.location', 'citations.raw', 'citations.reference_book_id',
      'citations.collection', 'citations.issue',
    ])
    .orderBy('citations.source_book_id')
    .orderBy('citations.source_footnote_page')
    .orderBy('citations.id')
    .execute()
);

// The places (citation_groups rows) of the unlinked citations whose author
// matches a Postgres regular expression (case-insensitive), by citation id
export const findUnlinkedCitationPlaces = async(
  db: Kysely<Database>, authorPattern: string,
): Promise<Map<string, CitationPart[][]>> => {
  const rows   = await db.selectFrom('citation_groups')
    .innerJoin('citations', 'citations.id', 'citation_groups.citation_id')
    .selectAll('citation_groups')
    .where('citations.author', '~*', authorPattern)
    .where('citations.reference_book_id', 'is', null)
    .orderBy('citation_groups.id')
    .execute();
  const places = new Map<string, CitationPart[][]>();

  for (const row of rows) {
    const r     = row as unknown as Record<string, string | number | null>;
    const parts = Array.from({ length: MAX_GROUP_PARTS }, (_, i) => i + 1)
      .filter((i) => r[`part${ i }_type`] !== null && r[`part${ i }_type`] !== undefined)
      .map((i) => ({ type: String(r[`part${ i }_type`]), value: Number(r[`part${ i }_value`]) }));
    const id    = String(row.citation_id);
    places.set(id, [...(places.get(id) ?? []), parts]);
  }
  return places;
};

// Set citations' authors and titles (see fillCitationAuthors), in one
// statement per chunk, clearing the cached citations of the pages of the books they point at;
// how many were updated
export const saveCitationNames = async(
  db: Kysely<Database>, names: { id: string, author: string, title: string }[]
): Promise<number> => {
  let updated = 0;

  for (const chunk of chunks(names)) {
    const result = await sql`
      UPDATE citations SET author = r.author, title = r.title
      FROM unnest(
        ${ chunk.map((n) => n.id) }::bigint[],
        ${ chunk.map((n) => n.author) }::text[],
        ${ chunk.map((n) => n.title) }::text[]
      ) AS r(id, author, title)
      WHERE citations.id = r.id`.execute(db);
    updated     += Number(result.numAffectedRows ?? 0);
  }
  await PageCitedCountsCacheActions.clearCachedCountsOf(
    db, await PageCitedCountsCacheQueries.findCitedIds(db, { citationIds: names.map((n) => n.id) })
  );
  return updated;
};

// Every citation whose author matches a Postgres regular expression (case-insensitive), in
// reading order as findCitationsFromOtherBooks
export const findCitationsByAuthor = (db: Kysely<Database>, authorPattern: string) => (
  db.selectFrom('citations')
    .select([
      'citations.id', 'citations.source_book_id', 'citations.source_footnote_page', 'citations.author',
      'citations.title', 'citations.location', 'citations.raw', 'citations.reference_book_id',
    ])
    .where('citations.author', '~*', authorPattern)
    .orderBy('citations.source_book_id')
    .orderBy('citations.source_footnote_page')
    .orderBy('citations.id')
    .execute()
);

// Replace citations' citation_groups rows with the given places, leaving
// what they point at; then clear the cached counts of the pages of the books they point at
export const replaceCitationGroups = (
  db: Kysely<Database>, citations: { id: string, groups: PlaceGroup[] }[],
) => db.transaction().execute(async(trx) => {
  for (const chunk of chunks(citations)) {
    await trx.deleteFrom('citation_groups').where('citation_id', 'in', chunk.map((c) => c.id)).execute();

    const groupRows = chunk.flatMap((c) => c.groups.map((place) => groupRow(c.id, place)));
    for (const groupChunk of chunks(groupRows)) {
      await trx.insertInto('citation_groups').values(groupChunk).execute();
    }
  }
  await CitationsBookPagesActions.refreshCitations(trx, citations.map((c) => c.id));
  await PageCitedCountsCacheActions.clearCachedCountsOf(
    trx, await PageCitedCountsCacheQueries.findCitedIds(trx, { citationIds: citations.map((c) => c.id) })
  );
});

// Point citations at a book, replacing their citation_groups rows with the given places, in one
// transaction; then clear the cached counts of the pages of the books they pointed at and the
// book. Returns the counts saved.
export const relinkCitations = (
  db: Kysely<Database>, bookId: string, citations: { id: string, groups: PlaceGroup[] }[]
) => db.transaction().execute(async(trx) => {
  let groups        = 0;
  const citedBefore = await PageCitedCountsCacheQueries.findCitedIds(
    trx, { citationIds: citations.map((c) => c.id) }
  );

  for (const chunk of chunks(citations)) {
    const ids = chunk.map((c) => c.id);

    await trx.updateTable('citations').set({ reference_book_id: bookId }).where('id', 'in', ids).execute();
    await trx.deleteFrom('citation_groups').where('citation_id', 'in', ids).execute();

    const groupRows = chunk.flatMap((c) => c.groups.map((place) => groupRow(c.id, place)));
    for (const groupChunk of chunks(groupRows)) {
      await trx.insertInto('citation_groups').values(groupChunk).execute();
      groups += groupChunk.length;
    }
  }

  await CitationsBookPagesActions.refreshCitations(trx, citations.map((c) => c.id));
  await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [...citedBefore, bookId]);

  return { citations: citations.length, groups };
});

// A book's own citations (those in its footnotes), in reading order
export const findCitationsInBook = (db: Kysely<Database>, bookId: string) => (
  db.selectFrom('citations')
    .select([
      'id', 'source_footnote_page', 'source_footnote_identifier', 'author', 'title', 'collection',
      'issue', 'location', 'raw', 'reference_book_id',
    ])
    .where('source_book_id', '=', bookId)
    .orderBy('source_footnote_page')
    .orderBy('id')
    .execute()
);

// Point citations at the books they cite, keeping their locations, in one transaction; then clear
// the cached counts of the pages of the books they pointed at and point at. Returns how many
// were updated.
export const linkCitations = (
  db: Kysely<Database>, links: { citationId: string, bookId: string }[]
): Promise<number> => (
  links.length === 0
    ? Promise.resolve(0)
    : db.transaction().execute(async(trx) => {
      const citationIds = links.map((l) => l.citationId);
      const citedBefore = await PageCitedCountsCacheQueries.findCitedIds(trx, { citationIds });
      const result      = await sql`
        UPDATE citations SET reference_book_id = r.book_id
        FROM unnest(
          ${ citationIds }::bigint[],
          ${ links.map((l) => l.bookId) }::text[]
        ) AS r(citation_id, book_id)
        WHERE citations.id = r.citation_id`.execute(trx);

      await CitationsBookPagesActions.refreshCitations(trx, citationIds);
      await PageCitedCountsCacheActions.clearCachedCountsOf(
        trx, [...citedBefore, ...links.map((l) => l.bookId)]
      );

      return Number(result.numAffectedRows ?? 0);
    })
);
