// Readers' Kindle clippings, each kept as a note (kindle_clippings; see
// core/kindle_clippings.ts and migrations/0052_create_kindle_clippings.ts):
// those a reader has, the books held a Kindle's title may be and the passages
// a quote may be in, with their pages' text, to find its page; and keeping
// clippings and their notes.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { Clipping, PageText, StoredClipping } from '../core/kindle_clippings.ts';
import { strip_tags } from '../core/book_pages.ts';
import { textHtml } from '../core/rich_text.ts';

type ClippingRow = {
  id: string, key: string, kindle_title: string, kindle_author: string, kindle_page: string | null,
  location_start: number | null, location_end: number | null, quote: string, body: string,
  note_id: string | null,
};

const storedOf = (r: ClippingRow): StoredClipping => ({
  id:            r.id,
  key:           r.key,
  title:         r.kindle_title,
  author:        r.kindle_author,
  page:          r.kindle_page,
  locationStart: r.location_start,
  locationEnd:   r.location_end,
  quote:         r.quote,
  body:          r.body,
  noteId:        r.note_id,
});

const clippingColumns = [
  'c.id', 'c.key', 'c.kindle_title', 'c.kindle_author', 'c.kindle_page', 'c.location_start',
  'c.location_end', 'c.quote', 'c.body', 'c.note_id',
] as const;

// The clippings a reader has kept
const findClippings = async(db: Kysely<Database>, userId: string): Promise<StoredClipping[]> => (
  (await db.selectFrom('kindle_clippings as c')
    .select(clippingColumns)
    .where('c.user_id', '=', userId)
    .orderBy('c.id')
    .execute()).map(storedOf)
);

// A reader's clippings whose notes are on no book (their pages not found)
const findUnmatched = async(db: Kysely<Database>, userId: string): Promise<StoredClipping[]> => (
  (await db.selectFrom('kindle_clippings as c')
    .innerJoin('notes as n', 'n.id', 'c.note_id')
    .select(clippingColumns)
    .where('c.user_id', '=', userId)
    .where('n.book_id', 'is', null)
    .orderBy('c.id')
    .execute()).map(storedOf)
);

// The books a reader's clippings of a Kindle's book were found in before
const findLinkedBooks = async(
  db: Kysely<Database>, userId: string, title: string, author: string,
): Promise<{ bookId: string, matchedBy: string }[]> => {
  const rows = await db.selectFrom('kindle_clippings as c')
    .innerJoin('notes as n', 'n.id', 'c.note_id')
    .select(['n.book_id', sql<string>`max(c.matched_by)`.as('matched_by')])
    .where('c.user_id', '=', userId)
    .where('c.kindle_title', '=', title)
    .where('c.kindle_author', '=', author)
    .where('n.book_id', 'is not', null)
    .groupBy('n.book_id')
    .execute();

  return rows.map((r) => ({ bookId: r.book_id!, matchedBy: r.matched_by }));
};

// SQL: a title's words as compared, whole or before a ":" or ";" (see
// titleWords in core/kindle_clippings.ts)
const titleWordsSql = (column: string, main: boolean) => {
  const ref = sql.ref(column);
  const raw = main ? sql`regexp_replace(${ ref }, '[:;].*$', '')` : ref;
  return sql`trim(regexp_replace(lower(${ raw }), '[^a-z0-9]+', ' ', 'g'))`;
};

// The books held whose title, or another name of theirs, is in one of these
// forms (see titleForms in core/kindle_clippings.ts), at most `limit`
const findBooksTitled = async(db: Kysely<Database>, forms: string[], limit: number): Promise<string[]> => {
  const result = forms.length === 0 ? { rows: [] } : await sql<{ id: string }>`
    select b.id from books b
    where ${ titleWordsSql('b.title', false) } = any(${ forms }::text[])
      or ${ titleWordsSql('b.title', true) } = any(${ forms }::text[])
    union
    select n.book_id from alternate_book_names n
    where ${ titleWordsSql('n.name', false) } = any(${ forms }::text[])
      or ${ titleWordsSql('n.name', true) } = any(${ forms }::text[])
    limit ${ limit }
  `.execute(db);

  return result.rows.map((r) => r.id);
};

export type PassagePlace = { bookId: string, pageNumber: number, endPageNumber: number };

// The passages with these words (stemmed in English), in these books (null:
// any): with all of them, or (`any`) with the most of them first; at most
// `limit`
const findPassagesWith = async(
  db: Kysely<Database>, words: string[], bookIds: string[] | null, any: boolean, limit: number,
): Promise<PassagePlace[]> => {
  const query = words.join(any ? ' | ' : ' & ');
  const books = bookIds === null ? sql`true` : sql`p.book_id = any(${ bookIds }::text[])`;
  const rows  = words.length === 0 ? [] : (await sql<{ book_id: string, page_number: number, end_page_number: number }>`
    select p.book_id, p.page_number, p.end_page_number
    from passages p
    where p.search @@ to_tsquery('english', ${ query }) and ${ books }
    order by ts_rank_cd(p.search, to_tsquery('english', ${ query }), 32) desc, p.id
    limit ${ limit }
  `.execute(db)).rows;

  return rows.map((r) => ({ bookId: r.book_id, pageNumber: r.page_number, endPageNumber: r.end_page_number }));
};

// The text of a book's pages from one to another, in order (their running
// heads and footers left out)
const findPagesText = async(
  db: Kysely<Database>, bookId: string, from: number, to: number,
): Promise<PageText[]> => {
  const rows = await db.selectFrom('page_blocks')
    .select(['page_number', 'html'])
    .where('book_id', '=', bookId)
    .where('page_number', '>=', from)
    .where('page_number', '<=', to)
    .where('label', 'not in', ['PageHeader', 'PageFooter'])
    .orderBy('page_number')
    .orderBy('position')
    .execute();

  return [...Map.groupBy(rows, (r) => r.page_number)].map(([pageNumber, blocks]) => ({
    pageNumber, text: blocks.map((b) => strip_tags(b.html)).join(' '),
  }));
};

// A page's printed number; undefined for a page not held
const findPrintedPageNumber = async(
  db: Kysely<Database>, bookId: string, pageNumber: number,
): Promise<string | undefined> => (
  (await db.selectFrom('pages').select('printed_page_number')
    .where('book_id', '=', bookId).where('page_number', '=', pageNumber)
    .executeTakeFirst())?.printed_page_number
);

// Every reader's Kindle books whose clippings' notes are on no book held
// (none found, or one no longer held): each Kindle title and author, with
// how many such notes it has
const findUnattachedWorks = async(db: Kysely<Database>): Promise<{ title: string, author: string, notes: number }[]> => (
  (await db.selectFrom('kindle_clippings as k')
    .innerJoin('notes as n', 'n.id', 'k.note_id')
    .leftJoin('books as b', 'b.id', 'n.book_id')
    .select(['k.kindle_title as title', 'k.kindle_author as author', (eb) => eb.fn.countAll<string>().as('notes')])
    .where('b.id', 'is', null)
    .groupBy(['k.kindle_title', 'k.kindle_author'])
    .orderBy('notes', 'desc')
    .execute()).map((r) => ({ title: r.title, author: r.author, notes: Number(r.notes) }))
);

export const KindleClippingQueries = {
  findClippings,
  findUnattachedWorks,
  findUnmatched,
  findLinkedBooks,
  findBooksTitled,
  findPassagesWith,
  findPagesText,
  findPrintedPageNumber,
};

// Where a clipping's text was found: a page of a book held, how (see
// migrations/0052_create_kindle_clippings.ts)
export type ClippingPlace = {
  bookId: string, pageNumber: number, printedPageNumber: string, matchedBy: 'title' | 'text',
};

const clippingValues = (c: Clipping) => ({
  key:            c.key,
  kindle_title:   c.title,
  kindle_author:  c.author,
  kindle_page:    c.page,
  location_start: c.locationStart,
  location_end:   c.locationEnd,
  quote:          c.quote,
  body:           c.body,
  ...(c.addedAt === null ? {} : { added_at: new Date(c.addedAt) }),
});

const placeValues = (place: ClippingPlace | undefined) => ({
  book_id:             place?.bookId ?? null,
  page_number:         place?.pageNumber ?? null,
  printed_page_number: place?.printedPageNumber ?? '',
});

// Keep a new clipping, and make its note: on its page if found, in a folder
// (null: none), made when the clipping was
const createClipping = async(
  db: Kysely<Database>, userId: string, c: Clipping, place: ClippingPlace | undefined,
  folderId: string | null,
): Promise<void> => {
  const note = await db.insertInto('notes')
    .values({
      user_id:   userId,
      folder_id: folderId,
      ...placeValues(place),
      quote:     c.quote,
      body:      c.body,
      body_html: textHtml(c.body),
      ...(c.addedAt === null ? {} : { created_at: new Date(c.addedAt) }),
    })
    .returning('id')
    .executeTakeFirstOrThrow();

  await db.insertInto('kindle_clippings')
    .values({ user_id: userId, ...clippingValues(c), note_id: note.id, matched_by: place?.matchedBy ?? null })
    .execute();
};

// Keep a clipping changed, and change its note: its quote and body as far as
// they changed (what the reader wrote in the app kept otherwise), and its page
// when found again (`place`: undefined to leave it, null for none)
const updateClipping = async(
  db: Kysely<Database>, id: string, noteId: string, c: Clipping,
  changed: { quote: boolean, body: boolean }, place: ClippingPlace | null | undefined,
): Promise<void> => {
  await db.updateTable('kindle_clippings')
    .set({
      ...clippingValues(c),
      ...(place === undefined ? {} : { matched_by: place?.matchedBy ?? null }),
    })
    .where('id', '=', id)
    .execute();

  if (changed.quote || changed.body || place !== undefined) {
    await db.updateTable('notes')
      .set({
        ...(changed.quote ? { quote: c.quote } : {}),
        ...(changed.body ? { body: c.body, body_html: textHtml(c.body), body_markdown: null } : {}),
        ...(place === undefined ? {} : placeValues(place ?? undefined)),
      })
      .where('id', '=', noteId)
      .execute();
  }
};

// A reader's folder of this name at the top (case aside), made when they
// have none
const findOrCreateFolder = async(db: Kysely<Database>, userId: string, name: string): Promise<string> => {
  const found = await db.selectFrom('note_folders').select('id')
    .where('user_id', '=', userId).where('parent_id', 'is', null)
    .where(sql<boolean>`lower(name) = lower(${ name })`)
    .orderBy('id')
    .executeTakeFirst();

  return found?.id ?? (await db.insertInto('note_folders')
    .values({ user_id: userId, name, parent_id: null })
    .returning('id')
    .executeTakeFirstOrThrow()).id;
};

export const KindleClippingActions = { createClipping, updateClipping, findOrCreateFolder };
