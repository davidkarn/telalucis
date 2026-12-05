// Texts shown beside a book's own (parallel_texts), in blocks on its pages
// (parallel_blocks), each beside a range of the book's blocks (see
// migrations/0040_create_parallel_texts.ts and core/parallel_alignment.ts).
import { sql, type Kysely } from 'kysely';
import type { Database, ParallelRelation } from '../api/database.ts';
import type { PlacedBlock, PrimaryBlock } from '../core/parallel_alignment.ts';

export type ParallelTextInfo = {
  bookId: string, language: string, relation: ParallelRelation, source: string,
  title?: string | null, translator?: string | null, edition?: string | null, url?: string | null,
  license?: string | null, attribution?: string | null,
};

// Keeps a book's parallel text with its blocks, in place of the one of its
// source and language before; and the book's own language. The text's id.
const replaceParallelText = (
  db: Kysely<Database>, text: ParallelTextInfo, blocks: PlacedBlock[], bookLanguage: string | null,
): Promise<string> => db.transaction().execute(async(trx) => {
  await trx.deleteFrom('parallel_texts')
    .where('book_id', '=', text.bookId)
    .where('source', '=', text.source)
    .where('language', '=', text.language)
    .execute();

  const { id } = await trx.insertInto('parallel_texts')
    .values({
      book_id:     text.bookId,
      language:    text.language,
      relation:    text.relation,
      source:      text.source,
      title:       text.title ?? null,
      translator:  text.translator ?? null,
      edition:     text.edition ?? null,
      url:         text.url ?? null,
      license:     text.license ?? null,
      attribution: text.attribution ?? null,
    })
    .returning('id')
    .executeTakeFirstOrThrow();

  // in chunks: a work has tens of thousands of blocks
  for (let i = 0; i < blocks.length; i += 1000) {
    await trx.insertInto('parallel_blocks')
      .values(blocks.slice(i, i + 1000).map((b) => ({
        parallel_text_id: id,
        page_number:      b.pageNumber,
        position:         b.position,
        html:             b.html,
        from_position:    b.fromPosition,
        to_position:      b.toPosition,
      })))
      .execute();
  }

  if (bookLanguage !== null) {
    await trx.updateTable('books').set({ language: bookLanguage }).where('id', '=', text.bookId).execute();
  }

  return id;
});

export const ParallelTextActions = { replaceParallelText };

export type ParallelTextRow = {
  id: string, language: string, relation: ParallelRelation, title: string | null,
  translator: string | null, source: string, edition: string | null, url: string | null,
  license: string | null, attribution: string | null,
};

const TEXT_COLUMNS = [
  'id', 'language', 'relation', 'title', 'translator', 'source', 'edition', 'url', 'license',
  'attribution',
] as const;

// The book's parallel texts, by language and source
const findParallelTexts = (db: Kysely<Database>, bookId: string): Promise<ParallelTextRow[]> => (
  db.selectFrom('parallel_texts')
    .select(TEXT_COLUMNS)
    .where('book_id', '=', bookId)
    .orderBy('language')
    .orderBy('source')
    .execute()
);

const findParallelText = (
  db: Kysely<Database>, bookId: string, textId: string,
): Promise<ParallelTextRow | undefined> => (
  db.selectFrom('parallel_texts')
    .select(TEXT_COLUMNS)
    .where('book_id', '=', bookId)
    .where('id', '=', textId)
    .executeTakeFirst()
);

export type ParallelBlockRow = {
  position: number, html: string, from_position: number | null, to_position: number | null,
};

// A parallel text's blocks on a page, in order
const findParallelBlocks = (
  db: Kysely<Database>, textId: string, pageNumber: number,
): Promise<ParallelBlockRow[]> => (
  db.selectFrom('parallel_blocks')
    .select(['position', 'html', 'from_position', 'to_position'])
    .where('parallel_text_id', '=', textId)
    .where('page_number', '=', pageNumber)
    .orderBy('position')
    .execute()
);

// The book's own blocks of text (not its headers, footers or footnotes), in
// the order of its pages, as HTML, for aligning a parallel text with them
const findPrimaryBlocks = async(
  db: Kysely<Database>, bookId: string,
): Promise<(Omit<PrimaryBlock, 'text'> & { html: string })[]> => (
  (await sql<{ page_number: number, position: number, html: string }>`
    select page_number, position, html from page_blocks
    where book_id = ${ bookId } and label in ('Text', 'SectionHeader')
    order by page_number, position
  `.execute(db)).rows.map((r) => ({ pageNumber: r.page_number, position: r.position, html: r.html }))
);

// A book's blocks, of every kind (running heads, footnotes too), in order
const findLabelledBlocks = async(
  db: Kysely<Database>, bookId: string,
): Promise<{ pageNumber: number, position: number, label: string, html: string }[]> => (
  (await sql<{ page_number: number, position: number, label: string, html: string }>`
    select page_number, position, label, html from page_blocks
    where book_id = ${ bookId }
    order by page_number, position
  `.execute(db)).rows.map((r) => ({
    pageNumber: r.page_number, position: r.position, label: r.label, html: r.html,
  }))
);

export const ParallelTextQueries = {
  findParallelTexts, findParallelText, findParallelBlocks, findPrimaryBlocks, findLabelledBlocks,
};
