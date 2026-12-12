// The proper names of parts of a work (book_part_names; see
// core/book_part_names.ts)
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { PartName } from '../core/book_part_names.ts';
import type { CitationPart } from '../core/summa_thml.ts';
import { BookLayoutActions } from './book_layouts.ts';

const PARTS = [1, 2, 3, 4] as const;

// The names of a book's parts; [] when it has none
const findPartNames = async(db: Kysely<Database>, bookId: string): Promise<PartName[]> => {
  const rows = await db.selectFrom('book_part_names')
    .selectAll()
    .where('book_id', '=', bookId)
    .execute();

  return rows.map((row) => ({
    name:  row.name,
    parts: PARTS.flatMap((n): CitationPart[] => {
      const type  = row[`part${ n }_type`];
      const value = row[`part${ n }_value`];
      return type === null || value === null ? [] : [{ type, value }];
    }),
  }));
};

export const BookPartNameQueries = { findPartNames };

// Replace a book's part names with these (at most PARTS parts each), working
// out its layout (its volumes' and contents' names) again. How many were saved.
const replacePartNames = (
  db: Kysely<Database>, bookId: string, names: PartName[],
): Promise<number> => db.transaction().execute(async(trx) => {
  await trx.deleteFrom('book_part_names').where('book_id', '=', bookId).execute();

  if (names.length > 0) {
    await trx.insertInto('book_part_names')
      .values(names.map((n) => {
        if (n.parts.length === 0 || n.parts.length > PARTS.length) {
          throw new Error(`${ bookId }: a part name has 1 to ${ PARTS.length } parts, not ${ n.parts.length }`);
        }
        const row: Record<string, string | number | null> = { book_id: bookId, name: n.name };
        for (const k of PARTS) {
          row[`part${ k }_type`]  = n.parts[k - 1]?.type ?? null;
          row[`part${ k }_value`] = n.parts[k - 1]?.value ?? null;
        }
        return row as { book_id: string, name: string, part1_type: string, part1_value: number };
      }))
      .execute();
  }
  await BookLayoutActions.refreshLayout(trx, bookId);

  return names.length;
});

export const BookPartNameActions = { replacePartNames };
