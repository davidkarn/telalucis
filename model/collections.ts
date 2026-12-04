// Collections of works in numbered volumes, each work a book of its own
// ("Patrologia Latina": books.collection_id, with the volumes it's in; see
// migrations/0046_create_collections.ts).
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';

// The id of the collection named `name`, added when there's none yet
const findOrCreateCollection = async(db: Kysely<Database>, name: string): Promise<string> => {
  const found = await db.selectFrom('collections')
    .select('id')
    .where('name', '=', name)
    .executeTakeFirst();

  return found?.id ?? (await db.insertInto('collections')
    .values({ name })
    .onConflict((oc) => oc.column('name').doNothing())
    .returning('id')
    .executeTakeFirstOrThrow()).id;
};

// Put the book in the collection named `name`, printed in its volumes from
// firstVolume to lastVolume (the collection added when there's none yet)
const setBookCollection = async(
  db: Kysely<Database>, bookId: string, name: string, firstVolume: number, lastVolume: number,
): Promise<number> => {
  const collectionId = await findOrCreateCollection(db, name);
  const updated      = await db.updateTable('books')
    .set({
      collection_id:           collectionId,
      collection_first_volume: firstVolume,
      collection_last_volume:  lastVolume,
    })
    .where('id', '=', bookId)
    .executeTakeFirst();

  return Number(updated.numUpdatedRows);
};

export type CollectedBook = { id: string, collection: string, firstVolume: number, lastVolume: number };

// The books in collections, with the collections' names and their volumes;
// with bookId, that book's only
const findCollectedBooks = async(db: Kysely<Database>, bookId?: string): Promise<CollectedBook[]> => {
  const rows = await db.selectFrom('books')
    .innerJoin('collections', 'collections.id', 'books.collection_id')
    .select([
      'books.id', 'collections.name', 'books.collection_first_volume', 'books.collection_last_volume',
    ])
    .$if(bookId !== undefined, (q) => q.where('books.id', '=', bookId!))
    .orderBy('books.id')
    .execute();

  return rows.flatMap((r) => (
    r.collection_first_volume === null || r.collection_last_volume === null
      ? []
      : [{
        id:          r.id,
        collection:  r.name,
        firstVolume: r.collection_first_volume,
        lastVolume:  r.collection_last_volume,
      }]
  ));
};

// The collection a book is in, and its volumes there; undefined for a book in none
const findCollectionOfBook = async(
  db: Kysely<Database>, bookId: string,
): Promise<{ name: string, firstVolume: number, lastVolume: number } | undefined> => (
  (await findCollectedBooks(db, bookId)).map(({ collection, firstVolume, lastVolume }) => ({
    name: collection, firstVolume, lastVolume,
  }))[0]
);

export const CollectionActions = { findOrCreateCollection, setBookCollection };
export const CollectionQueries = { findCollectedBooks, findCollectionOfBook };
