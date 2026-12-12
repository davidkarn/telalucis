import { Kysely, sql } from 'kysely';

// When a queued book was moved to the bottom of the queue from the admin
// panel: the queue takes the books moved to the bottom last, the one moved
// last last (see inQueueOrder in model/queued_book_imports.ts). Null for
// those never moved there, or moved to the top since.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table queued_book_imports add column deprioritized_at timestamptz`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`alter table queued_book_imports drop column deprioritized_at`.execute(db);
}
