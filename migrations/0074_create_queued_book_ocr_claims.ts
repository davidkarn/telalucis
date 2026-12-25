import { Kysely, sql } from 'kysely';

// The queued books being OCR'd, each claimed by one run of ocr-queued-books,
// so runs on several machines take different books. A run renews its claim
// while it works (renewed_at); one not renewed for a while was left by a run
// that crashed, and another run may take it over (see claimNextBookForOcr in
// model/queued_book_imports.ts). A table of its own, as renewing a claim
// mustn't change the queued book's updated_at, which its trigger would.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table queued_book_ocr_claims (
    queued_book_id bigint primary key references queued_book_imports (id) on delete cascade,
    claimed_by text not null,
    renewed_at timestamptz not null default now()
  )`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table queued_book_ocr_claims`.execute(db);
}
