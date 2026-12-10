import { Kysely, sql } from 'kysely';

// The year a book held was published: the edition scanned (archive.org's
// date for it), or a journal article's issue's (see
// core/publication_years.ts and fill-publication-years); null when not
// known. What its US copyright turns on (see core/copyright_records.ts).
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table books add column published_year integer
    check (published_year between 1400 and 2100)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`alter table books drop column published_year`.execute(db);
}
