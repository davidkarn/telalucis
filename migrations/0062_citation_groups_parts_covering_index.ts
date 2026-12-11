import { Kysely, sql } from 'kysely';

// Faster citations of a page (GET /books/{bookId}/pages/{pageId}/citations,
// citingIdsByParts in model/citations.ts): its book_pages_to_citations rows
// find the citation_groups rows by their first part, then keep those having
// each of their other parts in any place. The first part is often broad (the
// Summa's Part I: 45,000 rows, of which 43 cite I q. 2 a. 3), and each was
// read from the table to be checked. With every part in the index, they're
// checked from it alone (an index-only scan): a twentieth of the pages read.
// Matching the second part by the index instead (as citation_groups_parts_
// lookup_idx does, for citedCountsByPage) would leave out the groups having
// it in another place.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create index citation_groups_parts_covering_idx
    on citation_groups (part1_type, part1_value)
    include (citation_id, part2_type, part2_value, part3_type, part3_value, part4_type,
             part4_value, part5_type, part5_value, part6_type, part6_value, part7_type,
             part7_value, part8_type, part8_value)`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop index citation_groups_parts_covering_idx`.execute(db);
}
