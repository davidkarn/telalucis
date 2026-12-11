import { Kysely, sql } from 'kysely';

// Faster citations' locations (citation_columns' locations_cited in api/citations.service.ts,
// asked once a citation): a citation's groups read from an index holding all they're read for
// (an index-only scan), not from the table. A page cited thousands of times (the Bible's
// Matthew 5: 6,500 citations) read a table page or more for each, scattered: most of the time
// it took (0.95s to 0.1s locally, far more on a slower disk). It replaces the index of their
// citation ids alone (migrations/0008_index_citation_groups.ts), which it begins with.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create index citation_groups_citation_covering_idx
    on citation_groups (citation_id)
    include (id, raw, part1_type, part1_value, part2_type, part2_value, part3_type, part3_value,
             part4_type, part4_value, part5_type, part5_value, part6_type, part6_value,
             part7_type, part7_value, part8_type, part8_value)`.execute(db);
  await sql`drop index citation_groups_citation_id_idx`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`create index citation_groups_citation_id_idx on citation_groups (citation_id)`.execute(db);
  await sql`drop index citation_groups_citation_covering_idx`.execute(db);
}
