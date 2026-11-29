import { Kysely, sql } from 'kysely';

// The divisions of St. Bonaventure's works in the Quaracchi edition (see
// core/quaracchi_works.ts): the doubts about the Master's text in the
// Commentary on the Sentences ("I Sent. d. 1, dub. 3"), the collations of the
// Collationes in Hexaemeron ("Coll. 6"), and sermons, as citation_groups
// part types besides the others (see 0034_prologue_thesis_epilogue_location_types.ts)
const PARTS = 8;

const TYPES = [
  'page', 'chapter', 'book', 'volume', 'question', 'article', 'lecture', 'position', 'verse', 'part',
  'bekker number', 'line', 'stephanus number', 'objection', 'sed contra', 'respondeo', 'ad', 'distinction',
  'prose', 'metre', 'prologue', 'thesis', 'epilogue',
];
const ADDED = ['dubium', 'collation', 'sermon'];

const replaceChecks = async(db: Kysely<unknown>, types: string[]) => {
  for (let n = 1; n <= PARTS; n++) {
    const name = sql.ref(`citation_groups_part${ n }_type_check`);
    await sql`alter table citation_groups
      drop constraint ${ name },
      add constraint ${ name } check (${ sql.ref(`part${ n }_type`) } in (${
  sql.join(types.map((t) => sql.lit(t))) }))`.execute(db);
  }
};

export async function up(db: Kysely<unknown>): Promise<void> {
  await replaceChecks(db, [...TYPES, ...ADDED]);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await replaceChecks(db, TYPES);
}
