import { Kysely, sql } from 'kysely';

// The sections of Suárez's disputations ("Metaph. disp. 22, sect. 3") and
// the prolegomena of his De gratia ("proleg. 4, c. 8"), as citation_groups
// part types besides the others (see 0048_cause_location_type.ts, and
// core/suarez_citations.ts)
const PARTS = 8;

const TYPES = [
  'page', 'chapter', 'book', 'volume', 'question', 'article', 'lecture', 'position', 'verse', 'part',
  'bekker number', 'line', 'stephanus number', 'objection', 'sed contra', 'respondeo', 'ad', 'distinction',
  'prose', 'metre', 'prologue', 'thesis', 'epilogue', 'dubium', 'collation', 'sermon', 'quaestiuncula',
  'member', 'particula', 'treatise', 'disputation', 'cause',
];
const ADDED = ['section', 'prolegomenon'];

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
