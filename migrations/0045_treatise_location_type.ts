import { Kysely, sql } from 'kysely';

// The treatises of St. Albert's commentaries on Aristotle in Borgnet's
// edition (see core/albert_works.ts: "II de Anima, tr. 4, c. 12"), as a
// citation_groups part type besides the others (see
// 0044_member_particula_location_types.ts)
const PARTS = 8;

const TYPES = [
  'page', 'chapter', 'book', 'volume', 'question', 'article', 'lecture', 'position', 'verse', 'part',
  'bekker number', 'line', 'stephanus number', 'objection', 'sed contra', 'respondeo', 'ad', 'distinction',
  'prose', 'metre', 'prologue', 'thesis', 'epilogue', 'dubium', 'collation', 'sermon', 'quaestiuncula',
  'member', 'particula',
];
const ADDED = ['treatise'];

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
