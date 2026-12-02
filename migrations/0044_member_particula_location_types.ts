import { Kysely, sql } from 'kysely';

// The members and particulae of St. Albert's Summae in Borgnet's edition (see
// core/albert_works.ts: "S. th. II, q. 4, m. 2, a. 5, part. 3"), as
// citation_groups part types besides the others (see
// 0043_quaestiuncula_location_type.ts)
const PARTS = 8;

const TYPES = [
  'page', 'chapter', 'book', 'volume', 'question', 'article', 'lecture', 'position', 'verse', 'part',
  'bekker number', 'line', 'stephanus number', 'objection', 'sed contra', 'respondeo', 'ad', 'distinction',
  'prose', 'metre', 'prologue', 'thesis', 'epilogue', 'dubium', 'collation', 'sermon', 'quaestiuncula',
];
const ADDED = ['member', 'particula'];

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
