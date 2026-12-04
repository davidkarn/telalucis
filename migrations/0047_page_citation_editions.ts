import { Kysely, sql } from 'kysely';

// The edition a page's citation parts are of, when the book's pages are cited
// by more than one edition's numbering: John of St. Thomas's Cursus
// Theologicus held in Vivès's edition, its pages cited [volume 4, page 512]
// in Vivès's and, aligned to it, in Solesmes's (see core/poinsot_works.ts).
// Null for parts every edition shares (a disputation and article) and for
// books cited by one numbering. And Poinsot's disputations, as a
// citation_groups part type besides the others (see
// 0045_treatise_location_type.ts).
const PARTS = 8;

const TYPES = [
  'page', 'chapter', 'book', 'volume', 'question', 'article', 'lecture', 'position', 'verse', 'part',
  'bekker number', 'line', 'stephanus number', 'objection', 'sed contra', 'respondeo', 'ad', 'distinction',
  'prose', 'metre', 'prologue', 'thesis', 'epilogue', 'dubium', 'collation', 'sermon', 'quaestiuncula',
  'member', 'particula', 'treatise',
];
const ADDED = ['disputation'];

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
  await sql`alter table book_pages_to_citations add column edition text`.execute(db);
  await replaceChecks(db, [...TYPES, ...ADDED]);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await replaceChecks(db, TYPES);
  await sql`alter table book_pages_to_citations drop column edition`.execute(db);
}
