import { Kysely, sql } from 'kysely';

// The matching as it was written (citedPagesSql in model/citations_book_pages.ts), frozen here:
// build-citations-book-pages rebuilds the table with the model's
const PARTS = [1, 2, 3, 4, 5, 6, 7, 8];

const groupPairs = sql.join(PARTS.map((n) => (
  sql`(${ sql.ref(`grp.part${ n }_type`) }, ${ sql.ref(`grp.part${ n }_value`) })`
)));

const rowPartCount = sql.join(PARTS.map((n) => (
  sql`(${ sql.ref(`bpc.citation_part_${ n }_type`) } is not null)::int`
)), sql` + `);

const rowPartsInGroup = sql.join(PARTS.map((n) => {
  const type  = sql.ref(`bpc.citation_part_${ n }_type`);
  const value = sql.ref(`bpc.citation_part_${ n }_value`);
  return sql`(${ type } is null or (${ type }, ${ value }) in (${ groupPairs }))`;
}), sql` and `);

// The rows of the citations of a book's pages (refreshCitedBook in the model). Through the
// citations' books, as the model's, rather than the book id given: the planner takes a
// several times slower plan given it.
const fillBook = (db: Kysely<unknown>, bookId: string) => {
  const citations = sql`c.reference_book_id in (
    select ${ bookId }::text union select alternate_id from alternate_ids where book_id = ${ bookId })`;

  return sql`
    insert into citations_book_pages
      (citation_id, source_book_id, book_id, page_number, group_id, parts)
    with cited as (
      select c.id, c.source_book_id, c.reference_book_id as book_id
      from citations c
      where c.reference_book_id is not null and ${ citations }
      union
      select c.id, c.source_book_id, a.book_id
      from citations c
      join alternate_ids a on a.alternate_id = c.reference_book_id
      where ${ citations }
    ),
    cited_books as (
      select * from cited where cited.book_id = ${ bookId }
    )
    select citation_id, source_book_id, book_id, page_number, group_id, max(parts) as parts
    from (
      select cited.id as citation_id, cited.source_book_id, bpc.book_id, bpc.page_number,
        grp.id as group_id, ${ rowPartCount } as parts
      from cited_books cited
      join citation_groups grp on grp.citation_id = cited.id
      join book_pages_to_citations bpc
        on bpc.book_id = cited.book_id
        and bpc.citation_part_1_type = grp.part1_type
        and bpc.citation_part_1_value = grp.part1_value
      where ${ rowPartsInGroup }
      union all
      select cited.id, cited.source_book_id, p.book_id, p.page_number, grp.id, 0
      from cited_books cited
      join citation_groups grp on grp.citation_id = cited.id
      cross join lateral (values ${ groupPairs }) part(type, value)
      join pages p
        on p.book_id = cited.book_id
        and p.printed_page_number = part.value::text
      where part.type = 'page' and p.printed_page_number ~ '^[0-9]+$'
    ) found
    group by citation_id, source_book_id, book_id, page_number, group_id`.execute(db);
};

// The pages citations cite, worked out once (model/citations_book_pages.ts) rather than each
// time a page's citations, a book's pages' counts or a footnote's links are asked for. A row
// for each page a citation's group cites: by parts (how many the page's
// book_pages_to_citations row has) or by its printed number (0). source_book_id, the citing
// book, is the citation's, kept here so a page's citations can be counted without them (and a
// book's own, and withheld books', left out). Its rows go with their citation, group or page.
// Filled here a cited book at a time: all at once, the Bible's citations of each book's first
// chapter meet all its rows together, tens of GB sorted on disk.
//
// pages are keyed by (book_id, page_number): they have no id of their own. The printed-number
// index is for finding a page by a citation's "page" part.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table citations_book_pages (
    citation_id bigint not null references citations (id) on delete cascade,
    group_id bigint not null references citation_groups (id) on delete cascade,
    source_book_id text not null,
    book_id text not null,
    page_number integer not null,
    parts smallint not null,
    primary key (citation_id, group_id, book_id, page_number),
    foreign key (book_id, page_number) references pages (book_id, page_number) on delete cascade
  )`.execute(db);
  await sql`create index citations_book_pages_page_idx
    on citations_book_pages (book_id, page_number) include (citation_id, source_book_id)`.execute(db);
  await sql`create index citations_book_pages_group_idx on citations_book_pages (group_id)`.execute(db);
  await sql`create index citations_book_pages_source_idx
    on citations_book_pages (source_book_id)`.execute(db);
  await sql`create index pages_printed_page_number_idx
    on pages (book_id, printed_page_number)`.execute(db);

  const books = await sql<{ id: string }>`select id from books order by id`.execute(db);
  for (const { id } of books.rows) {
    await fillBook(db, id);
  }
  await sql`analyze citations_book_pages`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop table citations_book_pages`.execute(db);
  await sql`drop index pages_printed_page_number_idx`.execute(db);
}
