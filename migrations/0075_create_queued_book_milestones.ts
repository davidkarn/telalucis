import { Kysely, sql } from 'kysely';

// When each queued book was first scanned (OCR'd), imported, and its
// citations crawled, for the admin panel's import stats: the queue itself
// keeps only a book's latest status. Kept by a trigger, so every change of
// status counts, whoever makes it; a book put back to be imported again keeps
// its first times. reached_at: null when it isn't known. pages: the pages
// scanned, when the scan gave them (see finishOcr in
// model/queued_book_imports.ts).
//
// The books that got there before this are filled in from what was kept: an
// imported book's created_at, or when its queue row last changed, if that was
// for its latest status. Not when many rows changed at the very same moment:
// they were changed together by hand, not by the pipeline.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table queued_book_milestones (
    queued_book_id bigint not null references queued_book_imports (id) on delete cascade,
    milestone text not null check (milestone in ('scanned', 'imported', 'crawled')),
    reached_at timestamptz default now(),
    pages integer,
    primary key (queued_book_id, milestone)
  )`.execute(db);

  await sql`create function record_queued_book_milestone() returns trigger as $$
    begin
      insert into queued_book_milestones (queued_book_id, milestone)
      values (new.id, case new.status
        when 'inProgress' then 'scanned'
        when 'imported' then 'imported'
        else 'crawled'
      end)
      on conflict do nothing;
      return null;
    end
    $$ language plpgsql`.execute(db);

  // made before filling in the past, and locking the queue's writes till this
  // commits, so no change is missed between the two
  await sql`create trigger queued_book_imports_milestone
    after insert or update of status on queued_book_imports
    for each row when (new.status in ('inProgress', 'imported', 'importedAndCrawled'))
    execute function record_queued_book_milestone()`.execute(db);

  await sql`
    with books_reached as (
      select q.id, q.status, b.created_at as imported_at,
        case when count(*) over (partition by q.updated_at) < 10 then q.updated_at end as changed_at
      from queued_book_imports q
      left join books b on b.id = q.imported_book_id
    )
    insert into queued_book_milestones (queued_book_id, milestone, reached_at)
    select id, 'scanned', case when status = 'inProgress' then changed_at end
      from books_reached
      where status in ('inProgress', 'processingContents', 'imported', 'importedAndCrawled', 'complete')
    union all
    select id, 'imported', coalesce(imported_at, case when status = 'imported' then changed_at end)
      from books_reached
      where status in ('imported', 'importedAndCrawled', 'complete')
    union all
    select id, 'crawled', case when status = 'importedAndCrawled' then changed_at end
      from books_reached
      where status in ('importedAndCrawled', 'complete')
  `.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop trigger queued_book_imports_milestone on queued_book_imports`.execute(db);
  await sql`drop function record_queued_book_milestone()`.execute(db);
  await sql`drop table queued_book_milestones`.execute(db);
}
