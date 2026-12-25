// The queued books that were scanned, imported and crawled each day, for the
// admin panel's import stats (see core/import_stats.ts), from
// queued_book_milestones (kept by a trigger: see migration 0075)
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { MilestoneCount } from '../core/import_stats.ts';

// How many books reached each milestone each day (UTC; null: when isn't
// known), and their pages: those the scan gave, else those the book was
// imported with; uncounted: the books with neither
const findMilestoneCounts = (db: Kysely<Database>): Promise<MilestoneCount[]> => (
  sql<MilestoneCount>`
    with imported_pages as (
      select q.id, count(*)::int as pages
      from queued_book_imports q
      join pages p on p.book_id = q.imported_book_id
      group by q.id
    ), scanned_pages as (
      select queued_book_id as id, pages
      from queued_book_milestones
      where milestone = 'scanned'
    ), reached as (
      select m.milestone, m.reached_at,
        case when m.milestone = 'scanned' then coalesce(s.pages, i.pages)
          else coalesce(i.pages, s.pages) end as pages
      from queued_book_milestones m
      left join scanned_pages s on s.id = m.queued_book_id
      left join imported_pages i on i.id = m.queued_book_id
    )
    select to_char(reached_at at time zone 'UTC', 'YYYY-MM-DD') as day, milestone,
      count(*)::int as books, coalesce(sum(pages), 0)::int as pages,
      (count(*) filter (where pages is null))::int as uncounted
    from reached
    group by 1, 2 order by 1, 2
  `.execute(db).then((r) => r.rows)
);

export const ImportStatsQueries = { findMilestoneCounts };
