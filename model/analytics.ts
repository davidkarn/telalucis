// What readers made, for the admin panel's analytics (see
// core/analytics.ts): accounts (users), research chat conversations and
// notes, how many there are and how many were made each day. A deleted
// conversation is counted on the day it was made, but not among those
// there are.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { DayCount } from '../core/analytics.ts';

export type MadeTable = 'users' | 'conversations' | 'notes';

export type MadeTotals = { accounts: number, conversations: number, notes: number };

// How many rows of `table` were made each day (UTC) since `since`
const findDailyMade = (
  db: Kysely<Database>, table: MadeTable, since: Date,
): Promise<DayCount[]> => (
  sql<DayCount>`
    select to_char(t.created_at at time zone 'UTC', 'YYYY-MM-DD') as day,
      count(*)::int as count
    from ${ sql.table(table) } t
    where t.created_at >= ${ since }
    group by 1 order by 1
  `.execute(db).then((r) => r.rows)
);

// How many accounts, conversations (not deleted) and notes there are
const countMade = (db: Kysely<Database>): Promise<MadeTotals> => (
  sql<MadeTotals>`
    select
      (select count(*) from users)::int as accounts,
      (select count(*) from conversations where deleted_at is null)::int as conversations,
      (select count(*) from notes)::int as notes
  `.execute(db).then((r) => r.rows[0]!)
);

export const AnalyticsQueries = { findDailyMade, countMade };
