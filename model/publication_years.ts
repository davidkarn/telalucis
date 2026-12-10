// Books' years of publication (books.published_year; see
// core/publication_years.ts)
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';

// The books whose year isn't known (every book's, with `all`), but journal
// articles (whose issues give theirs): their ids and urls
const findBooksToDate = (db: Kysely<Database>, all: boolean) => {
  const query = db.selectFrom('books').select(['id', 'url']).where('journal_issue_id', 'is', null).orderBy('id');
  return (all ? query : query.where('published_year', 'is', null)).execute();
};

// Set the journal articles' years to their issues' (those not known only,
// but with `all`); how many were set
const dateJournalArticles = async(db: Kysely<Database>, all: boolean): Promise<number> => {
  const result = await sql`
    UPDATE books SET published_year = extract(year FROM i.start_date)::int
    FROM journal_issues i
    WHERE i.id = books.journal_issue_id AND i.start_date IS NOT NULL
      AND books.published_year IS DISTINCT FROM extract(year FROM i.start_date)::int
      ${ all ? sql`` : sql`AND books.published_year IS NULL` }`.execute(db);
  return Number(result.numAffectedRows ?? 0);
};

// Set books' years; how many were set
const saveYears = async(db: Kysely<Database>, years: { id: string, year: number }[]): Promise<number> => {
  if (years.length === 0) {
    return 0;
  }
  else {
    const result = await sql`
      UPDATE books SET published_year = y.year
      FROM unnest(${ years.map((y) => y.id) }::text[], ${ years.map((y) => y.year) }::int[]) AS y(id, year)
      WHERE books.id = y.id AND books.published_year IS DISTINCT FROM y.year`.execute(db);
    return Number(result.numAffectedRows ?? 0);
  }
};

export const PublicationYearQueries = { findBooksToDate };
export const PublicationYearActions = { dateJournalArticles, saveYears };
