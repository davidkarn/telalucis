// The books a search of the passages is limited to (see core/chat_tools.ts):
// those of authors going by a name, in a category, or with words in their
// titles. Only books shown in the library's searches (not withheld for
// copyright) are counted.
import { sql, type Kysely, type RawBuilder } from 'kysely';
import type { Database } from '../api/database.ts';
import { categoryLabels } from '../core/category_classification.ts';
import { nameWords, type SearchLimits } from '../core/chat_tools.ts';
import { CopyrightStatusCheckSql } from './copyright_status_checks.ts';
import { likePattern } from './model_utils.ts';

// The most authors or categories a name is taken to mean
const MOST_MATCHED = 20;

// SQL: `column` has every one of the words, ignoring case
const hasEvery = (column: string, words: string[]): RawBuilder<boolean> => sql<boolean>`(${
  sql.join(words.map((w) => sql`${ sql.ref(column) } ilike ${ likePattern(w) }`), sql` and `)
})`;

// The authors going by `name`: one of their names is it (ignoring case), or
// else has every word of it ("St. Bonaventure" is Bonaventure's)
const findAuthors = async(db: Kysely<Database>, name: string) => {
  const exact = await db.selectFrom('alternate_author_names as n')
    .innerJoin('authors as a', 'a.id', 'n.author_id')
    .select(['a.id', 'a.name'])
    .distinct()
    .where(sql<boolean>`lower(n.name) = lower(${ name.trim() })`)
    .limit(MOST_MATCHED)
    .execute();
  const words = nameWords(name);

  if (exact.length > 0 || words.length === 0) {
    return exact;
  }
  else {
    return db.selectFrom('alternate_author_names as n')
      .innerJoin('authors as a', 'a.id', 'n.author_id')
      .select(['a.id', 'a.name'])
      .distinct()
      .where(hasEvery('n.name', words))
      .orderBy('a.name')
      .limit(MOST_MATCHED)
      .execute();
  }
};

// The categories named `name` (or its last part, "Philosophy / Metaphysics"),
// ignoring case, else those whose names have it, each with those under it
const findCategories = async(db: Kysely<Database>, name: string) => {
  const all    = await db.selectFrom('categories as c')
    .innerJoin('category_groups as g', 'g.id', 'c.group_id')
    .select(['c.id', 'c.name', 'c.parent_id', 'g.name as group_name'])
    .execute();
  const wanted = (name.split('/').at(-1) ?? name).trim().toLowerCase();
  const exact  = all.filter((c) => c.name.toLowerCase() === wanted);
  const named  = (exact.length > 0 ? exact : all.filter((c) => c.name.toLowerCase().includes(wanted)))
    .slice(0, MOST_MATCHED);
  const under  = (id: string): string[] => [
    id, ...all.filter((c) => c.parent_id === id).flatMap((c) => under(c.id)),
  ];
  const labels = categoryLabels(all);

  return {
    names: named.map((c) => `${ c.group_name }: ${ labels.get(c.id) }`),
    ids:   [...new Set(named.flatMap((c) => under(c.id)))],
  };
};

// SQL: the ids of the books in the categories: put in them, by an author in
// them, or an article in a journal in them
const booksInCategories = (ids: string[]) => sql<string>`(
  select bc.book_id from book_categories bc where bc.category_id = any(${ ids }::bigint[])
  union
  select ba.book_id from book_authors ba
  join author_categories ac on ac.author_id = ba.author_id
  where ac.category_id = any(${ ids }::bigint[])
  union
  select b.id from books b
  join journal_issues i on i.id = b.journal_issue_id
  join journal_categories jc on jc.journal_id = i.journal_id
  where jc.category_id = any(${ ids }::bigint[]))`;

// The books the search is limited to, and what its names matched; null when
// it isn't limited
const findSearchBooks = async(
  db: Kysely<Database>, limits: { author?: string, category?: string, title?: string },
): Promise<{ bookIds: string[], limits: SearchLimits } | null> => {
  if (limits.author === undefined && limits.category === undefined && limits.title === undefined) {
    return null;
  }

  const authors    = limits.author === undefined ? null : await findAuthors(db, limits.author);
  const categories = limits.category === undefined ? null : await findCategories(db, limits.category);
  const title      = limits.title === undefined ? null : nameWords(limits.title);
  const conditions = [
    authors === null ? null : sql`b.id in (select book_id from book_authors
      where author_id = any(${ authors.map((a) => a.id) }::bigint[]))`,
    categories === null ? null : sql`b.id in ${ booksInCategories(categories.ids) }`,
    title === null ? null : title.length === 0 ? sql`false` : sql`(${ hasEvery('b.title', title) }
      or exists (select 1 from alternate_book_names n
        where n.book_id = b.id and ${ hasEvery('n.name', title) }))`,
  ].filter((c) => c !== null);

  const bookIds = (await sql<{ id: string }>`
    select b.id from books b
    where ${ sql.join(conditions, sql` and `) }
      and ${ CopyrightStatusCheckSql.isShownInSearches('b.id') }
  `.execute(db)).rows.map((r) => r.id);

  return {
    bookIds,
    limits: {
      authors:    (authors ?? []).map((a) => a.name),
      categories: categories?.names ?? [],
      bookCount:  bookIds.length,
    },
  };
};

export const PassageFilterQueries = { findSearchBooks };
