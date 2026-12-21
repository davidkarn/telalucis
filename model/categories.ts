// Categories in their groups, the authors, books and journals in each
// (author_categories, book_categories, journal_categories), and an LLM's
// sorting of them into a group's categories (category_classifications; see
// migrations/0038_create_categories.ts and core/category_classification.ts).
import { sql, type Kysely, type RawBuilder } from 'kysely';
import type { CategoryMemberKind, CategorySource, Database } from '../api/database.ts';
import {
  categoryLabels, type Classification, type GroupToClassify, type MemberToClassify,
} from '../core/category_classification.ts';
import type { CategoryDef, CategoryGroupDef } from '../core/default_categories.ts';

// What can be put in a category: its table of memberships, the column naming
// it there, and its own table
const MEMBERSHIPS = {
  author:  { table: 'author_categories', column: 'author_id', members: 'authors' },
  book:    { table: 'book_categories', column: 'book_id', members: 'books' },
  journal: { table: 'journal_categories', column: 'journal_id', members: 'journals' },
} as const;

// The id of the group named `name` (ignoring case), added when there's none
// yet; one found takes the description, applies_to and many given
const findOrCreateGroup = async(
  db: Kysely<Database>, group: Omit<CategoryGroupDef, 'categories'>,
): Promise<string> => {
  const values = {
    name: group.name, description: group.description, applies_to: group.appliesTo, many: group.many,
  };
  const found  = await db.selectFrom('category_groups')
    .select('id')
    .where(sql<boolean>`lower(name) = lower(${ group.name })`)
    .executeTakeFirst();

  if (found) {
    await db.updateTable('category_groups').set(values).where('id', '=', found.id).execute();
    return found.id;
  }
  else {
    return (await db.insertInto('category_groups')
      .values(values)
      .returning('id')
      .executeTakeFirstOrThrow()).id;
  }
};

// The id of the category of the group named `name` (ignoring case) under
// parentId (null: at the top), added when there's none yet; one found takes
// the description given, when one is
const findOrCreateCategory = async(
  db: Kysely<Database>, groupId: string, name: string, parentId: string | null = null,
  description?: string,
): Promise<string> => {
  const found = await db.selectFrom('categories')
    .select('id')
    .where('group_id', '=', groupId)
    .where(sql<boolean>`lower(name) = lower(${ name })`)
    .where(sql<boolean>`coalesce(parent_id, 0) = coalesce(${ parentId }::bigint, 0)`)
    .executeTakeFirst();

  if (found) {
    if (description !== undefined) {
      await db.updateTable('categories').set({ description }).where('id', '=', found.id).execute();
    }
    return found.id;
  }
  else {
    return (await db.insertInto('categories')
      .values({ group_id: groupId, name, parent_id: parentId, description: description ?? '' })
      .returning('id')
      .executeTakeFirstOrThrow()).id;
  }
};

// Adds the groups and their categories, those there already brought up to
// date; nothing is removed. The number of categories.
const seedCategoryGroups = async(db: Kysely<Database>, groups: CategoryGroupDef[]): Promise<number> => {
  let count = 0;
  const seed = async(groupId: string, categories: CategoryDef[], parentId: string | null) => {
    for (const category of categories) {
      const id = await findOrCreateCategory(
        db, groupId, category.name, parentId, category.description ?? '',
      );
      count++;
      await seed(groupId, category.children ?? [], id);
    }
  };

  for (const group of groups) {
    await seed(await findOrCreateGroup(db, group), group.categories, null);
  }

  return count;
};

// Puts the author, book or journal `memberId` in the category; nothing when
// it's in it already
const addToCategory = async(
  db: Kysely<Database>, kind: CategoryMemberKind, memberId: string, categoryId: string,
  source: CategorySource = 'manual',
): Promise<void> => {
  const { table, column } = MEMBERSHIPS[kind];

  await sql`insert into ${ sql.table(table) } (${ sql.ref(column) }, category_id, source)
    values (${ memberId }, ${ categoryId }, ${ source })
    on conflict do nothing`.execute(db);
};

const removeFromCategory = async(
  db: Kysely<Database>, kind: CategoryMemberKind, memberId: string, categoryId: string,
): Promise<void> => {
  const { table, column } = MEMBERSHIPS[kind];

  await sql`delete from ${ sql.table(table) }
    where ${ sql.ref(column) } = ${ memberId } and category_id = ${ categoryId }`.execute(db);
};

const deleteCategory = async(db: Kysely<Database>, categoryId: string): Promise<void> => {
  await db.deleteFrom('categories').where('id', '=', categoryId).execute();
};

// Keeps an LLM's classification of a member in a group: its categories there
// from an LLM before are replaced with those chosen now, unless it was put in
// any of the group's by hand, which stand alone
const saveClassification = (
  db: Kysely<Database>, c: Classification & { model: string },
): Promise<void> => db.transaction().execute(async(trx) => {
  const { table, column } = MEMBERSHIPS[c.kind];
  const ofGroup           = sql`category_id in (
    select id from categories where group_id = ${ c.groupId })`;
  const { rows: [byHand] } = await sql<{ count: number }>`
    select count(*)::int as count from ${ sql.table(table) }
    where ${ sql.ref(column) } = ${ c.memberId } and source = 'manual' and ${ ofGroup }`.execute(trx);

  await sql`delete from ${ sql.table(table) }
    where ${ sql.ref(column) } = ${ c.memberId } and source = 'llm' and ${ ofGroup }`.execute(trx);
  for (const categoryId of byHand!.count > 0 ? [] : c.categoryIds) {
    await addToCategory(trx, c.kind, c.memberId, categoryId, 'llm');
  }

  await trx.insertInto('category_classifications')
    .values({
      member_kind: c.kind, member_id: c.memberId, group_id: c.groupId, model: c.model, notes: c.notes,
    })
    .onConflict((oc) => oc.columns(['member_kind', 'member_id', 'group_id']).doUpdateSet({
      model: c.model, notes: c.notes, created_at: new Date(),
    }))
    .execute();
});

export const CategoryActions = {
  findOrCreateGroup, findOrCreateCategory, seedCategoryGroups, addToCategory, removeFromCategory,
  deleteCategory, saveClassification,
};

export type CategoryRow = {
  id: string, group_name: string, name: string, parent_id: string | null,
  author_count: number, book_count: number, journal_count: number,
};

// The categories, by group and name, with how many authors, books and
// journals are in each (not counting those under it)
const findCategories = (db: Kysely<Database>): Promise<CategoryRow[]> => (
  sql<CategoryRow>`
    select c.id::text, g.name as group_name, c.name, c.parent_id::text,
      (select count(*) from author_categories m where m.category_id = c.id)::int as author_count,
      (select count(*) from book_categories m where m.category_id = c.id)::int as book_count,
      (select count(*) from journal_categories m where m.category_id = c.id)::int as journal_count
    from categories c
    join category_groups g on g.id = c.group_id
    order by lower(g.name), lower(c.name), c.id
  `.execute(db).then((r) => r.rows)
);

export type MemberCategoryRow = {
  id: string, group_name: string, name: string, parent_id: string | null, source: CategorySource,
};

// The categories the author, book or journal `memberId` is in, by group and name
const categoriesOf = (
  db: Kysely<Database>, kind: CategoryMemberKind, memberId: string,
): Promise<MemberCategoryRow[]> => {
  const { table, column } = MEMBERSHIPS[kind];

  return sql<MemberCategoryRow>`
    select c.id::text, g.name as group_name, c.name, c.parent_id::text, m.source
    from categories c
    join category_groups g on g.id = c.group_id
    join ${ sql.table(table) } m on m.category_id = c.id
    where m.${ sql.ref(column) } = ${ memberId }
    order by lower(g.name), lower(c.name), c.id
  `.execute(db).then((r) => r.rows);
};

// The ids of the authors, books or journals in the category
const membersOf = (
  db: Kysely<Database>, kind: CategoryMemberKind, categoryId: string,
): Promise<string[]> => {
  const { table, column } = MEMBERSHIPS[kind];

  return sql<{ id: string }>`
    select ${ sql.ref(column) }::text as id from ${ sql.table(table) }
    where category_id = ${ categoryId }
    order by ${ sql.ref(column) }
  `.execute(db).then((r) => r.rows.map((row) => row.id));
};

// The groups applying to authors, books or journals (`kind`), each with its
// categories labelled, by name; with groupNames, those named only (ignoring case)
const findGroupsToClassify = async(
  db: Kysely<Database>, kind: CategoryMemberKind, groupNames?: string[],
): Promise<GroupToClassify[]> => {
  const named      = (groupNames ?? []).map((n) => n.toLowerCase());
  const groups     = (await db.selectFrom('category_groups')
    .select(['id', 'name', 'description', 'many'])
    .where(sql<boolean>`${ kind } = any(applies_to)`)
    .orderBy('name')
    .execute())
    .filter((g) => named.length === 0 || named.includes(g.name.toLowerCase()));
  const categories = groups.length === 0 ? [] : await db.selectFrom('categories')
    .select(['id', 'group_id', 'name', 'parent_id', 'description'])
    .where('group_id', 'in', groups.map((g) => g.id))
    .orderBy('id')
    .execute();
  const labels     = categoryLabels(categories);

  return groups.map((g) => ({
    ...g,
    categories: categories.filter((c) => c.group_id === g.id)
      .map((c) => ({ id: c.id, label: labels.get(c.id)!, description: c.description })),
  }));
};

// The ids of the authors, books or journals not yet classified by an LLM in
// any of the groups (all of them, with redo), by id; with ids, of those only
const findMembersToClassify = async(
  db: Kysely<Database>, kind: CategoryMemberKind, groupIds: string[],
  options: { ids?: string[], limit?: number, redo?: boolean } = {},
): Promise<string[]> => {
  const { members } = MEMBERSHIPS[kind];
  const ids         = options.ids ?? [];
  const pending     = options.redo ? sql`true` : sql`exists (
    select 1 from unnest(${ groupIds }::bigint[]) as g(id)
    where not exists (
      select 1 from category_classifications cc
      where cc.member_kind = ${ kind } and cc.member_id = m.id::text and cc.group_id = g.id))`;

  return (await sql<{ id: string }>`
    select m.id::text as id from ${ sql.table(members) } m
    where ${ pending }
      and ${ ids.length > 0 ? sql`m.id::text in (${ sql.join(ids) })` : sql`true` }
    order by m.id
    ${ options.limit === undefined ? sql`` : sql`limit ${ options.limit }` }
  `.execute(db)).rows.map((r) => r.id);
};

// How much of a book's text the model is shown, from its start
const OPENING_CHARACTERS = 1500;

// How many of an author's or journal's works the model is shown
const WORKS_SHOWN = 12;

const memberDetailsQuery = (kind: CategoryMemberKind, ids: string[]) => {
  if (kind === 'author') {
    return sql<MemberToClassify>`
      select a.id::text as id, a.name, json_build_object(
        'otherNames', coalesce((select json_agg(n.name order by n.id) from alternate_author_names n
          where n.author_id = a.id and lower(n.name) <> lower(a.name)), '[]'),
        'works', coalesce((select json_agg(w.title) from (
          select b.title from book_authors ba join books b on b.id = ba.book_id
          where ba.author_id = a.id order by b.journal_issue_id nulls first, b.title
          limit ${ WORKS_SHOWN }) w), '[]')
      ) as details
      from authors a where a.id::text in (${ sql.join(ids) })
      order by a.id`;
  }
  else if (kind === 'book') {
    return sql<MemberToClassify>`
      select b.id, b.title as name, json_strip_nulls(json_build_object(
        'author', b.author,
        'translator', b.translator,
        'journal', j.name,
        'issueYear', extract(year from i.start_date)::int,
        'openingText', (select left(string_agg(p.text, ' ' order by p.position), ${ OPENING_CHARACTERS })
          from passages p where p.book_id = b.id and p.position < 4)
      )) as details
      from books b
      left join journal_issues i on i.id = b.journal_issue_id
      left join journals j on j.id = i.journal_id
      where b.id in (${ sql.join(ids) })
      order by b.id`;
  }
  else {
    return sql<MemberToClassify>`
      select j.id::text as id, j.name, json_build_object(
        'firstYear', (select extract(year from min(i.start_date))::int from journal_issues i
          where i.journal_id = j.id),
        'lastYear', (select extract(year from max(i.end_date))::int from journal_issues i
          where i.journal_id = j.id),
        'articleTitles', coalesce((select json_agg(w.title) from (
          select b.title from books b join journal_issues i on i.id = b.journal_issue_id
          where i.journal_id = j.id order by random() limit ${ WORKS_SHOWN }) w), '[]')
      ) as details
      from journals j where j.id::text in (${ sql.join(ids) })
      order by j.id`;
  }
};

// The authors, books or journals with what the model is shown of them
const findMembersDetails = async(
  db: Kysely<Database>, kind: CategoryMemberKind, ids: string[],
): Promise<MemberToClassify[]> => (
  ids.length === 0 ? [] : (await memberDetailsQuery(kind, ids).execute(db)).rows
);

export type CategoryDetails = {
  id: string, name: string, group: string, description: string, parentId: string | null,
  parentName: string | null,
};

// A category with its group and the category it's under; undefined for none
const findCategory = async(db: Kysely<Database>, categoryId: string): Promise<CategoryDetails | undefined> => (
  (await sql<CategoryDetails>`
    select c.id::text, c.name, g.name as "group", c.description, c.parent_id::text as "parentId",
      p.name as "parentName"
    from categories c
    join category_groups g on g.id = c.group_id
    left join categories p on p.id = c.parent_id
    where c.id = ${ categoryId }
  `.execute(db)).rows[0]
);

export type CategoryFacet = { id: string, name: string, group: string, bookCount: number };

// The other categories the books in every one of `categoryIds` are in, with
// how many of those books each holds (those `shown` in the library's lists
// only: see CopyrightStatusCheckSql), by group and the most books first
const findBookFacets = async(
  db: Kysely<Database>, categoryIds: string[], shown: (bookIdColumn: string) => RawBuilder<boolean>,
): Promise<CategoryFacet[]> => (
  (await sql<CategoryFacet>`
    with books_in as (
      select b.id from books b
      where ${ sql.join(categoryIds.map((id) => sql`exists (
        select 1 from book_categories m where m.book_id = b.id and m.category_id = ${ id })`), sql` and `) }
        and ${ shown('b.id') }
    )
    select c.id::text, c.name, g.name as "group", count(*)::int as "bookCount"
    from book_categories bc
    join books_in on books_in.id = bc.book_id
    join categories c on c.id = bc.category_id
    join category_groups g on g.id = c.group_id
    where bc.category_id not in (${ sql.join(categoryIds) })
    group by c.id, c.name, g.name
    order by lower(g.name), count(*) desc, lower(c.name)
  `.execute(db)).rows
);

export type CategoryCount = { id: string, name: string, bookCount: number };
export type GroupOfCategories = { name: string, categories: CategoryCount[] };

// The groups of books' categories named in `groupNames` (ignoring case; all of them, by name,
// when none are), in that order, each with its categories holding books, the most books first,
// `length` of them at most (all when it's undefined), and how many books each holds (those
// shown in the library's lists only, as findBookFacets counts them; not counting those under
// it). A group named that isn't one of books' is left out.
const findGroupsOfCategories = async(
  db: Kysely<Database>, groupNames: string[], length: number | undefined,
  withheld: () => RawBuilder<string>,
): Promise<GroupOfCategories[]> => {
  const wanted = groupNames.map((n) => n.toLowerCase());
  const rows   = (await sql<{ group: string, id: string, name: string, bookCount: number }>`
    with counted as (
      select g.name as "group", c.id::text, c.name, count(*)::int as "bookCount",
        row_number() over (partition by g.id order by count(*) desc, lower(c.name)) as rank
      from book_categories bc
      join categories c on c.id = bc.category_id
      join category_groups g on g.id = c.group_id
      where 'book' = any(g.applies_to)
        and bc.book_id not in ${ withheld() }
        ${ wanted.length > 0 ? sql`and lower(g.name) in (${ sql.join(wanted) })` : sql`` }
      group by g.id, g.name, c.id, c.name
    )
    select "group", id, name, "bookCount" from counted
    ${ length === undefined ? sql`` : sql`where rank <= ${ length }` }
    order by lower("group"), rank
  `.execute(db)).rows;
  const names  = [...new Set(rows.map((r) => r.group))];
  const order  = wanted.length > 0
    ? wanted.flatMap((w) => names.filter((n) => n.toLowerCase() === w))
    : names;

  return order.map((name) => ({
    name,
    categories: rows.filter((r) => r.group === name)
      .map((r) => ({ id: r.id, name: r.name, bookCount: r.bookCount })),
  }));
};

export const CategoryQueries = {
  findCategories, categoriesOf, membersOf, findGroupsToClassify, findMembersToClassify,
  findMembersDetails, findCategory, findBookFacets, findGroupsOfCategories,
};
