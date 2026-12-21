// Reading books' rows from one database and writing them to another (see
// core/book_sync.ts): the books' fingerprints, to see which differ, and the
// copying of a book whole, or of its citations' links, in one transaction
// of the target's each.
import { sql, type Kysely, type RawBuilder } from 'kysely';
import type { Database } from '../api/database.ts';
import {
  BOOK_TABLES, CHECK_TABLE, KEPT_BOOK_COLUMNS, KEPT_VALUE, LINK_TABLES, LINKED_PART, PRESENT_PART,
  SHARED_TABLES, UNCOMPARED_BOOK_COLUMNS,
  type BookScope, type Fingerprint, type SyncTable,
} from '../core/book_sync.ts';
import { BookLayoutActions } from './book_layouts.ts';
import { CitationsBookPagesActions } from './citations_book_pages.ts';
import { PageCitedCountsCacheActions, PageCitedCountsCacheQueries } from './page_cited_counts_cache.ts';

type Db = Kysely<Database>;
type Row = Record<string, unknown>;

// Each table's columns (not the generated ones, which are made on insert)
export type Columns = Map<string, string[]>;

// The rows of a table inserted (or updated) at once, by the size of their
// JSON
const MAX_JSON = 4_000_000;

// Every table synced
export const SYNCED_TABLES = [
  ...SHARED_TABLES, 'alternate_author_names', 'books', ...BOOK_TABLES.map((t) => t.table),
];

// --- reading ---

// The last migration run on a database
const findLatestMigration = async(db: Db): Promise<string | undefined> => (
  (await sql<{ name: string }>`SELECT max(name) AS name FROM kysely_migration`.execute(db)).rows[0]?.name
);

// The tables' columns, generated ones left out
const findColumns = async(db: Db, tables: string[]): Promise<Columns> => {
  const rows = (await sql<{ table_name: string, column_name: string }>`
    SELECT table_name, column_name FROM information_schema.columns
    WHERE table_schema = 'public' AND table_name = ANY(${ tables }::text[]) AND is_generated = 'NEVER'
    ORDER BY table_name, ordinal_position`.execute(db)).rows;

  return rows.reduce(
    (columns, r) => columns.set(r.table_name, [...(columns.get(r.table_name) ?? []), r.column_name]),
    new Map<string, string[]>(),
  );
};

// Each book's fingerprints (see Fingerprint in core/book_sync.ts), of the
// books given (every book's when none are)
const findFingerprints = async(db: Db, bookIds?: string[]): Promise<Fingerprint[]> => {
  const of   = (column: string) => (bookIds === undefined
    ? sql``
    : sql`WHERE ${ sql.ref(column) } = ANY(${ bookIds }::text[])`);
  const rows = (await sql<{ book_id: string, part: string, value: string | null }>`
    SELECT id AS book_id, 'book' AS part,
      md5((to_jsonb(b) - ${ [...KEPT_BOOK_COLUMNS, ...UNCOMPARED_BOOK_COLUMNS] }::text[])::text) AS value
    FROM books b ${ of('b.id') }
    UNION ALL SELECT book_id, 'pages', count(*) || ':' || sum(hashtext(coalesce(printed_page_number, '')))
    FROM pages ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'blocks', count(*) || ':' || max(id)
    FROM page_blocks ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT source_book_id, 'citations', count(*) || ':' || max(id)
    FROM citations ${ of('source_book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'places', count(*) || ':' || max(id)
    FROM book_pages_to_citations ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'passages', count(*) || ':' || max(id) || ':' || count(embedding)
    FROM passages ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'part_names', count(*) || ':' || max(id) || ':' || sum(hashtext(name))
    FROM book_part_names ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT p.book_id, 'parallel', count(b.id) || ':' || max(p.id) || ':' || coalesce(max(b.id), 0)
    FROM parallel_texts p LEFT JOIN parallel_blocks b ON b.parallel_text_id = p.id ${ of('p.book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'authors', string_agg(author_id || ':' || position, ',' ORDER BY position, author_id)
    FROM book_authors ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'other_ids', string_agg(alternate_id, ',' ORDER BY alternate_id)
    FROM alternate_ids ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'other_names', string_agg(name, '|' ORDER BY id)
    FROM alternate_book_names ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'categories', string_agg(category_id::text, ',' ORDER BY category_id)
    FROM book_categories ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT book_id, 'copyright', CASE WHEN bool_or(manual) THEN ${ KEPT_VALUE }
      ELSE string_agg(copyright_status || ':' || notes, ',' ORDER BY id) END
    FROM copyright_status_check ${ of('book_id') } GROUP BY 1
    UNION ALL SELECT source_book_id, 'links', sum(hashtext(concat_ws('|', reference_book_id, author, title)))::text
    FROM citations ${ of('source_book_id') } GROUP BY 1
    UNION ALL SELECT c.source_book_id, 'groups', count(*) || ':' || max(g.id)
    FROM citation_groups g JOIN citations c ON c.id = g.citation_id ${ of('c.source_book_id') } GROUP BY 1
  `.execute(db)).rows;

  return rows.map((r) => ({ bookId: r.book_id, part: r.part, value: r.value ?? '' }));
};

// Each book's quick fingerprints (see PRESENT_PART in core/book_sync.ts):
// one of every book, and one of each book with citations, of their count and
// latest change (by citations_source_book_updated_idx, not reading them), in
// microseconds (not as text, which is in the session's time zone)
const findQuickFingerprints = async(db: Db): Promise<Fingerprint[]> => {
  const rows = (await sql<{ book_id: string, part: string, value: string }>`
    SELECT id AS book_id, ${ PRESENT_PART }::text AS part, '' AS value FROM books
    UNION ALL SELECT source_book_id, ${ LINKED_PART }::text,
      count(*) || ':' || coalesce((extract(epoch FROM max(updated_at)) * 1e6)::bigint::text, '')
    FROM citations GROUP BY 1
  `.execute(db)).rows;

  return rows.map((r) => ({ bookId: r.book_id, part: r.part, value: r.value }));
};

const scopeOf = (scope: BookScope, bookId: string): RawBuilder<unknown> => ('via' in scope
  ? sql`${ sql.ref(scope.column) } IN (
      SELECT id FROM ${ sql.table(scope.via.table) } WHERE ${ sql.ref(scope.via.column) } = ${ bookId })`
  : sql`${ sql.ref(scope.column) } = ${ bookId }`);

const columnList = (columns: string[], prefix = '') => sql.join(columns.map((c) => sql.ref(`${ prefix }${ c }`)));

// The rows of a table where a condition holds
const findRows = async(db: Db, table: string, columns: string[], where: RawBuilder<unknown>): Promise<Row[]> => (
  (await sql<Row>`SELECT ${ columnList(columns) } FROM ${ sql.table(table) } WHERE ${ where }`.execute(db)).rows
);

// A book's rows of a table, a batch at a time in the order of its key (all
// at once when it has none)
async function* bookRows(db: Db, t: SyncTable, columns: string[], bookId: string): AsyncGenerator<Row[]> {
  if (t.key === undefined) {
    yield await findRows(db, t.table, columns, scopeOf(t.scope, bookId));
  }
  else {
    const key = columnList(t.key);
    let after: Row | undefined;

    for (;;) {
      const past = after === undefined
        ? sql``
        : sql`AND (${ key }) > (${ sql.join(t.key.map((k) => sql`${ after![k] }`)) })`;
      const rows = (await sql<Row>`
        SELECT ${ columnList(columns) } FROM ${ sql.table(t.table) }
        WHERE ${ scopeOf(t.scope, bookId) } ${ past }
        ORDER BY ${ key } LIMIT ${ t.batch ?? 1000 }`.execute(db)).rows;
      if (rows.length > 0) {
        yield rows;
      }
      if (rows.length < (t.batch ?? 1000)) {
        break;
      }
      after = rows.at(-1);
    }
  }
}

// --- writing ---

// Rows in batches whose JSON isn't much over MAX_JSON, as JSON
const jsonBatches = (rows: Row[]): string[] => {
  const batches: string[] = [];
  let batch: string[]     = [];
  let size                = 0;

  for (const row of rows) {
    const json = JSON.stringify(row);
    if (batch.length > 0 && size + json.length > MAX_JSON) {
      batches.push(`[${ batch.join(',') }]`);
      batch = [];
      size  = 0;
    }
    batch.push(json);
    size += json.length;
  }
  if (batch.length > 0) {
    batches.push(`[${ batch.join(',') }]`);
  }
  return batches;
};

const recordsOf = (table: string, json: string) => (
  sql`json_populate_recordset(NULL::${ sql.table(table) }, ${ json }::json) AS r`
);

// Insert rows into a table, where the conditions on each (as r) hold; how
// many were
const insertRows = async(
  db: Db, table: string, columns: string[], rows: Row[], conditions: RawBuilder<unknown>[] = [],
): Promise<number> => {
  const where  = conditions.length > 0 ? sql`WHERE ${ sql.join(conditions, sql` AND `) }` : sql``;
  let inserted = 0;

  for (const json of jsonBatches(rows)) {
    const result = await sql`
      INSERT INTO ${ sql.table(table) } (${ columnList(columns) })
      SELECT ${ columnList(columns, 'r.') } FROM ${ recordsOf(table, json) } ${ where }`.execute(db);
    inserted    += Number(result.numAffectedRows ?? 0);
  }
  return inserted;
};

// Insert rows into a table, or update those it has by id (keeping its
// values of the columns kept where the rows' are null)
const upsertRows = async(db: Db, table: string, columns: string[], rows: Row[], kept: string[] = []) => {
  const set = sql.join(columns.filter((c) => c !== 'id').map((c) => (kept.includes(c)
    ? sql`${ sql.ref(c) } = coalesce(${ sql.ref(`excluded.${ c }`) }, ${ sql.ref(`${ table }.${ c }`) })`
    : sql`${ sql.ref(c) } = ${ sql.ref(`excluded.${ c }`) }`)));

  for (const json of jsonBatches(rows)) {
    await sql`
      INSERT INTO ${ sql.table(table) } (${ columnList(columns) })
      SELECT ${ columnList(columns, 'r.') } FROM ${ recordsOf(table, json) }
      ON CONFLICT (id) DO UPDATE SET ${ set }`.execute(db);
  }
};

// Update rows of a table by id; how many were
const updateRows = async(db: Db, table: string, columns: string[], rows: Row[]): Promise<number> => {
  const set   = columns.filter((c) => c !== 'id');
  let updated = 0;

  for (const json of jsonBatches(rows)) {
    const result = await sql`
      UPDATE ${ sql.table(table) } AS t SET (${ columnList(set) }) = ROW(${ columnList(set, 'r.') })
      FROM ${ recordsOf(table, json) } WHERE t.id = r.id`.execute(db);
    updated     += Number(result.numAffectedRows ?? 0);
  }
  return updated;
};

// The conditions on a table's rows inserted (see SyncTable)
const insertConditions = (t: SyncTable): RawBuilder<unknown>[] => [
  ...(t.kept === undefined || 'via' in t.scope ? [] : [sql`NOT EXISTS (
    SELECT 1 FROM ${ sql.table(t.table) } k
    WHERE ${ sql.ref(`k.${ t.scope.column }`) } = ${ sql.ref(`r.${ t.scope.column }`) } AND ${ sql.ref(`k.${ t.kept }`) })`]),
  ...(t.references === undefined ? [] : [sql`${ sql.ref(`r.${ t.references.column }`) } IN (
    SELECT id FROM ${ sql.table(t.references.table) })`]),
];

const columnsOf = (columns: Columns, table: string): string[] => {
  const of = columns.get(table);
  if (of === undefined) {
    throw new Error(`no columns of ${ table }`);
  }
  else {
    return of;
  }
};

// Copy the shared rows a book's rows reference (see SHARED_TABLES), then
// its row
const copyBookRow = async(source: Db, trx: Db, columns: Columns, bookId: string): Promise<void> => {
  const books                                          = await findRows(source, 'books', columnsOf(columns, 'books'), sql`id = ${ bookId }`);
  const book                                           = books[0]!;
  const issues                                         = book['journal_issue_id'] === null ? [] : await findRows(
    source, 'journal_issues', columnsOf(columns, 'journal_issues'), sql`id = ${ book['journal_issue_id'] }`,
  );
  const journal                                        = issues.map((i) => i['journal_id']);
  const authors                                        = sql`id IN (SELECT author_id FROM book_authors WHERE book_id = ${ bookId })`;
  const shared: [string, RawBuilder<unknown> | null][] = [
    ['collections', book['collection_id'] === null ? null : sql`id = ${ book['collection_id'] }`],
    ['journals', journal.length > 0 ? sql`id = ANY(${ journal }::bigint[])` : null],
    ['journal_issues', issues.length > 0 ? sql`id = ${ book['journal_issue_id'] }` : null],
    ['authors', authors],
  ];

  for (const [table, where] of shared) {
    if (where !== null) {
      await upsertRows(trx, table, columnsOf(columns, table), await findRows(source, table, columnsOf(columns, table), where));
    }
  }
  const names   = sql`author_id IN (SELECT author_id FROM book_authors WHERE book_id = ${ bookId })`;
  const nameRow = columnsOf(columns, 'alternate_author_names');
  const ids     = (await findRows(source, 'book_authors', ['author_id'], sql`book_id = ${ bookId }`))
    .map((r) => r['author_id']);
  await sql`DELETE FROM alternate_author_names WHERE author_id = ANY(${ ids }::bigint[])`.execute(trx);
  await insertRows(trx, 'alternate_author_names', nameRow, await findRows(source, 'alternate_author_names', nameRow, names));
  await upsertRows(trx, 'books', columnsOf(columns, 'books'), books, KEPT_BOOK_COLUMNS);
};

// --- syncing ---

// Copy a book whole from source to target, replacing the target's copy, in
// one transaction: how many rows of each table were copied, and how long
// each step took, in milliseconds (each table's, the copy of its row and the
// deletion of its rows before, and the working out of what's derived)
const copyBook = (
  source: Db, target: Db, columns: Columns, bookId: string,
): Promise<{ copied: Map<string, number>, took: Map<string, number> }> => (
  target.transaction().execute(async(trx) => {
    const copied      = new Map<string, number>();
    const took        = new Map<string, number>();
    const timed       = async<T>(step: string, work: () => Promise<T>): Promise<T> => {
      const started = Date.now();
      const result  = await work();
      took.set(step, (took.get(step) ?? 0) + Date.now() - started);
      return result;
    };
    const citedBefore = await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: bookId });

    await timed('row', () => copyBookRow(source, trx, columns, bookId));
    for (const t of [...BOOK_TABLES].reverse()) {
      const kept = t.kept === undefined ? sql`` : sql`AND NOT ${ sql.ref(t.kept) }`;
      await timed('delete', () => sql`DELETE FROM ${ sql.table(t.table) } WHERE ${ scopeOf(t.scope, bookId) } ${ kept }`.execute(trx));
    }
    for (const t of BOOK_TABLES) {
      const rows = bookRows(source, t, columnsOf(columns, t.table), bookId);
      for (;;) {
        const next = await timed(`${ t.table } (read)`, () => rows.next());
        if (next.done === true) {
          break;
        }
        else {
          const n = await timed(t.table, () => insertRows(trx, t.table, columnsOf(columns, t.table), next.value, insertConditions(t)));
          copied.set(t.table, (copied.get(t.table) ?? 0) + n);
        }
      }
    }
    // (derived, so worked out here rather than copied: its pages, citations and other ids are
    // new; its layout, like them, isn't one of BOOK_TABLES)
    await timed('cited pages', () => CitationsBookPagesActions.refreshCitedBook(trx, bookId));
    await timed('citations\' pages', () => CitationsBookPagesActions.refreshCitationsInBook(trx, bookId));
    await timed('layout', () => BookLayoutActions.refreshLayout(trx, bookId));
    await timed('caches', async() => PageCitedCountsCacheActions.clearCachedCountsOf(trx, [
      bookId, ...citedBefore,
      ...await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: bookId }),
    ]));
    return { copied, took };
  })
);

// Copy a book's row from source to target (and the shared rows it
// references), in one transaction
const copyRow = (source: Db, target: Db, columns: Columns, bookId: string): Promise<void> => (
  target.transaction().execute((trx) => copyBookRow(source, trx, columns, bookId))
);

// Copy a book's copyright checks from source to target, replacing the
// target's (but those made by hand there), in one transaction; how many were
const copyChecks = (source: Db, target: Db, columns: Columns, bookId: string): Promise<number> => (
  target.transaction().execute(async(trx) => {
    const t    = CHECK_TABLE;
    const cols = columnsOf(columns, t.table);
    await sql`DELETE FROM ${ sql.table(t.table) } WHERE ${ scopeOf(t.scope, bookId) } AND NOT ${ sql.ref(t.kept!) }`.execute(trx);
    const n = await insertRows(trx, t.table, cols, await findRows(source, t.table, cols, scopeOf(t.scope, bookId)), insertConditions(t));
    // (a withheld book's citations aren't counted)
    await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [
      bookId, ...await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: bookId }),
    ]);
    return n;
  })
);

// Copy a book's citations' links (their columns, by id, and their groups)
// from source to target, in one transaction: how many citations and groups
// were. Its citations must be the same ones in both (see syncPlan).
const copyLinks = (source: Db, target: Db, columns: Columns, bookId: string): Promise<Map<string, number>> => (
  target.transaction().execute(async(trx) => {
    const { citations, groups } = LINK_TABLES;
    const citedBefore           = await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: bookId });
    const cited                 = await findRows(source, 'citations', columnsOf(columns, 'citations'), scopeOf(citations.scope, bookId));
    const updated               = await updateRows(trx, 'citations', columnsOf(columns, 'citations'), cited);
    if (updated !== cited.length) {
      throw new Error(`${ bookId }: ${ cited.length } citations, ${ updated } in the target: sync the book whole`);
    }
    await sql`DELETE FROM citation_groups WHERE ${ scopeOf(groups.scope, bookId) }`.execute(trx);
    const grouped = await findRows(source, 'citation_groups', columnsOf(columns, 'citation_groups'), scopeOf(groups.scope, bookId));
    await insertRows(trx, 'citation_groups', columnsOf(columns, 'citation_groups'), grouped);
    await CitationsBookPagesActions.refreshCitationsInBook(trx, bookId);
    await PageCitedCountsCacheActions.clearCachedCountsOf(trx, [
      ...citedBefore, ...await PageCitedCountsCacheQueries.findCitedIds(trx, { sourceBookId: bookId }),
    ]);
    return new Map([['citations', updated], ['citation_groups', grouped.length]]);
  })
);

// Set the target's id sequences of the tables synced past the ids copied
// into them, so the rows it makes don't take them
const resetSequences = async(target: Db, columns: Columns): Promise<void> => {
  for (const table of SYNCED_TABLES.filter((t) => columnsOf(columns, t).includes('id'))) {
    // (books' ids are their names: no sequence)
    const seq = (await sql<{ seq: string | null }>`
      SELECT pg_get_serial_sequence(${ table }, 'id') AS seq`.execute(target)).rows[0]?.seq ?? null;
    if (seq !== null) {
      await sql`
        SELECT setval(${ seq }::regclass, greatest(m, nextval(${ seq }::regclass)))
        FROM (SELECT max(id) AS m FROM ${ sql.table(table) }) x WHERE m IS NOT NULL`.execute(target);
    }
  }
};

export const BookSyncQueries = { findLatestMigration, findColumns, findFingerprints, findQuickFingerprints };
export const BookSyncActions = { copyBook, copyRow, copyLinks, copyChecks, resetSequences };
