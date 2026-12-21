// Copy books from this database to another (the production one): each book
// new there or changed here whole, replacing its copy there, and the books
// whose citations alone were relinked their citations' links; users' tables
// there (notes, page views, ...) are left alone. See core/book_sync.ts.
//   npm run cli -- sync-books [--to <url>] (--changed | --new | --book <id>...) [--dry-run]
// --to: the target database's URL (default SYNC_DATABASE_URL), e.g.
// postgres://user:pass@host:25060/defaultdb?sslmode=no-verify. --changed:
// every book that differs (comparing all their rows, every table's); --new:
// the books the target hasn't, and the citations' links of those whose
// citations have changed since (comparing only which books there are, and
// their citations' updated_at: quick, but a book changed otherwise isn't
// seen); --book: these books (repeatable). --dry-run: list
// what would be copied, without copying. Both databases must have run the
// same migrations, and the target's library tables must be written only by
// this (the rows keep their ids).
import { Inject } from '@nestjs/common';
import { Kysely, PostgresDialect } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { Pool } from 'pg';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { syncPlan } from '../../core/book_sync.ts';
import { BookSyncActions, BookSyncQueries, SYNCED_TABLES } from '../../model/book_sync.ts';

type Options = { to?: string, changed?: boolean, new?: boolean, book?: string[], dryRun?: boolean };

// How many of the target's own books are listed
const LISTED = 20;

const hostOf = (url: string): string => {
  try {
    const u = new URL(url);
    return `${ u.hostname }:${ u.port || 5432 }${ u.pathname }`;
  }
  catch {
    return '(the target)';
  }
};

const counts = (copied: Map<string, number>): string => (
  [...copied].filter(([, n]) => n > 0).map(([table, n]) => `${ table } ${ n }`).join(', ')
);

// The steps that took longest, slowest first, in seconds
const slowest = (took: Map<string, number>): string => (
  [...took].filter(([, ms]) => ms >= 100).sort(([, a], [, b]) => b - a)
    .map(([step, ms]) => `${ step } ${ (ms / 1000).toFixed(1) }s`).join(', ') || 'no step over 0.1s'
);

@Command({
  name:        'sync-books',
  description: 'Copy new and changed books from this database to another (production)',
})
export class SyncBooksCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--to <url>', description: 'the target database (default SYNC_DATABASE_URL)' })
  parseTo(value: string): string {
    return value;
  }

  @Option({ flags: '--changed', description: 'every book that differs in the target' })
  parseChanged(): boolean {
    return true;
  }

  @Option({ flags: '--new', description: 'the books the target hasn\'t, and the links of those relinked' })
  parseNew(): boolean {
    return true;
  }

  @Option({ flags: '--book <id>', description: 'a book to sync (repeatable)' })
  parseBook(value: string, previous: string[] = []): string[] {
    return [...previous, value];
  }

  @Option({ flags: '--dry-run', description: 'list what would be copied, without copying' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const url  = options.to ?? process.env.SYNC_DATABASE_URL;
    const only = options.book;

    if (url === undefined || url.length === 0) {
      throw new Error('no target: give --to <url> or set SYNC_DATABASE_URL');
    }
    if (url === process.env.DATABASE_URL) {
      throw new Error('the target is this database');
    }
    const ways = [options.changed === true, options.new === true, only !== undefined && only.length > 0];
    if (ways.filter((w) => w).length !== 1) {
      throw new Error('give one of --changed, --new, or --book <id> for each book to sync');
    }

    const target = new Kysely<Database>({ dialect: new PostgresDialect({ pool: new Pool({ connectionString: url }) }) });
    try {
      await this.sync(target, hostOf(url), only, options.new === true, options.dryRun === true);
    }
    finally {
      await target.destroy();
    }
  }

  private async sync(
    target: Kysely<Database>, host: string, only: string[] | undefined, quick: boolean, dryRun: boolean,
  ) {
    const [here, there] = await Promise.all([
      BookSyncQueries.findLatestMigration(this.db), BookSyncQueries.findLatestMigration(target),
    ]);
    if (here !== there) {
      throw new Error(`migrations differ: ${ here } here, ${ there } in ${ host }: migrate first`);
    }
    const [columns, theirs] = await Promise.all([
      BookSyncQueries.findColumns(this.db, SYNCED_TABLES), BookSyncQueries.findColumns(target, SYNCED_TABLES),
    ]);
    const differing         = SYNCED_TABLES.filter((t) => columns.get(t)?.join() !== theirs.get(t)?.join());
    if (differing.length > 0) {
      throw new Error(`columns differ in ${ host }: ${ differing.join(', ') }`);
    }

    console.log(`comparing books with ${ host }...`);
    const prints         = (db: Kysely<Database>) => (quick
      ? BookSyncQueries.findQuickFingerprints(db)
      : BookSyncQueries.findFingerprints(db, only));
    const [source, sink] = await Promise.all([prints(this.db), prints(target)]);
    const plan           = syncPlan(source, sink, only);
    const planned        = new Set([...plan.books, ...plan.rows, ...plan.links, ...plan.checks]);
    const left           = (only ?? []).filter((id) => !planned.has(id));
    const list           = (what: string, ids: string[]) => {
      ids.slice(0, LISTED).forEach((id) => console.log(`  ${ what }: ${ id }`));
      if (ids.length > LISTED) {
        console.log(`  ... and ${ ids.length - LISTED } more`);
      }
    };

    console.log(`${ plan.books.length } books to copy whole; of the others, ${ plan.rows.length } with their rows to copy, `
      + `${ plan.links.length } their links, ${ plan.checks.length } their copyright checks`);
    list('book', plan.books);
    list('row', plan.rows);
    list('links', plan.links);
    list('checks', plan.checks);
    left.forEach((id) => console.log(`  the same there, or not here: ${ id }`));
    if (only === undefined && plan.targetOnly.length > 0) {
      console.log(`${ plan.targetOnly.length } books there not here (left alone): `
        + `${ plan.targetOnly.slice(0, LISTED).join(', ') }${ plan.targetOnly.length > LISTED ? ', ...' : '' }`);
    }

    if (!dryRun) {
      for (const id of plan.books) {
        const started = Date.now();
        const { copied, took } = await BookSyncActions.copyBook(this.db, target, columns, id);
        console.log(`copied ${ id } (${ ((Date.now() - started) / 1000).toFixed(0) }s): ${ counts(copied) }`);
        console.log(`  took ${ slowest(took) }`);
      }
      for (const [k, id] of plan.rows.entries()) {
        await BookSyncActions.copyRow(this.db, target, columns, id);
        if ((k + 1) % 500 === 0 || k + 1 === plan.rows.length) {
          console.log(`copied ${ k + 1 } of ${ plan.rows.length } books' rows`);
        }
      }
      for (const id of plan.links) {
        const copied = await BookSyncActions.copyLinks(this.db, target, columns, id);
        console.log(`copied the links of ${ id }: ${ counts(copied) }`);
      }
      for (const [k, id] of plan.checks.entries()) {
        await BookSyncActions.copyChecks(this.db, target, columns, id);
        if ((k + 1) % 500 === 0 || k + 1 === plan.checks.length) {
          console.log(`copied ${ k + 1 } of ${ plan.checks.length } books' copyright checks`);
        }
      }
      await BookSyncActions.resetSequences(target, columns);
      console.log('done');
    }
  }
}
