// Copy books from this database to another (the production one): each book
// new there or changed here whole, replacing its copy there, and the books
// whose citations alone were relinked their citations' links; users' tables
// there (notes, page views, ...) are left alone. See core/book_sync.ts.
//   npm run cli -- sync-books [--to <url>] (--changed | --book <id>...) [--dry-run]
// --to: the target database's URL (default SYNC_DATABASE_URL), e.g.
// postgres://user:pass@host:25060/defaultdb?sslmode=no-verify. --changed:
// every book that differs; --book: these books (repeatable). --dry-run: list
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

type Options = { to?: string, changed?: boolean, book?: string[], dryRun?: boolean };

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
    if (options.changed !== true && (only === undefined || only.length === 0)) {
      throw new Error('give --changed, or --book <id> for each book to sync');
    }

    const target = new Kysely<Database>({ dialect: new PostgresDialect({ pool: new Pool({ connectionString: url }) }) });
    try {
      await this.sync(target, hostOf(url), only, options.dryRun === true);
    }
    finally {
      await target.destroy();
    }
  }

  private async sync(target: Kysely<Database>, host: string, only: string[] | undefined, dryRun: boolean) {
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
    const [source, sink] = await Promise.all([
      BookSyncQueries.findFingerprints(this.db, only), BookSyncQueries.findFingerprints(target, only),
    ]);
    const plan           = syncPlan(source, sink, only);
    const left           = (only ?? []).filter((id) => !plan.books.includes(id) && !plan.links.includes(id));

    console.log(`${ plan.books.length } books to copy, ${ plan.links.length } with only their links to copy`);
    plan.books.forEach((id) => console.log(`  book: ${ id }`));
    plan.links.forEach((id) => console.log(`  links: ${ id }`));
    left.forEach((id) => console.log(`  the same there, or not here: ${ id }`));
    if (only === undefined && plan.targetOnly.length > 0) {
      console.log(`${ plan.targetOnly.length } books there not here (left alone): `
        + `${ plan.targetOnly.slice(0, LISTED).join(', ') }${ plan.targetOnly.length > LISTED ? ', ...' : '' }`);
    }

    if (!dryRun) {
      for (const id of plan.books) {
        const started = Date.now();
        const copied  = await BookSyncActions.copyBook(this.db, target, columns, id);
        console.log(`copied ${ id } (${ ((Date.now() - started) / 1000).toFixed(0) }s): ${ counts(copied) }`);
      }
      for (const id of plan.links) {
        const copied = await BookSyncActions.copyLinks(this.db, target, columns, id);
        console.log(`copied the links of ${ id }: ${ counts(copied) }`);
      }
      await BookSyncActions.resetSequences(target, columns);
      console.log('done');
    }
  }
}
