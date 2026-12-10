// Look on archive.org for the books readers have notes on that aren't in
// the library (their Kindle clippings' books whose notes are on no book
// held; see core/noted_books.ts), and download and queue for OCR those with
// a public copy, as find-and-queue-cited-books does the books cited.
//   npm run cli -- queue-noted-books [--notes-from <url>] [--dry-run]
// --notes-from: read the notes from another database (the production one,
// where readers keep them; SYNC_DATABASE_URL's, say), queueing in this one.
// --dry-run: list what would be looked for and found, without queueing.
import { Inject } from '@nestjs/common';
import { Kysely, PostgresDialect } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { Pool } from 'pg';
import { executeActions } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { actionsForArchivePlan, planArchiveQueue, type ArchiveCopy } from '../../core/cited_books.ts';
import { notedPlan, type NotedWork } from '../../core/noted_books.ts';
import { searchArchive } from '../../lib/archive_search.ts';
import { BookQueries } from '../../model/books.ts';
import { KindleClippingQueries } from '../../model/kindle_clippings.ts';
import { QueuedBookImportsQueries } from '../../model/queued_book_imports.ts';

// After this many archive.org searches fail in a row, the rest aren't tried
const MAX_CONSECUTIVE_ERRORS = 5;

type Options = { notesFrom?: string, dryRun?: boolean };

const named = (w: NotedWork) => `${ w.title } (${ w.author }; ${ w.notes } notes)`;

@Command({
  name:        'queue-noted-books',
  description: 'Queue from archive.org the books readers have notes on that are not in the library',
})
export class QueueNotedBooksCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--notes-from <url>', description: 'read the notes from this database (production)' })
  parseNotesFrom(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'list what would be looked for and found, without queueing' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const notesDb = options.notesFrom === undefined
      ? this.db
      : new Kysely<Database>({ dialect: new PostgresDialect({ pool: new Pool({ connectionString: options.notesFrom }) }) });

    try {
      const works = await KindleClippingQueries.findUnattachedWorks(notesDb);
      const plan  = notedPlan(
        works,
        await BookQueries.findBookNames(this.db),
        await QueuedBookImportsQueries.findQueuedBookNames(this.db),
      );

      console.log(`${ works.length } Kindle books with notes on no book held: ${ plan.search.length } to look for, `
        + `${ plan.held.length } held, ${ plan.queued.length } queued already, ${ plan.skipped.length } without a title or author`);
      plan.held.forEach((w) => console.log(`  held, its notes not found in it: ${ named(w) }: ${ w.bookId }`));
      plan.queued.forEach((w) => console.log(`  queued already: ${ named(w) }`));
      plan.skipped.forEach((w) => console.log(`  skipped: ${ named(w) }`));

      const found = await this.findCopies(plan.search);
      const queue = planArchiveQueue(found, await QueuedBookImportsQueries.findQueuedUrls(this.db), await BookQueries.findBookIds(this.db));
      queue.toQueue.forEach((c) => console.log(`  to queue: ${ c.title } (${ c.author }): ${ c.archiveUrl }`));
      queue.skipped.forEach((s) => console.log(`  not queued: ${ s.archiveUrl }: ${ s.reason }`));
      queue.failed.forEach((f) => console.log(`  not queued: ${ f.archiveUrl }: ${ f.error }`));

      if (options.dryRun !== true && queue.toQueue.length > 0) {
        const results = await executeActions(this.db, actionsForArchivePlan(queue));
        const queued  = Object.entries(results).filter(([id, r]) => id.startsWith('saveToQueue:') && r?.success === true);
        console.log(`queued ${ queued.length } of ${ queue.toQueue.length }`);
      }
    }
    finally {
      if (notesDb !== this.db) {
        await notesDb.destroy();
      }
    }
  }

  // A public copy on archive.org of each work that has one
  private async findCopies(works: NotedWork[]): Promise<ArchiveCopy[]> {
    const found: ArchiveCopy[] = [];
    let errors                 = 0;

    for (const w of works) {
      if (errors >= MAX_CONSECUTIVE_ERRORS) {
        console.log(`  not looked for (archive.org unreachable): ${ named(w) }`);
      }
      else {
        try {
          const hit = await searchArchive(w.author, w.title);
          errors    = 0;
          if (hit === null) {
            console.log(`  none on archive.org: ${ named(w) }`);
          }
          else {
            console.log(`  found: ${ named(w) }: ${ hit.identifier }`);
            found.push({
              archiveUrl: `https://archive.org/details/${ hit.identifier }`,
              pdfUrl:     hit.pdf,
              title:      hit.title || w.title,
              author:     hit.creator || w.author,
            });
          }
        }
        catch (e) {
          errors++;
          console.log(`  couldn't look for ${ named(w) }: ${ e instanceof Error ? e.message : String(e) }`);
        }
      }
    }
    return found;
  }
}
