// Fill in the years books were published (books.published_year; see
// core/publication_years.ts): journal articles' from their issues, and the
// books scanned on archive.org from the dates archive.org gives them, a
// batch of books a search. Only books whose year isn't known, but with
// --all.
//   npm run cli -- fill-publication-years [--all] [--dry-run]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { archiveIdOf, yearOf } from '../../core/publication_years.ts';
import { findArchiveDates, ITEMS_A_SEARCH } from '../../lib/archive_years.ts';
import { chunked } from '../../lib/lib.ts';
import { PublicationYearActions, PublicationYearQueries } from '../../model/publication_years.ts';

type Options = { all?: boolean, dryRun?: boolean };

@Command({
  name:        'fill-publication-years',
  description: 'Fill in the years books were published, from their journal issues and archive.org',
})
export class FillPublicationYearsCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--all', description: 'every book, not only those whose year is not known' })
  parseAll(): boolean {
    return true;
  }

  @Option({ flags: '--dry-run', description: 'look the years up, without saving them' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const all      = options.all === true;
    const dryRun   = options.dryRun === true;
    const thisYear = new Date().getFullYear();

    if (!dryRun) {
      console.log(`journal articles dated by their issues: ${ await PublicationYearActions.dateJournalArticles(this.db, all) }`);
    }

    const books = await PublicationYearQueries.findBooksToDate(this.db, all);
    const items = books.flatMap((b) => {
      const item = archiveIdOf(b);
      return item === null ? [] : [{ bookId: b.id, item }];
    });
    const byItem                                = new Map(items.map((i) => [i.item, i.bookId]));
    const found: { id: string, year: number }[] = [];
    console.log(`${ books.length } books to date: ${ items.length } may be on archive.org`);

    for (const [k, batch] of chunked(items, ITEMS_A_SEARCH).entries()) {
      try {
        for (const d of await findArchiveDates(batch.map((i) => i.item))) {
          const year   = yearOf(d.date, d.year, thisYear);
          const bookId = byItem.get(d.identifier);
          if (year !== null && bookId !== undefined) {
            found.push({ id: bookId, year });
          }
        }
      }
      catch (e) {
        console.log(`  batch ${ k + 1 }: ${ e instanceof Error ? e.message : String(e) }`);
      }
      if ((k + 1) % 10 === 0) {
        console.log(`  ${ (k + 1) * ITEMS_A_SEARCH } looked up, ${ found.length } dated`);
      }
    }

    const decades = found.reduce((counts, f) => {
      const decade = `${ Math.floor(f.year / 10) * 10 }s`;
      return counts.set(decade, (counts.get(decade) ?? 0) + 1);
    }, new Map<string, number>());
    console.log(`dated from archive.org: ${ found.length } of ${ items.length }`);
    console.log(`  ${ [...decades].sort().map(([d, n]) => `${ d } ${ n }`).join(', ') }`);
    if (!dryRun) {
      console.log(`saved: ${ await PublicationYearActions.saveYears(this.db, found) }`);
    }
  }
}
