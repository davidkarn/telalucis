// Report the views of books' pages readers opened (see core/page_views.ts):
// each day's views and visitors, and the books and pages most viewed, over
// the last --days days.
//   npm run cli -- page-views [--days 30] [--top 20]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { PageViewQueries } from '../../model/page_views.ts';

const DAY_MS = 24 * 60 * 60 * 1000;

type Options = { days?: number, top?: number };

const wholeNumber = (flag: string, value: string): number => {
  const n = Number(value);

  if (!Number.isInteger(n) || n < 1) {
    throw new Error(`${ flag } must be a whole number, 1 or more`);
  }
  else {
    return n;
  }
};

@Command({
  name:        'page-views',
  description: 'Report the views of books\' pages: by day, and the books and pages most viewed',
})
export class PageViewsCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '-d, --days <count>', description: 'over the last this many days (30)' })
  parseDays(value: string): number {
    return wholeNumber('--days', value);
  }

  @Option({ flags: '-t, --top <count>', description: 'how many books and pages to list (20)' })
  parseTop(value: string): number {
    return wholeNumber('--top', value);
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const days  = options.days ?? 30;
    const top   = options.top ?? 20;
    const since = new Date(Date.now() - days * DAY_MS);
    const [daily, books, pages] = await Promise.all([
      PageViewQueries.findDailyViews(this.db, since),
      PageViewQueries.findTopBooks(this.db, since, top),
      PageViewQueries.findTopPages(this.db, since, top),
    ]);
    const n = (value: number) => String(value).padStart(7);

    console.log(`Views over the last ${ days } days (a visitor is counted once a day)\n`);
    console.log('day           views visitors');
    for (const d of daily) {
      console.log(`${ d.day } ${ n(d.views) } ${ n(d.visitors) }`);
    }
    console.log(`\nBooks most viewed\n  views visitors`);
    for (const b of books) {
      console.log(`${ n(b.views) } ${ n(b.visitors) }  ${ b.title } (${ b.author }) ${ b.book_id }`);
    }
    console.log(`\nPages most viewed\n  views visitors`);
    for (const p of pages) {
      console.log(`${ n(p.views) } ${ n(p.visitors) }  ${ p.title }, p. ${ p.printed_page_number ?? p.page_number }`
        + ` (${ p.book_id }, page ${ p.page_number })`);
    }
  }
}
