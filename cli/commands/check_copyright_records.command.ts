// Check the books whose year of publication is known (fill-publication-
// years) against the Copyright Office's records of renewals, and save what
// they show to copyright_status_check (see core/copyright_records.ts):
// those published by the public domain's cutoff in the public domain; those
// published from then through 1963 under copyright when renewed, in the
// public domain (or, in a foreign language, doubtful) when not. Renewals
// whose titles are like a book's but whose author or year don't match are
// listed, for a person to judge, and nothing is saved for the book; so are
// the books the records would free that are judged likely under copyright
// (their years may be wrong, or they were published abroad). Books whose
// latest check was made by hand, or is this check's with the same finding,
// are left.
//   npm run cli -- check-copyright-records [--limit <n>] [--no-office] [--dry-run]
// --no-office: don't search the Copyright Office's public records (the CCE
// renewals only). --limit: check at most this many books published after
// the cutoff.
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import {
  describedRenewal, LAST_RENEWAL_YEAR, recordsCheck, RECORDS_NOTE, renewalMatch, type BookToDate,
} from '../../core/copyright_records.ts';
import { publicDomainCutoffYear } from '../../core/copyright_status.ts';
import { loadRenewals } from '../../lib/cce_renewals.ts';
import { searchRenewals } from '../../lib/copyright_office_search.ts';
import { CopyrightStatusCheckActions, CopyrightStatusCheckQueries } from '../../model/copyright_status_checks.ts';

// After this many searches of the Copyright Office's fail in a row, it isn't searched again
const MAX_CONSECUTIVE_ERRORS = 5;

type Options = { limit?: number, office?: boolean, dryRun?: boolean };

@Command({
  name:        'check-copyright-records',
  description: 'Check the books published through 1963 against the records of copyright renewals',
})
export class CheckCopyrightRecordsCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '-l, --limit <count>', description: 'check at most this many books published after the cutoff' })
  parseLimit(value: string): number {
    return Number(value);
  }

  @Option({ flags: '--no-office', description: 'search the CCE renewals only, not the Copyright Office\'s records' })
  parseOffice(): boolean {
    return false;
  }

  @Option({ flags: '--dry-run', description: 'list what would be saved, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const cutoff  = publicDomainCutoffYear(new Date());
    const dryRun  = options.dryRun === true;
    const rows    = await CopyrightStatusCheckQueries.findDatedBooks(this.db, LAST_RENEWAL_YEAR);
    const left    = rows.filter((r) => r.manual !== true);
    const early   = left.filter((r) => r.published_year! <= cutoff);
    const renewal = left.filter((r) => r.published_year! > cutoff).slice(0, options.limit ?? Infinity);
    const counts  = new Map<string, number>();
    const count   = (what: string) => counts.set(what, (counts.get(what) ?? 0) + 1);

    console.log(`${ rows.length } books dated through ${ LAST_RENEWAL_YEAR }: ${ rows.length - left.length } checked by hand (left), `
      + `${ early.length } published by ${ cutoff }, ${ renewal.length } after to look for renewals of`);
    console.log('reading the CCE renewals...');
    const renewals = await loadRenewals(cutoff, LAST_RENEWAL_YEAR + 1);
    console.log(`  ${ renewals.size } renewals of works of ${ cutoff }-${ LAST_RENEWAL_YEAR + 1 }`);

    let officeErrors = 0;
    for (const [k, row] of [...early, ...renewal].entries()) {
      const book: BookToDate = {
        id:       row.id,
        title:    row.title,
        author:   row.author,
        year:     row.published_year!,
        language: row.language,
        journal:  row.journal,
      };
      // (an article's journal's renewals too, of its issues)
      let found = book.year <= cutoff
        ? []
        : [...new Set([...renewals.find(book.title), ...(book.journal === null ? [] : renewals.find(book.journal))])];

      // (the Copyright Office's searched only when the CCE's have none of it,
      // and for books only: its renewals don't say whether they're
      // periodicals', and the CCE's have theirs since 1978 from it)
      const renewed = found.some((r) => renewalMatch(book, r) === 'renewed');
      const search  = book.year > cutoff && book.journal === null && !renewed && options.office !== false;
      if (search && officeErrors < MAX_CONSECUTIVE_ERRORS) {
        try {
          found        = [...found, ...await searchRenewals(book.title)];
          officeErrors = 0;
        }
        catch (e) {
          officeErrors++;
          console.log(`  couldn't search the Copyright Office for ${ book.id }: ${ e instanceof Error ? e.message : String(e) }`);
        }
      }

      const check = recordsCheck(book, found, cutoff);
      if (check.kind === 'doubtful') {
        count('doubtful (not saved)');
        console.log(`doubtful: ${ book.title } (${ book.author }, ${ book.year }; ${ book.id }): titles alike:`);
        check.renewals.slice(0, 5).forEach((r) => console.log(`    ${ describedRenewal(r) }`));
      }
      else if (check.kind === 'check' && row.notes === check.notes) {
        count('the same as before');
      }
      else if (check.kind === 'check' && check.status !== 'likely_copyrighted' && row.status === 'likely_copyrighted') {
        // (its year may be wrong, or the book published abroad: a person judges)
        count('against "likely copyrighted" (not saved)');
        console.log(`against "likely copyrighted": ${ book.title } (${ book.author }, ${ book.year }; ${ book.id })`
          + `\n    would be ${ check.status }: ${ check.notes }`);
      }
      else if (check.kind === 'check') {
        count(check.status);
        if (check.status !== 'likely_public_domain' || book.year > cutoff) {
          console.log(`${ check.status.padEnd(23) } ${ book.title } (${ book.id })\n    ${ check.notes }`);
        }
        if (!dryRun) {
          await CopyrightStatusCheckActions.saveCheck(this.db, { bookId: book.id, status: check.status, notes: check.notes });
        }
      }
      if ((k + 1) % 500 === 0) {
        console.log(`  ${ k + 1 } checked`);
      }
    }

    console.log(`${ dryRun ? 'would save' : 'saved' } (${ RECORDS_NOTE }): `
      + `${ [...counts].map(([what, n]) => `${ what } ${ n }`).join(', ') }`);
  }
}
