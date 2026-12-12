// Work out again the pages citations cite (citations_book_pages, see
// model/citations_book_pages.ts), of the books given or of every book, a cited book at a time.
// The actions changing citations, their groups and links, and books' pages keep it up to date:
// this is for a change none makes (alternate ids changed by hand, say), or after the matching
// changes.
//   npm run cli -- build-citations-book-pages [bookIds...]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { CitationsBookPagesActions } from '../../model/citations_book_pages.ts';

@Command({
  name:        'build-citations-book-pages',
  arguments:   '[bookIds...]',
  description: 'work out again the pages citations cite, of the books given or of every book',
})
export class BuildCitationsBookPagesCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  async run(bookIds: string[]): Promise<void> {
    const started = Date.now();
    let books     = 0;
    let rows      = 0;

    await CitationsBookPagesActions.rebuild(this.db, bookIds, (bookId, n) => {
      books++;
      rows += n;
      if (bookIds.length > 0 || books % 500 === 0) {
        console.log(`${ books } ${ bookId }: ${ n } rows`);
      }
    });
    console.log(`${ books } books, ${ rows } rows, in ${ Math.round((Date.now() - started) / 1000) }s`);
  }
}
