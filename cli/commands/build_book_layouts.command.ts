// Work out again how books are laid out, their volumes and tables of contents (book_layouts, see
// model/book_layouts.ts), of the books given or of every book. The actions changing books'
// pages, book_pages_to_citations rows and part names keep them up to date, and a book opened
// without one gets it then: this is for filling the table at once, or after core/volumes.ts or
// core/contents.ts change.
//   npm run cli -- build-book-layouts [bookIds...]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { BookLayoutActions } from '../../model/book_layouts.ts';

@Command({
  name:        'build-book-layouts',
  arguments:   '[bookIds...]',
  description: 'work out again how books are laid out, of the books given or of every book',
})
export class BuildBookLayoutsCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  async run(bookIds: string[]): Promise<void> {
    const started = Date.now();
    let books     = 0;

    await BookLayoutActions.rebuild(this.db, bookIds, (bookId, volumes) => {
      books++;
      if (bookIds.length > 0 || books % 500 === 0) {
        console.log(`${ books } ${ bookId }: ${ volumes } volumes`);
      }
    });
    console.log(`${ books } books, in ${ Math.round((Date.now() - started) / 1000) }s`);
  }
}
