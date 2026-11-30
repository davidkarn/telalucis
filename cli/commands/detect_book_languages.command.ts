// Record the language of the books whose language isn't known, told from
// their text (see core/text_language.ts): Latin, so the reader lets their
// words be looked up in the Latin dictionaries. Books saved since are told
// so when saved (model/books.ts saveBook); this is for those saved before.
//   npm run cli -- detect-book-languages [--dry-run]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { languageOfBlocks } from '../../core/text_language.ts';
import { BookActions, BookQueries } from '../../model/books.ts';

type Options = { dryRun?: boolean };

@Command({
  name:        'detect-book-languages',
  description: "Record the language (Latin) of books whose language isn't known, from their text",
})
export class DetectBookLanguagesCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dry-run', description: 'List the books found Latin without recording it' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const bookIds = await BookQueries.findIdsWithoutLanguage(this.db);
    const latin: string[] = [];

    for (const bookId of bookIds) {
      if (languageOfBlocks(await BookQueries.findBlocksText(this.db, bookId)) === 'la') {
        latin.push(bookId);
        console.log(bookId);
      }
    }

    if (options.dryRun === true) {
      console.log(`${ latin.length } of ${ bookIds.length } books are Latin (not recorded)`);
    }
    else {
      await BookActions.setLanguage(this.db, latin, 'la');
      console.log(`${ latin.length } of ${ bookIds.length } books recorded as Latin`);
    }
  }
}
