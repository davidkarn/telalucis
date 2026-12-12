// OCR every queued book's PDF with surya, one after another (downloading it first when it's
// missing), marking each inProgress for process-ocred-books to import. A book whose download or
// OCR fails stays queued, to be tried again the next time, and the run goes on to the next one.
//   npm run cli -- ocr-queued-books
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { ocrWithSurya } from '../../lib/surya.ts';
import {
  QueuedBookImportsActions, QueuedBookImportsQueries,
} from '../../model/queued_book_imports.ts';

@Command({
  name:        'ocr-queued-books',
  description: "OCR each queued book's PDF with surya, marking it inProgress for process-ocred-books",
})
export class OcrQueuedBooksCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  async run(): Promise<void> {
    const failed: string[] = [];

    for (let book = await QueuedBookImportsQueries.findNextQueuedBook(this.db, 'queued', failed); book;
      book = await QueuedBookImportsQueries.findNextQueuedBook(this.db, 'queued', failed)) {
      console.log(`${ book.id }: OCR'ing ${ book.title }`);
      try {
        if (!book.pdf_url) {
          throw new Error(`queued book ${ book.id } has no pdf_url`);
        }
        await ocrWithSurya(book.pdf_url);
        await QueuedBookImportsActions.setQueuedBookStatus(this.db, book.id, 'inProgress');
      }
      catch (e) {
        console.error(`${ book.id }: failed, left queued to try again the next time:`, e);
        failed.push(book.id);
      }
    }

    if (failed.length > 0) {
      console.log(`no more books queued for OCR; ${ failed.length } failed and stay queued: ${ failed.join(', ') }`);
      process.exitCode = 1;
    }
    else {
      console.log('no more books queued for OCR');
    }
  }
}
