// OCR every queued book's PDF with surya, one after another, marking each inProgress for
// process-ocred-books to import. Each PDF is downloaded when it's missing, and erased once it's
// OCR'd, to save space. A book whose download or OCR fails stays queued, its PDF kept, to be
// tried again the next time, and the run goes on to the next one.
// Each book is claimed while it's OCR'd, so this can run on several machines
// sharing the database and the scholshelf folder.
//   npm run cli -- ocr-queued-books
import { Inject } from '@nestjs/common';
import { randomUUID } from 'node:crypto';
import os from 'node:os';
import type { Kysely } from 'kysely';
import { Command, CommandRunner } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { OCR_CLAIM_RENEWAL_MS } from '../../core/queued_books.ts';
import { eraseOcredPdf, ocrWithSurya, scannedPageCount } from '../../lib/surya.ts';
import { QueuedBookImportsActions, type QueuedBook } from '../../model/queued_book_imports.ts';

@Command({
  name:        'ocr-queued-books',
  description: "OCR each queued book's PDF with surya, marking it inProgress for process-ocred-books",
})
export class OcrQueuedBooksCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  async run(): Promise<void> {
    const run              = `${ os.hostname() }:${ process.pid }:${ randomUUID() }`;
    const failed: string[] = [];
    const claimNext        = () => (
      QueuedBookImportsActions.claimNextBookForOcr(this.db, run, failed)
    );

    for (let book = await claimNext(); book; book = await claimNext()) {
      console.log(`${ book.id }: OCR'ing ${ book.title }`);
      try {
        await this.ocrClaimedBook(book, run);
      }
      catch (e) {
        console.error(`${ book.id }: failed, left queued to try again the next time:`, e);
        failed.push(book.id);
        await QueuedBookImportsActions.releaseOcrClaim(this.db, book.id, run);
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

  // OCR a book this run claimed, renewing the claim meanwhile, and mark it
  // inProgress
  private async ocrClaimedBook(book: QueuedBook, run: string) {
    if (!book.pdf_url) {
      throw new Error(`queued book ${ book.id } has no pdf_url`);
    }

    const renewal = setInterval(() => {
      QueuedBookImportsActions.renewOcrClaim(this.db, book.id, run).catch((e) => {
        console.error(`${ book.id }: couldn't renew its claim, trying again:`, e);
      });
    }, OCR_CLAIM_RENEWAL_MS);

    let pages: number;
    try {
      pages = await scannedPageCount(await ocrWithSurya(book.pdf_url));
    }
    finally {
      clearInterval(renewal);
    }

    if (!await QueuedBookImportsActions.finishOcr(this.db, book.id, run, pages)) {
      console.log(`${ book.id }: OCR'd, but taken by another run or out of the queue meanwhile: left as it is`);
    }
    else {
      // the book is OCR'd all the same if its PDF can't be erased
      await eraseOcredPdf(book.pdf_url).catch((e) => {
        console.error(`${ book.id }: OCR'd, but couldn't erase its PDF:`, e);
      });
    }
  }
}
