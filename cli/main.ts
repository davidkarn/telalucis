// The command line tools (from src/):  npm run cli -- <command> [args]
//   ocr-queued-books               OCR each queued book's PDF with surya
//   correct-ocr <results...>       correct words OCR misread in surya results (Latin), before importing
//   process-ocred-books            import the next OCR'd book and its footnotes' citations
//   find-and-queue-cited-books     link the next imported books' citations (--count, 1); queue what they cite
//   consolidate-footnote-insights  merge the footnote extraction insights
//   save-cover <bookId>            save a book's cover image from its PDF
//   check-copyright                judge whether the books not checked yet are in the public domain
//   fill-source-snippets           cache every citation's source snippet for the "Cited by" lists
//   import-aquinas                 import Aquinas's English works (../AquinasOperaOmnia), with their citations
//   import-aquinas-latin           import the Latin beside the English works of Aquinas (after import-aquinas)
//   import-quaracchi [workIds...]  import St. Bonaventure's works from the Quaracchi edition, each a book
//   import-journal-issues          import the OCR'd journal issues (../thomist ...), with their citations
//   relink-citations [bookIds...]  link the citations of books in the collection not linked to them
//   build-citations-book-pages [bookIds...]  work out again the pages citations cite
//   build-book-layouts [bookIds...]  work out again how books are laid out (volumes, contents)
//   index-passages [bookIds...]    cut the books' text into passages and embed them, for searching
//   search-passages [question]     search the passages for a question, or measure the search (--eval)
//   seed-categories                add the default category groups and categories
//   classify-categories [ids...]   sort the authors, books and journals into categories, with an LLM
//   page-views                     report the views of books' pages, by day and the most viewed
//   ebook-worker                   make the .mobi e-books readers ask for, until stopped (needs Redis)
//   repl                           a REPL with the database and the models (also: npm run repl)
// A book found on archive.org goes through them in that order (see model/queued_book_imports.ts).
// `npm run cli -- --help` lists them; `npm run cli -- <command> --help` describes one.
// DATABASE_URL, OPENROUTER_KEY, SCHOLSHELF_DIR, EMBEDDINGS_URL and REDIS_URL can come from .env.
import 'dotenv/config';
import 'reflect-metadata';
import { CommandFactory } from 'nest-commander';
import { CliModule } from './cli.module.ts';

// Commander ends help, --version and usage errors (an unknown command, a missing argument) with an
// error carrying the exit code, having printed what it has to say already
const isCommanderExit = (error: Error): error is Error & { exitCode: number } => (
  error.name === 'CommanderError'
);

const fail = (error: Error) => {
  if (isCommanderExit(error)) {
    process.exit(error.exitCode);
  }
  else {
    console.error(error);
    process.exit(1);
  }
};

const main = async() => {
  await CommandFactory.run(CliModule, {
    logger:              ['warn', 'error'],
    errorHandler:        fail,
    serviceErrorHandler: fail,
  });
};

main();
