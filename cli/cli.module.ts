import { Module } from '@nestjs/common';
import { DatabaseModule } from '../api/database.module.ts';
import { CheckCopyrightCommand } from './commands/check_copyright.command.ts';
import { ConsolidateFootnoteInsightsCommand } from './commands/consolidate_footnote_insights.command.ts';
import { FindAndQueueCitedBooksCommand } from './commands/find_and_queue_cited_books.command.ts';
import { OcrQueuedBooksCommand } from './commands/ocr_queued_books.command.ts';
import { BuildBookLayoutsCommand } from './commands/build_book_layouts.command.ts';
import { BuildCitationsBookPagesCommand } from './commands/build_citations_book_pages.command.ts';
import { ProcessOcredBooksCommand } from './commands/process_ocred_books.command.ts';
import { SaveCoverCommand } from './commands/save_cover.command.ts';
import { ReplCommand } from './commands/repl.command.ts';
import { FillSourceSnippetsCommand } from './commands/fill_source_snippets.command.ts';
import { ImportAquinasCommand } from './commands/import_aquinas.command.ts';
import { ImportJournalIssuesCommand } from './commands/import_journal_issues.command.ts';
import { ShareArticlePagesCommand } from './commands/share_article_pages.command.ts';
import { RelinkCitationsCommand } from './commands/relink_citations.command.ts';
import { IndexPassagesCommand } from './commands/index_passages.command.ts';
import { EbookWorkerCommand } from './commands/ebook_worker.command.ts';
import { SearchPassagesCommand } from './commands/search_passages.command.ts';
import { ExportFootnoteTrainingCommand } from './commands/export_footnote_training.command.ts';
import { MakeFootnoteEvalSetCommand } from './commands/make_footnote_eval_set.command.ts';
import { EvalFootnotesCommand } from './commands/eval_footnotes.command.ts';
import { RelabelFootnoteTrainingCommand } from './commands/relabel_footnote_training.command.ts';
import { ApplyRelabelledCitationsCommand } from './commands/apply_relabelled_citations.command.ts';
import { SeedCategoriesCommand } from './commands/seed_categories.command.ts';
import { ClassifyCategoriesCommand } from './commands/classify_categories.command.ts';
import { PageViewsCommand } from './commands/page_views.command.ts';
import { CorrectOcrCommand } from './commands/correct_ocr.command.ts';
import { ImportQuaracchiCommand } from './commands/import_quaracchi.command.ts';
import { ImportPatrologiaCommand } from './commands/import_patrologia.command.ts';
import { ImportLiguoriCommand } from './commands/import_liguori.command.ts';
import { ImportPoinsotCommand } from './commands/import_poinsot.command.ts';
import { ImportSalmanticensesCommand } from './commands/import_salmanticenses.command.ts';
import { SyncBooksCommand } from './commands/sync_books.command.ts';
import { QueueNotedBooksCommand } from './commands/queue_noted_books.command.ts';
import { FillPublicationYearsCommand } from './commands/fill_publication_years.command.ts';
import { CheckCopyrightRecordsCommand } from './commands/check_copyright_records.command.ts';
import { PlaceDecretumCommand } from './commands/place_decretum.command.ts';
import { ImportAquinasLatinCommand } from './commands/import_aquinas_latin.command.ts';
import { ImportAugustineLatinCommand } from './commands/import_augustine_latin.command.ts';
import { ImportVaticanDocumentsCommand } from './commands/import_vatican_documents.command.ts';
import { ImportLatinDictionaryCommand } from './commands/import_latin_dictionary.command.ts';
import { DetectBookLanguagesCommand } from './commands/detect_book_languages.command.ts';

// The commands of cli/main.ts, sharing the API's database connection
@Module({
  imports:   [DatabaseModule],
  providers: [
    OcrQueuedBooksCommand,
    BuildCitationsBookPagesCommand,
    BuildBookLayoutsCommand,
    ProcessOcredBooksCommand,
    FindAndQueueCitedBooksCommand,
    ConsolidateFootnoteInsightsCommand,
    SaveCoverCommand,
    CheckCopyrightCommand,
    FillSourceSnippetsCommand,
    ImportAquinasCommand,
    ImportJournalIssuesCommand,
    ShareArticlePagesCommand,
    RelinkCitationsCommand,
    IndexPassagesCommand,
    EbookWorkerCommand,
    SearchPassagesCommand,
    ExportFootnoteTrainingCommand,
    MakeFootnoteEvalSetCommand,
    EvalFootnotesCommand,
    RelabelFootnoteTrainingCommand,
    ApplyRelabelledCitationsCommand,
    SeedCategoriesCommand,
    ClassifyCategoriesCommand,
    PageViewsCommand,
    CorrectOcrCommand,
    ImportQuaracchiCommand,
    ImportPatrologiaCommand,
    ImportLiguoriCommand,
    ImportPoinsotCommand,
    ImportSalmanticensesCommand,
    SyncBooksCommand,
    QueueNotedBooksCommand,
    FillPublicationYearsCommand,
    CheckCopyrightRecordsCommand,
    PlaceDecretumCommand,
    ImportAquinasLatinCommand,
    ImportAugustineLatinCommand,
    ImportVaticanDocumentsCommand,
    ImportLatinDictionaryCommand,
    DetectBookLanguagesCommand,
    ReplCommand,
  ],
})
export class CliModule {}
