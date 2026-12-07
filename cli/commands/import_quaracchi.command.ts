// Import St. Bonaventure's works from the Quaracchi edition, OCR'd with surya
// (../latin_pdfs/221_Bonaventura; correct the OCR first: correct-ocr), or,
// with --edition borgnet, St. Albert's from Borgnet's (core/albert_works.ts:
// ../latin_pdfs/225_Albertus_Magnus, the notes in its margins dropped but the
// quaestiunculae's, see core/margin_notes.ts; read the notes surya missed
// first with ../ocr_margin_notes.py), each
// work a book of its own (core/quaracchi_works.ts): its pages numbered as the
// edition numbers them, how they're cited (for the Commentary on the
// Sentences, by distinction, part, article, question and doubt: see
// core/quaracchi_sentences.ts), and the citations in its footnotes, extracted
// by an LLM as process-ocred-books extracts a book's (one request at a time,
// or with --batch all the works' at once through OpenRouter's Batch API).
// Then the work's citations are linked to the books they cite (by title, by
// the Latin names of the Fathers' and Aristotle's works, the Bible's with
// their places), and other books' citations of it to it (see
// lib/citation_relinking.ts).
//   npm run cli -- import-quaracchi [workIds...] [--edition quaracchi|borgnet|bellarmine|scotus|suarez] [--dir <folder>]
//     [--dry-run] [--pages-only] [--reuse-answers] [--model <model>] [--examples] [--batch [--batch-size <n>]]
//     [--inline]
// workIds: the works (all when none are given). --dry-run: number the pages
// and read their places, reporting the running heads that disagree with
// them, without extracting or saving. --pages-only: save the pages and
// places, their footnotes' citations not extracted (to extract later, with
// --batch). --reuse-answers: save the pages and
// places again, their citations from the Batch API's answers saved before
// (sending nothing: see savedBatchAnswers), the OCR corrected since or not;
// a batch of pages none answers has none. (Saving a work's pages deletes
// the citations of its footnotes, which are its blocks'.) --inline: read
// the citations in the works' own text too, as the edition's profile finds
// them (Suárez's: core/suarez_excerpts.ts), through the Batch API (answers
// kept in INLINE_DIR, never asked again), saved with their footnotes'
// (with --pages-only, alone; with --dry-run, the requests counted). Needs
// OPENROUTER_KEY to extract.
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { ALBERT_DIR, ALBERT_WORKS } from '../../core/albert_works.ts';
import { BELLARMINE_DIR, BELLARMINE_WORKS } from '../../core/bellarmine_works.ts';
import { SCOTUS_DIR, SCOTUS_WORKS } from '../../core/scotus_works.ts';
import { SUAREZ_DIR, SUAREZ_WORKS } from '../../core/suarez_works.ts';
import { SUAREZ_PROFILE } from '../../core/suarez_excerpts.ts';
import type { CitationProfile } from '../../core/inline_citations.ts';
import type { PlacedCitation } from '../../core/footnote_extraction.ts';
import { footnoteBatches } from '../../core/footnote_batches.ts';
import { extractInlineCitations } from '../../lib/inline_citations.ts';
import { scotusSentencesPlaces } from '../../core/scotus_sentences.ts';
import { build_pages } from '../../core/book_pages.ts';
import { borgnetSentencesPlaces } from '../../core/borgnet_sentences.ts';
import { matchCitedBooks } from '../../core/cited_books.ts';
import type { ExtractedCitations } from '../../core/ocred_book_import.ts';
import { importQuaracchiWorkActions } from '../../core/quaracchi_import.ts';
import {
  numberQuaestiunculae, withNotesRead, withoutMarginBlocks, withoutMarginNotes, type NoteRead,
} from '../../core/margin_notes.ts';
import { divisionPlaces } from '../../core/quaracchi_divisions.ts';
import { sentencesPlaces, type SentencesPlaces } from '../../core/quaracchi_sentences.ts';
import { QUARACCHI_WORKS, withFootnotes, workPages, type QuaracchiWork } from '../../core/quaracchi_works.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { DEFAULT_BATCH_SIZE, extractInBatches, savedBatchAnswers } from '../../lib/footnote_batch_extraction.ts';
import {
  DEFAULT_FOOTNOTES_MODEL, extractFootnoteCitations, type ExtractionOptions,
} from '../../lib/footnote_citations.ts';
import { suryaBook } from '../../lib/ocr_correction.ts';
import { BookQueries } from '../../model/books.ts';
import { CitationExampleQueries } from '../../model/citation_examples.ts';
import { findCitationsInBook, linkCitations } from '../../model/incoming_citations.ts';
import { JournalQueries } from '../../model/journals.ts';
import { QueuedBookImportsQueries } from '../../model/queued_book_imports.ts';
import type { CitationPart } from '../../core/summa_thml.ts';
import type { Page, SuryaPage } from '../../types.ts';

const DEFAULT_DIR = '../latin_pdfs/221_Bonaventura';

// The editions' works and folders, and their pages as surya read them, made
// ready: Quaracchi's footnotes labelled (see withFootnotes); Borgnet's
// without the notes in their margins (with those surya missed, read with
// tesseract, in margin_notes.json beside results.json), the quaestiunculae's
// kept as headings (its footnotes as surya labels them: the paragraphs it
// read beginning with a footnote's number are of the text)
// (profile: how the citations in its works' own text are found and read,
// for --inline: see core/inline_citations.ts)
type Edition = {
  works: QuaracchiWork[],
  dir: string,
  scans: (scans: SuryaPage[], folder: string) => Promise<SuryaPage[]>,
  profile?: CitationProfile,
};

const EDITIONS: Record<string, Edition> = {
  quaracchi: { works: QUARACCHI_WORKS, dir: DEFAULT_DIR, scans: async(scans) => scans.map(withFootnotes) },
  borgnet:   {
    works: ALBERT_WORKS,
    dir:   ALBERT_DIR,
    scans: async(scans, folder) => {
      const read  = await fs.readFile(path.join(folder, 'margin_notes.json'), 'utf8').catch(() => '[]');
      const notes = JSON.parse(read) as NoteRead[];
      return numberQuaestiunculae(scans.map((s) => withoutMarginNotes(withNotesRead(s, notes))));
    },
  },
  // Bellarmine's, in the Naples edition, as surya read them
  bellarmine: { works: BELLARMINE_WORKS, dir: BELLARMINE_DIR, scans: async(scans) => scans },
  // Scotus's, in the Vivès edition, without the summaries in their margins
  scotus:     { works: SCOTUS_WORKS, dir: SCOTUS_DIR, scans: async(scans) => scans.map(withoutMarginBlocks) },
  // Suárez's, in the Vivès edition, as surya read them
  suarez:     { works: SUAREZ_WORKS, dir: SUAREZ_DIR, scans: async(scans) => scans, profile: SUAREZ_PROFILE },
};

// The name of a shorter work's prologue, in its contents
const PROLOGUE = [{ parts: [{ type: 'prologue', value: 1 }], name: 'Prologus' }];

// A work's places, and the names of its parts, with the parts before its
// divisions in each (a Summa's part)
const prefixed = (prefix: CitationPart[], places: SentencesPlaces): SentencesPlaces => ({
  ...places,
  rows:  places.rows.map((r) => ({ ...r, parts: [...prefix, ...r.parts] })),
  names: places.names.map((n) => ({ ...n, parts: [...prefix, ...n.parts] })),
});

// Where the works' batches of footnotes are kept while the Batch API answers,
// and the answers of the requests reading the citations in their text
const BATCH_DIR  = 'output/footnote_batches/quaracchi';
const INLINE_DIR = 'output/citation_batches/quaracchi';

type Options = {
  edition?: string, dir?: string, dryRun?: boolean, reuseAnswers?: boolean, model?: string, examples?: boolean,
  batch?: boolean, batchSize?: number, pagesOnly?: boolean, inline?: boolean,
};

// A work ready to save: its pages, places, and its scans as surya read them,
// numbered as its pages are (for extracting its footnotes' citations)
type Prepared = {
  work: QuaracchiWork,
  pages: Page[],
  places: SentencesPlaces,
  scans: SuryaPage[],
};

@Command({
  name:        'import-quaracchi',
  arguments:   '[workIds...]',
  description: 'Import St. Bonaventure\'s works from the Quaracchi edition (or St. Albert\'s from Borgnet\'s), each a book, with their footnotes\' citations',
})
export class ImportQuaracchiCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--edition <edition>', description: 'quaracchi (Bonaventure\'s, the default), borgnet (Albert\'s), bellarmine, scotus or suarez (Vivès)' })
  parseEdition(value: string): string {
    return value;
  }

  @Option({ flags: '--dir <folder>', description: `the volumes' folder (${ DEFAULT_DIR }, or ${ ALBERT_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'number the pages and read their places, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--pages-only', description: 'save the pages and places, extracting no citations (none asked of a model)' })
  parsePagesOnly(): boolean {
    return true;
  }

  @Option({ flags: '--reuse-answers', description: 'save the pages and places, their citations from the batch answers saved before' })
  parseReuseAnswers(): boolean {
    return true;
  }

  @Option({ flags: '--model <model>', description: `the model extracting citations (${ DEFAULT_FOOTNOTES_MODEL })` })
  parseModel(value: string): string {
    return value;
  }

  @Option({ flags: '--examples', description: 'show the model citations in the collection like each batch\'s' })
  parseExamples(): boolean {
    return true;
  }

  @Option({ flags: '--batch', description: 'extract through OpenRouter\'s Batch API, for about half the price' })
  parseBatch(): boolean {
    return true;
  }

  @Option({ flags: '--inline', description: 'read the citations in the works\' own text too (Suárez\'s), through the Batch API, saved with their footnotes\'' })
  parseInline(): boolean {
    return true;
  }

  @Option({ flags: '--batch-size <n>', description: `pages' footnotes per request with --batch (${ DEFAULT_BATCH_SIZE })` })
  parseBatchSize(value: string): number {
    return Number(value);
  }

  async run(workIds: string[], options: Options = {}): Promise<void> {
    const edition = EDITIONS[options.edition ?? 'quaracchi'];
    if (edition === undefined) {
      throw new Error(`No such edition: ${ options.edition } (${ Object.keys(EDITIONS).join(', ') })`);
    }
    const unknown = workIds.filter((id) => !edition.works.some((w) => w.id === id));
    if (unknown.length > 0) {
      throw new Error(`No such work: ${ unknown.join(', ') } (see core/quaracchi_works.ts, core/albert_works.ts)`);
    }

    const works    = edition.works.filter((w) => workIds.length === 0 || workIds.includes(w.id));
    const prepared = await this.prepare(works, options.dir ?? edition.dir, edition);

    for (const p of prepared) {
      const disagreements = p.places.disagreements;
      console.log(`${ p.work.id }: ${ p.pages.length } pages (${ p.pages[0]!.printedPageNumber }-`
        + `${ p.pages.at(-1)!.printedPageNumber }), ${ p.places.rows.length } places, `
        + `${ disagreements.length } running heads disagreeing`);
      disagreements.forEach((d) => console.log(`  p. ${ d.pageNumber }: "${ d.head }", read as ${ d.places }`));
    }

    if (options.inline === true && edition.profile === undefined) {
      throw new Error(`The ${ options.edition ?? 'quaracchi' } edition has no profile for the citations in its text`);
    }
    if (options.dryRun === true) {
      if (options.inline === true) {
        const batches = prepared.reduce((n, p) => n + footnoteBatches(p.scans).length, 0);
        console.log(`footnotes: ${ batches } batches of pages with citable footnotes`);
        await extractInlineCitations(
          prepared.map((p) => ({ id: p.work.id, pages: p.pages })), edition.profile!, { dir: INLINE_DIR, dryRun: true },
        );
      }
      return;
    }

    const how: ExtractionOptions = options.model === undefined ? {} : { model: options.model };
    if (options.examples === true) {
      how.examples = await CitationExampleQueries.findExampleIndex(this.db);
    }

    // the citations in the works' own text, read before their footnotes'
    // (both saved together: saving a work's citations replaces them all)
    const inline = options.inline === true
      ? await extractInlineCitations(prepared.map((p) => ({ id: p.work.id, pages: p.pages })), edition.profile!, {
        dir:       INLINE_DIR,
        ...(options.model === undefined ? {} : { model: options.model }),
        // (with --reuse-answers, the answers saved before only: none sent)
        savedOnly: options.reuseAnswers === true,
      })
      : null;
    const inlineOf = (id: string): PlacedCitation[] | null => (inline === null ? null : inline.get(id) ?? []);

    if (options.pagesOnly === true) {
      for (const p of prepared) {
        await this.save(p, null, inlineOf(p.work.id));
      }
    }
    else if (options.reuseAnswers === true) {
      const saved = savedBatchAnswers(
        prepared.map((p) => ({ bookId: p.work.id, pages: p.scans })), { ...how, dir: BATCH_DIR },
      );
      for (const p of prepared) {
        const unanswered = saved.unanswered(p.work.id);
        if (unanswered > 0) {
          console.log(`${ p.work.id }: ${ unanswered } batches of pages with no answer saved: no citations`);
        }
        await this.save(p, saved.citationsOf(p.work.id), inlineOf(p.work.id));
      }
    }
    else if (options.batch === true) {
      const extraction = await extractInBatches(
        prepared.map((p) => ({ bookId: p.work.id, pages: p.scans })),
        { ...how, dir: BATCH_DIR, ...(options.batchSize === undefined ? {} : { batchSize: options.batchSize }) },
      );
      for (const p of prepared) {
        await this.save(p, await extraction.citationsOf(p.work.id), inlineOf(p.work.id));
      }
    }
    else {
      for (const p of prepared) {
        console.log(`${ p.work.id }: extracting its footnotes' citations...`);
        await this.save(p, await extractFootnoteCitations(p.work.id, p.scans, how), inlineOf(p.work.id));
      }
    }
  }

  // The works' pages, places and scans, from their volumes' results
  private async prepare(works: QuaracchiWork[], dir: string, edition: Edition): Promise<Prepared[]> {
    const volumes = new Map<string, { pages: Page[], scans: SuryaPage[] }>();

    for (const results of new Set(works.flatMap((w) => w.scans.map((s) => s.results)))) {
      const folder = path.join(dir, 'results', 'surya', results);
      const read   = suryaBook(await fs.readFile(path.join(folder, 'results.json'), 'utf8')).pages as SuryaPage[];
      const scans  = await edition.scans(read, folder);
      volumes.set(results, { pages: build_pages(scans).pages, scans });
    }

    const pagesOf = new Map([...volumes].map(([results, v]) => [results, v.pages]));
    return works.map((work) => {
      const { pages, scanOf } = workPages(work, pagesOf);
      const scans             = pages.map((p) => {
        const { results, scan } = scanOf.get(p.pageNumber)!;
        const read              = volumes.get(results)!.scans.find((s) => s.page === scan)!;
        return { ...read, page: p.pageNumber };
      });
      const places = work.places.kind === 'sentences'
        ? sentencesPlaces(work.places.book, pages)
        : work.places.kind === 'borgnet-sentences'
          ? borgnetSentencesPlaces(work.places.book, pages)
          : work.places.kind === 'scotus-sentences'
            ? scotusSentencesPlaces({
              first: work.places.book, last: work.places.lastBook, distinctions: work.places.distinctions,
            }, pages)
            : work.places.kind === 'divisions'
            ? prefixed(work.places.prefix ?? [], {
              rows: divisionPlaces(work.places.levels, pages, work.places.options), names: PROLOGUE, disagreements: [],
            })
            : { rows: [], names: [], disagreements: [] };

      return { work, pages, places, scans };
    });
  }

  private async save(p: Prepared, extracted: ExtractedCitations | null, inline: PlacedCitation[] | null): Promise<void> {
    const results = await executeActions(this.db, importQuaracchiWorkActions(
      p.work, p.pages, p.places.rows, p.places.names, extracted, inline,
    ));

    if (results['saveBook']?.success === true) {
      const byTitle = await this.linkCitations(p.work.id);
      // its citations of works cited by their Latin names, and the Bible's
      const located = await linkUnlinkedCitations(this.db, { fromBookIds: [p.work.id] });
      console.log(`  ${ p.work.id }: linked ${ byTitle } of its citations by title, and `
        + `${ [...located.located, ...located.linked].reduce((n, l) => n + l.citations, 0) } more `
        + `with their places (${ located.unplaced } left, their places not read); `
        + relinkSummary(await linkUnlinkedCitations(this.db, { bookIds: [p.work.id] })));
    }
  }

  // Point the work's citations at the books in the collection they cite
  private async linkCitations(bookId: string): Promise<number> {
    const { referencing } = matchCitedBooks(
      await findCitationsInBook(this.db, bookId),
      await BookQueries.findOtherBookNames(this.db, bookId),
      await QueuedBookImportsQueries.findQueuedBookNames(this.db),
      (await JournalQueries.findArticleRefs(this.db)).filter((a) => a.id !== bookId),
    );

    return linkCitations(this.db, referencing);
  }
}
