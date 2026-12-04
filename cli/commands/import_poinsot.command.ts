// Import John of St. Thomas's Cursus Theologicus and Cursus Philosophicus
// (see core/poinsot_works.ts) from surya's scans of Vivès's edition (correct
// the OCR first: correct-ocr --keep-forms), each a book with its pages as
// Vivès numbers them, placed by the running heads and headings (see
// core/poinsot_pages.ts); then the citations of others' books of them are
// linked to them (see core/poinsot_citations.ts).
//   npm run cli -- import-poinsot [workIds...] [--dir <folder>] [--dry-run] [--show]
//     [--citations-only [--citations-model <model>] [--tome <n>]]
// workIds: the works (all when none are given; "poinsot-" may be left off).
// --dry-run: read the pages and places and report them, without saving.
// --show: list where each place begins (with --dry-run), and the heads not
// taken. --citations-only: read and save the citations in their text (see
// core/poinsot_excerpts.ts) through the Batch API, their pages as saved
// before (with --dry-run, count the requests); --tome: of that tome only.
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions, type AppAction, type AppActionStep } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { build_pages } from '../../core/book_pages.ts';
import { poinsotPages, type TomePages } from '../../core/poinsot_pages.ts';
import { POINSOT, POINSOT_DIR, POINSOT_WORKS, type PoinsotWork } from '../../core/poinsot_works.ts';
import type { PlacedCitation } from '../../core/footnote_extraction.ts';
import { POINSOT_PROFILE } from '../../core/poinsot_excerpts.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { DEFAULT_FOOTNOTES_MODEL } from '../../lib/footnote_citations.ts';
import { extractInlineCitations } from '../../lib/inline_citations.ts';
import { suryaBook } from '../../lib/ocr_correction.ts';
import type { SuryaPage } from '../../types.ts';

type Options = {
  dir?: string, dryRun?: boolean, show?: boolean, citationsOnly?: boolean, citationsModel?: string, tome?: number,
};

// Where the answers of the citations' requests are kept (see answerInBatches)
const CITATIONS_DIR = 'output/citation_batches/poinsot';

const log = (...data: unknown[]): AppAction => ({ cmd: 'log', data });

const ROMAN_TOMES = ['', 'I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX'];

@Command({
  name:        'import-poinsot',
  arguments:   '[workIds...]',
  description: 'Import John of St. Thomas\'s Cursus Theologicus and Philosophicus (Vivès)',
})
export class ImportPoinsotCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dir <folder>', description: `the volumes' folder (${ POINSOT_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'read the pages and places and report them, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--show', description: 'list where each place begins, and the heads not taken (with --dry-run)' })
  parseShow(): boolean {
    return true;
  }

  @Option({ flags: '--citations-only', description: 'read and save the citations in their text, their pages kept' })
  parseCitationsOnly(): boolean {
    return true;
  }

  @Option({ flags: '--citations-model <model>', description: `the model reading them (${ DEFAULT_FOOTNOTES_MODEL })` })
  parseCitationsModel(value: string): string {
    return value;
  }

  @Option({ flags: '--tome <n>', description: 'read the citations of this tome of the work only (to try it)' })
  parseTome(value: string): number {
    return Number(value);
  }

  async run(params: string[], options: Options = {}): Promise<void> {
    const dir    = options.dir ?? POINSOT_DIR;
    const wanted = new Set(params.map((p) => (p.startsWith('poinsot-') ? p : `poinsot-${ p }`)));
    const works  = POINSOT_WORKS.filter((w) => wanted.size === 0 || wanted.has(w.id));
    const saved: string[] = [];

    for (const work of works) {
      const tomes: TomePages[] = [];
      for (const run of work.runs) {
        const file  = path.join(dir, 'results', 'surya', run.results, 'results.json');
        const scans = suryaBook(await fs.readFile(file, 'utf8')).pages as SuryaPage[];
        const { pages } = build_pages(scans.slice(run.firstScan - 1, run.lastScan));
        tomes.push({ tome: run.tome, pages, ...(run.part === undefined ? {} : { part: run.part }) });
      }

      const read     = poinsotPages(tomes, work.scheme);
      const vives    = read.places.filter((p) => p.edition !== null).length;
      const numbered = read.places.filter((p) => p.parts.some((x) => x.type === 'position')).length;
      console.log(`${ work.id }: ${ read.pages.length } pages, ${ read.places.length } places (${ vives } Vivès pages, `
        + `${ numbered } with paragraph numbers), ${ read.names.length } names, ${ read.doubtful.length } heads not taken`);

      if (options.dryRun === true && options.show === true) {
        let last = '';
        for (const p of read.places.filter((x) => x.edition === null && !x.parts.some((y) => y.type === 'position'))) {
          const key = p.parts.map((x) => `${ x.type } ${ x.value }`).join(', ');
          if (p.parts.length >= 3 && key !== last) {
            console.log(`  ${ read.pages[p.pageNumber - 1]!.printedPageNumber }: ${ key }`);
            last = key;
          }
        }
        read.doubtful.forEach((d) => console.log(`  not taken: ${ d }`));
      }
      if (options.citationsOnly === true) {
        // (the pages' labels begin with their tome: "VII, 744")
        const tome  = options.tome === undefined ? undefined : `${ ROMAN_TOMES[options.tome] }, `;
        const pages = read.pages.filter((p) => tome === undefined || p.printedPageNumber.startsWith(tome));
        const cited = await extractInlineCitations([{ id: work.id, pages }], POINSOT_PROFILE, {
          dir: CITATIONS_DIR,
          ...(options.citationsModel === undefined ? {} : { model: options.citationsModel }),
          ...(options.dryRun === true ? { dryRun: true } : {}),
        });
        if (options.dryRun !== true) {
          saved.push(await this.saveCitations(work, cited.get(work.id) ?? []));
        }
      }
      else if (options.dryRun !== true) {
        saved.push(await this.save(work, read));
      }
    }

    if (saved.length > 0) {
      const from = await linkUnlinkedCitations(this.db, { fromBookIds: saved });
      const to   = await linkUnlinkedCitations(this.db, { bookIds: saved });
      console.log('their citations:', relinkSummary(from));
      console.log('citations of them:', relinkSummary(to));
    }
  }

  // Save the citations read in the work's text, replacing its citations
  // before; its id
  private async saveCitations(work: PoinsotWork, cited: PlacedCitation[]): Promise<string> {
    await executeActions(this.db, [
      {
        id:   'saveCitations',
        cmd:  'modelAction',
        data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [work.id, cited] },
      },
      log(`  ${ work.id }: ${ cited.length } citations read from its text`),
    ]);
    return work.id;
  }

  // Save the work: its book, pages, places and names; its id
  private async save(work: PoinsotWork, read: ReturnType<typeof poinsotPages>): Promise<string> {
    const ifSaved = (step: AppAction): AppActionStep => (results) => (
      results['saveBook']?.success === true ? step : null
    );

    await executeActions(this.db, [
      {
        id:   'saveBook',
        cmd:  'modelAction',
        data: {
          model:  'Books',
          act:    'saveBook',
          params: [{ id: work.id, title: work.title, author: POINSOT, url: work.url, language: 'la' }, read.pages],
        },
      },
      ifSaved({
        id:   'savePlaces',
        cmd:  'modelAction',
        data: { model: 'BookPagesToCitations', act: 'replacePageCitations', params: [work.id, read.places] },
      }),
      ifSaved({
        id:   'saveNames',
        cmd:  'modelAction',
        data: { model: 'BookPartNames', act: 'replacePartNames', params: [work.id, read.names] },
      }),
      (results) => log(results['saveBook']?.success === true
        ? `  ${ work.id }: ${ read.pages.length } pages, ${ read.places.length } places, ${ read.names.length } names`
        : `  ${ work.id }: not saved: ${ results['saveBook']?.errorMessage }`),
    ]);

    return work.id;
  }
}
