// Import the Salmanticenses' Cursus Theologicus (see
// core/salmanticenses_works.ts) from surya's scans of Palmé's edition
// (correct the OCR first: correct-ocr --keep-forms), as a book with its
// pages as Palmé numbers them, placed by the running heads and headings
// (see core/salmanticenses_pages.ts); then the citations of others' books
// of it are linked to it (see core/salmanticenses_citations.ts).
//   npm run cli -- import-salmanticenses [--dir <folder>] [--dry-run] [--show] [--tome <n>]
// --dry-run: read the pages and places and report them, without saving.
// --show: list where each disputation and dubium begins (with --dry-run),
// and the heads not taken. --tome: of that tome only (with --dry-run).
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions, type AppAction, type AppActionStep } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { build_pages } from '../../core/book_pages.ts';
import { salmanticensesPages, type TomePages } from '../../core/salmanticenses_pages.ts';
import {
  SALMANTICENSES, SALMANTICENSES_DIR, SALMANTICENSES_WORK,
} from '../../core/salmanticenses_works.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { suryaBook } from '../../lib/ocr_correction.ts';
import type { SuryaPage } from '../../types.ts';

type Options = { dir?: string, dryRun?: boolean, show?: boolean, tome?: number };

const log = (...data: unknown[]): AppAction => ({ cmd: 'log', data });

@Command({
  name:        'import-salmanticenses',
  description: 'Import the Salmanticenses\' Cursus Theologicus (Palmé)',
})
export class ImportSalmanticensesCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dir <folder>', description: `the tomes' folder (${ SALMANTICENSES_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'read the pages and places and report them, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--show', description: 'list where each disputation and dubium begins (with --dry-run)' })
  parseShow(): boolean {
    return true;
  }

  @Option({ flags: '--tome <n>', description: 'read this tome only (with --dry-run)' })
  parseTome(value: string): number {
    return Number(value);
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const dir                = options.dir ?? SALMANTICENSES_DIR;
    const work               = SALMANTICENSES_WORK;
    const runs               = work.runs.filter((r) => options.tome === undefined || r.tome === options.tome);
    const tomes: TomePages[] = [];

    if (options.tome !== undefined && options.dryRun !== true) {
      throw new Error('--tome is only for a dry run: the book is all its tomes');
    }
    for (const run of runs) {
      const file      = path.join(dir, 'results', 'surya', run.results, 'results.json');
      const scans     = suryaBook(await fs.readFile(file, 'utf8')).pages as SuryaPage[];
      const { pages } = build_pages(scans.slice(run.firstScan - 1, run.lastScan));
      tomes.push({ tome: run.tome, treatise: run.treatise, pages });
    }

    const read     = salmanticensesPages(tomes);
    const palme    = read.places.filter((p) => p.edition !== null).length;
    const numbered = read.places.filter((p) => p.parts.some((x) => x.type === 'position')).length;
    console.log(`${ work.id }: ${ read.pages.length } pages, ${ read.places.length } places (${ palme } Palmé pages, `
      + `${ numbered } with paragraph numbers), ${ read.names.length } names, ${ read.doubtful.length } heads not taken`);

    if (options.dryRun === true) {
      if (options.show === true) {
        let last = '';
        for (const p of read.places.filter((x) => x.edition === null && !x.parts.some((y) => y.type === 'position'))) {
          const key = p.parts.map((x) => `${ x.type } ${ x.value }`).join(', ');
          if (p.parts.length >= 3 && key !== last) {
            console.log(`  ${ read.pages[p.pageNumber - 1]!.printedPageNumber }: ${ key }`);
            last = key;
          }
        }
        read.names.forEach((n) => console.log(`  name: ${ n.parts.map((x) => `${ x.type } ${ x.value }`).join(', ') }: ${ n.name }`));
        read.doubtful.forEach((d) => console.log(`  not taken: ${ d }`));
      }
    }
    else {
      await this.save(read);
      const from = await linkUnlinkedCitations(this.db, { fromBookIds: [work.id] });
      const to   = await linkUnlinkedCitations(this.db, { bookIds: [work.id] });
      console.log('its citations:', relinkSummary(from));
      console.log('citations of it:', relinkSummary(to));
    }
  }

  // Save the work: its book, pages, places and names
  private async save(read: ReturnType<typeof salmanticensesPages>): Promise<void> {
    const work    = SALMANTICENSES_WORK;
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
          params: [{ id: work.id, title: work.title, author: SALMANTICENSES, url: work.url, language: 'la' }, read.pages],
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
  }
}
