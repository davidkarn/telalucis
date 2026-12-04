// Import St. Alphonsus Liguori's works (see core/liguori_works.ts) from
// surya's scans of ../latin_pdfs/230_De_Ligorio_Alphonsus (correct the OCR
// first: correct-ocr --keep-forms), each a book stored by section rather
// than printed page (see core/liguori_sections.ts): its sections read from
// the runs of scans of whichever copy holds each part, placed by book,
// treatise, chapter, dubium and paragraph number, with the Scripture they
// cite in parentheses ("(Matth. V, 3)": see core/latin_scripture.ts) saved
// as their citations. Then the citations of others' books of them are
// linked to them, by book and number ("Theol. Mor. 3, n. 484": see
// core/liguori_citations.ts), and theirs of the Bible to it.
//   npm run cli -- import-liguori [workIds...] [--dir <folder>] [--dry-run] [--show]
//     [--citations | --citations-only] [--citations-model <model>] [--book <n>]
// workIds: the works (all when none are given; "liguori-" may be left off).
// --dry-run: read the sections and report them, without saving. --show:
// list every section (with --dry-run). --citations: read the citations in
// their text too (see core/liguori_excerpts.ts), through the Batch API, the
// answers kept in output/citation_batches/liguori; --citations-only: those
// only, their pages as saved before; --book: of the Theologia Moralis's book
// only (to try it). Needs OPENROUTER_KEY for the citations.
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions, type AppAction, type AppActionStep } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { scriptureCitations } from '../../core/latin_scripture.ts';
import {
  sectionLabel, sectionPages, sections, textBlocks, withoutRescans, type LiguoriScan, type Section,
} from '../../core/liguori_sections.ts';
import {
  LIGUORI, LIGUORI_DIR, LIGUORI_WORKS, liguoriVolume, type LiguoriWork,
} from '../../core/liguori_works.ts';
import type { PlacedCitation } from '../../core/footnote_extraction.ts';
import {
  citationExcerpts, excerptCitations, excerptMessages, excerptRequests, EXCERPTS_FORMAT, halves,
  type Excerpt, type ExcerptAnswer,
} from '../../core/liguori_excerpts.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { DEFAULT_FOOTNOTES_MODEL, defaultReasoning } from '../../lib/footnote_citations.ts';
import { answerInBatches, requestKey } from '../../lib/json_batches.ts';
import { chatRequestBody } from '../../lib/open_router.ts';
import { suryaBook } from '../../lib/ocr_correction.ts';

type Options = {
  dir?: string, dryRun?: boolean, show?: boolean, citations?: boolean, citationsOnly?: boolean,
  citationsModel?: string, book?: number,
};

// Where the answers of the citations' requests are kept (see answerInBatches)
const CITATIONS_DIR = 'output/citation_batches/liguori';

// A request's answer limit, thinking included
const EXCERPT_MAX_TOKENS = 24000;

// How many times the requests that failed are asked again, in halves
const RETRY_ROUNDS = 2;

const log = (...data: unknown[]): AppAction => ({ cmd: 'log', data });

// A section's paragraphs' numbers that don't follow on from the last
// section's (a heading or number misread): its label and the gap
const gaps = (all: Section[]): string[] => all.flatMap((s, i) => {
  const before = all.slice(0, i).reverse().find((p) => p.book === s.book && p.numbers.length > 0);
  const last   = before?.numbers.at(-1);
  const first  = s.numbers[0];
  return last === undefined || first === undefined || first === last + 1
    ? []
    : [`${ sectionLabel(s) }: n. ${ last } then ${ first }`];
});

@Command({
  name:        'import-liguori',
  arguments:   '[workIds...]',
  description: 'Import St. Alphonsus Liguori\'s works, each a book stored by section',
})
export class ImportLiguoriCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dir <folder>', description: `the volumes' folder (${ LIGUORI_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'read the sections and report them, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--show', description: 'list every section (with --dry-run)' })
  parseShow(): boolean {
    return true;
  }

  @Option({ flags: '--citations', description: 'read the citations in their text, through the Batch API' })
  parseCitations(): boolean {
    return true;
  }

  @Option({ flags: '--citations-only', description: 'read and save their citations only, their pages kept' })
  parseCitationsOnly(): boolean {
    return true;
  }

  @Option({ flags: '--citations-model <model>', description: `the model reading them (${ DEFAULT_FOOTNOTES_MODEL })` })
  parseCitationsModel(value: string): string {
    return value;
  }

  @Option({ flags: '--book <n>', description: 'read the citations of this book of the Theologia Moralis only' })
  parseBook(value: string): number {
    return Number(value);
  }

  async run(params: string[], options: Options = {}): Promise<void> {
    const dir     = options.dir ?? LIGUORI_DIR;
    const wanted  = new Set(params.map((p) => (p.startsWith('liguori-') ? p : `liguori-${ p }`)));
    const works   = LIGUORI_WORKS.filter((w) => wanted.size === 0 || wanted.has(w.id));
    const volumes = new Map<number, LiguoriScan[]>();
    const scansOf = async(volume: number) => {
      const file = path.join(dir, 'results', 'surya', liguoriVolume(volume), 'results.json');
      if (!volumes.has(volume)) {
        volumes.set(volume, suryaBook(await fs.readFile(file, 'utf8')).pages as LiguoriScan[]);
      }
      return volumes.get(volume)!;
    };

    const read: { work: LiguoriWork, all: Section[] }[] = [];
    for (const work of works) {
      const all = (await Promise.all(work.runs.map(async(run) => {
        const scans = (await scansOf(run.volume)).slice(run.firstScan - 1, run.lastScan)
          .map((page, i) => ({ scan: run.firstScan + i, page }));
        return sections(textBlocks(withoutRescans(scans)), run.from);
      }))).flat();
      const numbered = all.filter((s) => s.numbers.length > 0).length;

      console.log(`${ work.id }: ${ all.length } sections (${ numbered } with numbers read)`);
      for (const gap of gaps(all)) {
        console.log(`  gap: ${ gap }`);
      }
      if (options.dryRun === true && options.show === true) {
        for (const s of all) {
          const size = Math.round(s.blocks.reduce((n, b) => n + b.html.length, 0) / 1000);
          console.log(`  ${ String(size).padStart(4) }k  ${ sectionLabel(s, work.byBook) }  ${ s.title.slice(0, 60) }`);
        }
      }
      read.push({ work, all });
    }

    const cited = options.citations === true || options.citationsOnly === true
      ? await this.citations(read, options)
      : new Map<string, PlacedCitation[]>();
    const saved: string[] = [];

    if (options.dryRun !== true) {
      for (const { work, all } of read) {
        saved.push(await this.save(work, all, cited.get(work.id) ?? [], options.citationsOnly === true));
      }
    }

    if (saved.length > 0) {
      const from = await linkUnlinkedCitations(this.db, { fromBookIds: saved });
      const to   = await linkUnlinkedCitations(this.db, { bookIds: saved });
      console.log('their citations:', relinkSummary(from));
      console.log('citations of them:', relinkSummary(to));
    }
  }

  // The citations in each work's text (see core/liguori_excerpts.ts), asked
  // through the Batch API; with --book, of the Theologia Moralis's book only
  private async citations(
    read: { work: LiguoriWork, all: Section[] }[], options: Options,
  ): Promise<Map<string, PlacedCitation[]>> {
    const model = options.citationsModel ?? DEFAULT_FOOTNOTES_MODEL;
    const ask   = (work: LiguoriWork, batch: Excerpt[]) => ({
      work,
      batch,
      body: chatRequestBody(excerptMessages(batch), EXCERPTS_FORMAT, model, defaultReasoning(model), EXCERPT_MAX_TOKENS),
    });
    let asks = read.flatMap(({ work, all }) => {
      const { pages } = sectionPages(all, work.byBook);
      const inBook    = pages.filter((_, i) => options.book === undefined || all[i]!.book === options.book);
      return excerptRequests(citationExcerpts(inBook)).map((batch) => ask(work, batch));
    });

    console.log(`${ asks.reduce((n, a) => n + a.batch.length, 0) } excerpts with citations, in ${ asks.length } requests`);
    if (options.dryRun === true) {
      return new Map();
    }

    // each round's failures (most answers cut off at their limit) asked
    // again in halves
    const cited = new Map<string, PlacedCitation[]>();
    for (let round = 0; round <= RETRY_ROUNDS && asks.length > 0; round++) {
      const answers = await answerInBatches<ExcerptAnswer>(asks.map((a) => a.body), { dir: CITATIONS_DIR, model });
      const failed  = asks.filter((a) => (answers.get(requestKey(a.body)) ?? null) === null);
      for (const a of asks) {
        const answer = answers.get(requestKey(a.body)) ?? null;
        cited.set(a.work.id, [
          ...(cited.get(a.work.id) ?? []),
          ...(answer === null ? [] : excerptCitations(a.work.id, a.batch, answer)),
        ]);
      }
      console.log(`round ${ round + 1 }: ${ failed.length } requests failed`
        + (round < RETRY_ROUNDS && failed.length > 0 ? ', asking again in halves' : ''));
      asks = round < RETRY_ROUNDS ? failed.flatMap((a) => halves(a.batch).map((h) => ask(a.work, h))) : [];
    }
    console.log(`${ [...cited.values()].flat().length } citations read`);
    return cited;
  }

  // Save the work: its book, its sections as pages, their places and names,
  // and the Scripture they cite; its id
  // (citationsOnly: its citations only, its pages as saved before)
  private async save(
    work: LiguoriWork, all: Section[], cited: PlacedCitation[], citationsOnly: boolean,
  ): Promise<string> {
    const { pages, places, names } = sectionPages(all, work.byBook);
    const scripture = pages.flatMap((p) => p.blocks.flatMap((b, position) => (
      b.label === 'Text'
        ? scriptureCitations(work.id, p.pageNumber, b.html).map((citation) => ({
          pageNumber: p.pageNumber, position, citation,
        }))
        : []
    )));
    const ifSaved   = (step: AppAction): AppActionStep => (results) => (
      results['saveBook']?.success === true ? step : null
    );

    const citations = [...scripture, ...cited];

    if (citationsOnly) {
      await executeActions(this.db, [
        {
          id:   'saveCitations',
          cmd:  'modelAction',
          data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [work.id, citations] },
        },
        log(`  ${ work.id }: ${ scripture.length } of Scripture, ${ cited.length } read from its text`),
      ]);
      return work.id;
    }

    await executeActions(this.db, [
      {
        id:   'saveBook',
        cmd:  'modelAction',
        data: {
          model:  'Books',
          act:    'saveBook',
          params: [{ id: work.id, title: work.title, author: LIGUORI, url: null, language: 'la' }, pages],
        },
      },
      ifSaved({
        id:   'savePlaces',
        cmd:  'modelAction',
        data: { model: 'BookPagesToCitations', act: 'replacePageCitations', params: [work.id, places] },
      }),
      ifSaved({
        id:   'saveNames',
        cmd:  'modelAction',
        data: { model: 'BookPartNames', act: 'replacePartNames', params: [work.id, names] },
      }),
      ifSaved({
        id:   'saveCitations',
        cmd:  'modelAction',
        data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [work.id, citations] },
      }),
      (results) => log(results['saveBook']?.success === true
        ? `  ${ work.id }: ${ pages.length } sections, ${ places.length } places, ${ scripture.length } of Scripture, ${ cited.length } read from its text`
        : `  ${ work.id }: not saved: ${ results['saveBook']?.errorMessage }`),
    ]);

    return work.id;
  }
}
