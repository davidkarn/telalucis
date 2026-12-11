// Import the volumes of Migne's Patrologia Latina OCR'd with surya
// (../patrologia_latina, PL_150.pdf, ...: results/surya/PL_150/results.json;
// correct the OCR first: correct-ocr), each work a book of its own in the
// collection "Patrologia Latina" (see core/patrologia_works.ts), by its
// author, its pages numbered by their columns, and cited by them with their
// volume and by its parts (books, chapters, letters, sermons). An LLM reads
// each volume's works and their authors, then their parts, from its tables
// of contents and running heads (see core/patrologia_contents.ts); its
// answers are kept in output/patrologia/PL_<volume>.json, so a volume is only
// sent once (and an answer can be corrected there), and the authors it named
// in the volumes before are given it to name them alike. Volumes are read in
// order: a work continued in the next volume is saved with it. Then the
// citations of the works in the collection by volume and column, and by
// title, are pointed at them (see lib/citation_relinking.ts).
//   npm run cli -- import-patrologia [volumes...] [--dir <folder>] [--dry-run]
//     [--model <model>] [--citations | --citations-only] [--citations-model <model>]
// volumes: their numbers (all OCR'd when none are given). --dry-run: read the
// works and report them, without saving (asking the LLM for volumes not asked
// before). --model: the model reading the contents (CONTENTS_MODEL).
// --citations: extract the citations in the works' footnotes too, as
// process-ocred-books does, with --citations-model (a local server's
// "local/<name>" or OpenRouter's). --citations-only: save the works'
// citations only, the pages saved before: their footnotes', extracted through
// OpenRouter's Batch API (kept in BATCH_DIR, so a run stopped while waiting
// picks up where it was), and the Scripture their text cites in parentheses
// (see core/latin_scripture.ts); then link them. Needs OPENROUTER_KEY for
// OpenRouter's.
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions, type AppAction, type AppActionStep } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { build_pages } from '../../core/book_pages.ts';
import { placeCitations, type PlacedCitation } from '../../core/footnote_extraction.ts';
import { scriptureCitations } from '../../core/latin_scripture.ts';
import type { ExtractedCitations } from '../../core/ocred_book_import.ts';
import { scanColumns } from '../../core/patrologia_columns.ts';
import {
  checkedDivisions, checkedEntries, DIVISIONS_FORMAT, DIVISIONS_PROMPT, ENTRIES_FORMAT, ENTRIES_PROMPT,
  volumeText, worksList, type ContentsDivision, type ContentsEntry,
} from '../../core/patrologia_contents.ts';
import {
  continuesWork, PATROLOGIA_LATINA, patrologiaWork, uniqueWorkId, volumeRuns, type PatrologiaVolume,
  type PatrologiaWork, type WorkPart,
} from '../../core/patrologia_works.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { extractInBatches } from '../../lib/footnote_batch_extraction.ts';
import { extractFootnoteCitations } from '../../lib/footnote_citations.ts';
import { makeOpenRouterRequest, parseJsonResponse } from '../../lib/open_router.ts';
import { suryaBook } from '../../lib/ocr_correction.ts';
import type { Page, SuryaPage } from '../../types.ts';

const DEFAULT_DIR = '../patrologia_latina';
const CACHE       = 'output/patrologia';
// The model reading the contents: it gives every part asked for, where
// others leave most out
const CONTENTS_MODEL = 'google/gemini-3.8-flash';
const MAX_TOKENS     = 64000;

type Options = {
  dir?: string, dryRun?: boolean, model?: string, citations?: boolean, citationsModel?: string,
  citationsOnly?: boolean,
};

// Where the footnotes' batches are kept while the Batch API answers
const BATCH_DIR = 'output/footnote_batches/patrologia';

// A work's citations to save: its pages (blocks to place footnotes' citations
// in), the scans of those with footnotes, and the Scripture its text cites
type Cited = { id: string, pages: Page[], footnoteScans: SuryaPage[], scripture: PlacedCitation[] };

// A volume's contents as asked for: its entries and their divisions
type Contents = { entries: ContentsEntry[], divisions: { work: number, divisions: ContentsDivision[] }[] };

const log = (...data: unknown[]): AppAction => ({ cmd: 'log', data });

// A work's citations to save (see Cited): its pages kept with their blocks'
// text only where they're needed
const citedIn = (work: PatrologiaWork): Cited => ({
  id:            work.id,
  pages:         work.pages.map((p) => (
    p.blocks.some((b) => b.label === 'Footnote') ? p : { ...p, blocks: [] }
  )),
  footnoteScans: work.scans.filter((s) => s.blocks.some((b) => b.label === 'Footnote')),
  scripture:     work.pages.flatMap((p) => p.blocks.flatMap((b, position) => (
    b.label === 'Text'
      ? scriptureCitations(work.id, p.pageNumber, b.html).map((citation) => ({
        pageNumber: p.pageNumber, position, citation,
      }))
      : []
  ))),
});

@Command({
  name:        'import-patrologia',
  arguments:   '[volumes...]',
  description: 'Import the Patrologia Latina\'s volumes, each work a book in the collection',
})
export class ImportPatrologiaCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dir <folder>', description: `the volumes' folder (${ DEFAULT_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'read the works and report them, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--model <model>', description: `the model reading the contents (${ CONTENTS_MODEL })` })
  parseModel(value: string): string {
    return value;
  }

  @Option({ flags: '--citations', description: 'extract the citations in the works\' footnotes too' })
  parseCitations(): boolean {
    return true;
  }

  @Option({ flags: '--citations-only', description: 'save the works\' citations only: their footnotes\' (through the Batch API) and the Scripture their text cites' })
  parseCitationsOnly(): boolean {
    return true;
  }

  @Option({ flags: '--citations-model <model>', description: 'the model extracting citations' })
  parseCitationsModel(value: string): string {
    return value;
  }

  async run(volumeArgs: string[], options: Options = {}): Promise<void> {
    const dir     = options.dir ?? DEFAULT_DIR;
    const read    = await this.ocrdVolumes(dir);
    const wanted  = volumeArgs.map(Number);
    const volumes = read.filter((v) => wanted.length === 0 || wanted.includes(v));
    const missing = wanted.filter((v) => !read.includes(v));

    if (missing.length > 0) {
      throw new Error(`Not OCR'd: ${ missing.join(', ') } (OCR'd: ${ read.join(', ') })`);
    }

    const saved: string[] = [];
    const cited: Cited[]  = [];
    // the works' ids so far, so none is given another's (see uniqueWorkId)
    const ids               = new Set<string>();
    let pending: WorkPart[] = [];
    const finish            = async(parts: WorkPart[]) => {
      if (parts.length > 0) {
        const made = patrologiaWork(parts);
        const work = { ...made, id: uniqueWorkId(made.id, ids) };
        ids.add(work.id);
        if (options.citationsOnly === true) {
          cited.push(citedIn(work));
        }
        else {
          this.report(work);
          if (options.dryRun !== true) {
            saved.push(await this.save(work, options));
          }
        }
      }
    };

    for (const number of volumes) {
      const volume = await this.readVolume(dir, number, options);
      const runs   = volumeRuns(volume);
      console.log(`PL ${ number }: ${ volume.scans.length } scans, ${ runs.length } works`);

      for (const [i, run] of runs.entries()) {
        const last = pending.at(-1);
        if (last !== undefined && continuesWork(last, volume, i)) {
          console.log(`  continues "${ last.run.entry.title }" (PL ${ last.v.volume })`);
          pending.push({ v: volume, run });
        }
        else {
          await finish(pending);
          pending = [{ v: volume, run }];
        }
      }
    }
    await finish(pending);

    if (options.citationsOnly === true) {
      await this.saveCitations(cited, options);
    }
    else if (saved.length > 0) {
      // the citations of the works, and others' citations of them
      const from = await linkUnlinkedCitations(this.db, { fromBookIds: saved });
      const to   = await linkUnlinkedCitations(this.db, { bookIds: saved });
      console.log(`${ saved.length } works saved; their citations: ${ relinkSummary(from) }`);
      console.log(`citations of them: ${ relinkSummary(to) }`);
    }
  }

  // Save the works' citations: their footnotes' extracted through the Batch
  // API, and the Scripture their text cites; then link them
  private async saveCitations(cited: Cited[], options: Options): Promise<void> {
    const withFootnotes = cited.filter((c) => c.footnoteScans.length > 0);
    console.log(`${ cited.length } works, ${ withFootnotes.length } with footnotes `
      + `(${ withFootnotes.reduce((n, c) => n + c.footnoteScans.length, 0) } pages); `
      + `${ cited.reduce((n, c) => n + c.scripture.length, 0) } citations of Scripture in their text`);
    const extraction = await extractInBatches(
      withFootnotes.map((c) => ({ bookId: c.id, pages: c.footnoteScans })),
      { dir: BATCH_DIR, ...(options.citationsModel === undefined ? {} : { model: options.citationsModel }) },
    );

    for (const c of cited) {
      const footnotes = c.footnoteScans.length > 0
        ? placeCitations(c.pages, (await extraction.citationsOf(c.id)).citations)
        : { placed: [], unplaced: [] };
      const placed    = [...footnotes.placed, ...c.scripture];
      await executeActions(this.db, [{
        id:   'saveCitations',
        cmd:  'modelAction',
        data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [c.id, placed] },
      }, (results) => log(`  ${ c.id }: ${ footnotes.placed.length } footnotes' citations, `
        + `${ c.scripture.length } of Scripture: ${ JSON.stringify(results['saveCitations']?.result ?? results['saveCitations']?.errorMessage) }`)]);
    }

    const ids  = cited.map((c) => c.id);
    const from = await linkUnlinkedCitations(this.db, { fromBookIds: ids });
    console.log(`their citations: ${ relinkSummary(from) }`);
  }

  // The volumes OCR'd, by number, in order
  private async ocrdVolumes(dir: string): Promise<number[]> {
    const folders = await fs.readdir(path.join(dir, 'results', 'surya')).catch(() => []);
    const done    = await Promise.all(folders.filter((f) => /^PL_\d+$/.test(f)).map(async(f) => {
      const size = await fs.stat(path.join(dir, 'results', 'surya', f, 'results.json'))
        .then((s) => s.size, () => 0);
      return size > 0 ? [Number(f.slice(3))] : [];
    }));
    return done.flat().sort((a, b) => a - b);
  }

  // A volume's scans, pages, columns and contents
  private async readVolume(dir: string, volume: number, options: Options): Promise<PatrologiaVolume> {
    const file    = path.join(dir, 'results', 'surya', `PL_${ volume }`, 'results.json');
    const scans   = suryaBook(await fs.readFile(file, 'utf8')).pages as SuryaPage[];
    const columns = scanColumns(scans);
    const pages   = build_pages(scans).pages;
    const asked   = await this.contentsOf(volume, scans, columns, options.model ?? CONTENTS_MODEL);
    const entries = checkedEntries(asked.entries, columns);
    const parts   = checkedDivisions(entries.entries, asked.divisions);

    [...entries.problems, ...parts.problems].forEach((p) => console.log(`  PL ${ volume }: ${ p }`));
    return { volume, scans, pages, columns, entries: entries.entries, divisions: parts.divisions };
  }

  // A volume's contents: the LLM's answers (see core/patrologia_contents.ts),
  // kept in CACHE
  private async contentsOf(
    volume: number, scans: SuryaPage[], columns: (number | undefined)[], model: string,
  ): Promise<Contents> {
    const file   = path.join(CACHE, `PL_${ volume }.json`);
    const cached = await fs.readFile(file, 'utf8').then((s) => JSON.parse(s) as Contents, () => null);

    if (cached !== null) {
      return cached;
    }
    else {
      const text    = volumeText(scans, columns);
      const known   = await this.authorsNamed(volume);
      const authors = known.length === 0
        ? ''
        : `\n\nAUTHORS NAMED BEFORE (name them alike):\n${ known.join('\n') }`;
      console.log(`  PL ${ volume }: asking ${ model } for its works...`);
      const entries = parseJsonResponse<{ entries: ContentsEntry[] }>(await makeOpenRouterRequest([
        { role: 'system', content: ENTRIES_PROMPT },
        { role: 'user', content: text + authors },
      ], ENTRIES_FORMAT, model, { effort: 'low' }, MAX_TOKENS)).entries;
      console.log(`  PL ${ volume }: ${ entries.length } entries; asking for their parts...`);
      const works     = worksList(checkedEntries(entries, columns).entries);
      const divisions = await this.divisionsOf(text, works, model).catch(async(e: unknown) => {
        if (e instanceof SyntaxError && e.message.includes('cut off')) {
          // too many parts for one answer: each work's asked for alone
          console.log(`  PL ${ volume }: too many parts for one answer; asking work by work...`);
          const each = [];
          for (let work = 1; work <= entries.length; work++) {
            each.push(...await this.divisionsOf(text, works, model, work));
          }
          return each;
        }
        else {
          throw e;
        }
      });

      await fs.mkdir(CACHE, { recursive: true });
      await fs.writeFile(file, JSON.stringify({ entries, divisions }, null, 1));
      return { entries, divisions };
    }
  }

  // The parts of the works listed (see worksList), or of one of them only
  private async divisionsOf(
    text: string, works: string, model: string, only?: number,
  ): Promise<Contents['divisions']> {
    const asked  = only === undefined ? '' : `\n\nGive the parts of work ${ only } only.`;
    const answer = parseJsonResponse<{ works: Contents['divisions'] }>(await makeOpenRouterRequest([
      { role: 'system', content: DIVISIONS_PROMPT },
      { role: 'user', content: `${ text }\n\n${ works }${ asked }` },
    ], DIVISIONS_FORMAT, model, { effort: 'low' }, MAX_TOKENS)).works;

    return only === undefined ? answer : answer.filter((w) => w.work === only);
  }

  // The authors the answers kept for the volumes before this one name
  private async authorsNamed(volume: number): Promise<string[]> {
    const files   = await fs.readdir(CACHE).catch(() => []);
    const answers = await Promise.all(files
      .filter((f) => /^PL_\d+\.json$/.test(f) && Number(f.slice(3, -5)) < volume)
      .map((f) => fs.readFile(path.join(CACHE, f), 'utf8').then((s) => JSON.parse(s) as Contents)));
    return [...new Set(answers.flatMap((a) => a.entries.map((e) => e.author)))].sort();
  }

  private report(work: PatrologiaWork) {
    const volumes = work.firstVolume === work.lastVolume ? `${ work.firstVolume }` : `${ work.firstVolume }-${ work.lastVolume }`;
    console.log(`  ${ work.id }: "${ work.title }" (${ work.author }), PL ${ volumes }, `
      + `${ work.pages.length } pages (${ work.pages[0]?.printedPageNumber }...${ work.pages.at(-1)?.printedPageNumber }), `
      + `${ work.names.length } parts`);
  }

  // Save the work: its book, pages, places, parts' names, its place in the
  // collection, and its footnotes' citations when asked for; its id
  private async save(work: PatrologiaWork, options: Options): Promise<string> {
    const extracted: ExtractedCitations | null = options.citations === true
      ? await extractFootnoteCitations(work.id, work.scans, options.citationsModel === undefined
        ? {}
        : { model: options.citationsModel })
      : null;
    const { placed }                           = extracted === null ? { placed: [] } : placeCitations(work.pages, extracted.citations);
    const ifSaved                              = (step: AppAction): AppActionStep => (results) => (
      results['saveBook']?.success === true ? step : null
    );

    await executeActions(this.db, [
      ...(extracted?.failedPages ?? []).map((f) => log(`${ work.id }: page ${ f.page } failed: ${ f.error }`)),
      {
        id:   'saveBook',
        cmd:  'modelAction',
        data: {
          model:  'Books',
          act:    'saveBook',
          params: [{ id: work.id, title: work.title, author: work.author, url: null, language: 'la' }, work.pages],
        },
      },
      ifSaved({
        id:   'savePlaces',
        cmd:  'modelAction',
        data: { model: 'BookPagesToCitations', act: 'replacePageCitations', params: [work.id, work.places] },
      }),
      ifSaved({
        id:   'saveNames',
        cmd:  'modelAction',
        data: { model: 'BookPartNames', act: 'replacePartNames', params: [work.id, work.names] },
      }),
      ifSaved({
        id:   'saveCollection',
        cmd:  'modelAction',
        data: {
          model:  'Collections',
          act:    'setBookCollection',
          params: [work.id, PATROLOGIA_LATINA, work.firstVolume, work.lastVolume],
        },
      }),
      ...(extracted === null ? [] : [ifSaved({
        id:   'saveCitations',
        cmd:  'modelAction',
        data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [work.id, placed] },
      })]),
      (results) => (results['saveBook']?.success === true
        ? null
        : log(`  ${ work.id }: not saved: ${ results['saveBook']?.errorMessage }`)),
    ]);

    return work.id;
  }
}
