// Import the Latin documents of the popes from Pius IX to Pius XI published
// by 1930 (in the public domain in the US) from vatican.va, each a book of its
// own by its pope (see core/vatican_documents.ts): its text in pages, its
// notes as footnotes, the Scripture its text cites in parentheses as its
// citations. The documents are found from the popes' Latin indexes; their
// pages are kept in --dir, so a run again fetches only those not fetched
// before. A page whose text isn't Latin, or has none, is reported and left
// out. Run again, it replaces each document's pages. Then the citations of
// the documents are pointed at them, and theirs at the books they cite (see
// lib/citation_relinking.ts).
//   npm run cli -- import-vatican-documents [popes...] [--dir <folder>] [--dry-run]
//     [--citations] [--citations-model <model>]
// popes: as vatican.va's addresses name them (leo-xiii); all when none given.
// --citations: instead, the documents saved before, read again from the pages
// kept (none fetched), have their footnotes' citations extracted through
// OpenRouter's Batch API (paid; kept in BATCH_DIR, so a run stopped while
// waiting picks up where it was), saved with the Scripture of their text, and
// linked. Needs OPENROUTER_KEY.
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import { setTimeout } from 'node:timers/promises';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions, type AppAction } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import {
  documentBookId, documentPages, documentPaths, documentTitle, footnoteScans, importDocumentActions,
  INDEX_FOLDERS, isLatinDocument, LAST_YEAR, pageCitationsPlaced, pageTitle, POPES, uniqueDocuments,
  vaticanDocument, VATICAN, type VaticanDocument,
} from '../../core/vatican_documents.ts';
import { placeCitations } from '../../core/footnote_extraction.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { extractInBatches } from '../../lib/footnote_batch_extraction.ts';
import type { Page } from '../../types.ts';

const DEFAULT_DIR = '../vatican_documents';

// Between requests to vatican.va
const REQUEST_INTERVAL_MS = 1000;

// An index's pages: .index.html, .index.2.html, ... up to this
const MAX_INDEX_PAGES = 12;

// Where the footnotes' batches are kept while the Batch API answers
const BATCH_DIR = 'output/footnote_batches/vatican';

type Options = { dir?: string, dryRun?: boolean, citations?: boolean, citationsModel?: string };

// A document as read from its page: its book's id and title and its pages,
// and why it's left out (null when it isn't)
type ReadDocument = {
  doc: VaticanDocument, id: string, title: string, pages: Page[], leftOut: string | null,
};

const log = (...data: unknown[]): AppAction => ({ cmd: 'log', data });

@Command({
  name:        'import-vatican-documents',
  arguments:   '[popes...]',
  description: 'Import the popes\' Latin documents to 1930 from vatican.va, each a book',
})
export class ImportVaticanDocumentsCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dir <folder>', description: `where the pages are kept (${ DEFAULT_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'fetch and read the documents, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--citations', description: "extract the saved documents' footnotes' citations (paid)" })
  parseCitations(): boolean {
    return true;
  }

  @Option({ flags: '--citations-model <model>', description: 'the model extracting the citations' })
  parseCitationsModel(value: string): string {
    return value;
  }

  async run(params: string[], options: Options = {}): Promise<void> {
    const unknown = params.filter((p) => POPES[p] === undefined);
    if (unknown.length > 0) {
      throw new Error(`no such popes: ${ unknown.join(', ') } (${ Object.keys(POPES).join(', ') })`);
    }

    const dir   = options.dir ?? DEFAULT_DIR;
    const popes = params.length > 0 ? params : Object.keys(POPES);
    const found = options.citations === true
      ? await this.keptDocuments(dir, popes)
      : (await Promise.all(popes.map((p) => this.documentsOf(p)))).flat();
    const docs  = uniqueDocuments(found).filter((d) => d.year <= LAST_YEAR);
    const read  = await this.readDocuments(dir, docs);

    console.log(`${ docs.length } documents to ${ LAST_YEAR } (${ found.length - docs.length } later or listed twice)`);
    read.filter((r) => r.leftOut !== null).forEach((r) => console.log(`  ${ r.doc.path }: ${ r.leftOut }, left out`));

    if (options.citations === true) {
      await this.saveCitations(read.filter((r) => r.leftOut === null), options);
    }
    else {
      await this.saveDocuments(read.filter((r) => r.leftOut === null), options);
    }
  }

  // The documents read from their pages (fetched when not kept), their ids
  // given in order, the same first words in the same year numbered after the
  // first (-2)
  private async readDocuments(dir: string, docs: VaticanDocument[]): Promise<ReadDocument[]> {
    const ids  = new Map<string, number>();
    const read: ReadDocument[] = [];

    for (const doc of docs) {
      const html  = await this.pageOf(dir, doc.path);
      const base  = documentBookId(doc);
      const n     = (ids.get(base) ?? 0) + 1;
      const id    = n === 1 ? base : `${ base }-${ n }`;
      const pages = html === null ? [] : documentPages(id, html);
      ids.set(base, n);

      read.push({
        doc, id, pages,
        title:   html === null ? '' : documentTitle(doc, pageTitle(html)),
        leftOut: pages.length === 0 ? 'no text' : isLatinDocument(pages) ? null : 'not Latin',
      });
    }

    return read;
  }

  // Save the documents' books, then link their citations and those of them
  private async saveDocuments(read: ReadDocument[], options: Options): Promise<void> {
    const saved: string[] = [];

    for (const { doc, id, title, pages } of read) {
      if (options.dryRun) {
        console.log(`  ${ id }: "${ title }" (${ doc.year }), ${ pages.length } pages, `
          + `${ pages.flatMap((p) => p.blocks).length } blocks`);
      }
      else {
        await executeActions(this.db, importDocumentActions({
          id, title, author: POPES[doc.pope]!, url: VATICAN + doc.path, year: doc.year,
        }, pages));
        saved.push(id);
        console.log(`  ${ id }: "${ title }" (${ doc.year }), ${ pages.length } pages`);
      }
    }

    if (options.dryRun) {
      console.log('dry run: nothing saved');
    }
    else if (saved.length > 0) {
      const from = await linkUnlinkedCitations(this.db, { fromBookIds: saved });
      const to   = await linkUnlinkedCitations(this.db, { bookIds: saved });
      console.log(`${ saved.length } documents saved; their citations: ${ relinkSummary(from) }`);
      console.log(`citations of them: ${ relinkSummary(to) }`);
    }
    else {
      console.log('no documents saved');
    }
  }

  // Save the documents' citations: their footnotes', extracted through the
  // Batch API, and the Scripture their text cites; then link them
  private async saveCitations(read: ReadDocument[], options: Options): Promise<void> {
    const withNotes = read.map((r) => ({ ...r, scans: footnoteScans(r.pages) })).filter((r) => r.scans.length > 0);
    console.log(`${ read.length } documents, ${ withNotes.length } with footnotes `
      + `(${ withNotes.reduce((n, r) => n + r.scans.length, 0) } pages)`);

    if (options.dryRun) {
      console.log('dry run: nothing asked or saved');
      return;
    }

    const extraction = await extractInBatches(
      withNotes.map((r) => ({ bookId: r.id, pages: r.scans })),
      { dir: BATCH_DIR, ...(options.citationsModel === undefined ? {} : { model: options.citationsModel }) },
    );

    for (const r of withNotes) {
      const extracted = await extraction.citationsOf(r.id);
      const notes     = placeCitations(r.pages, extracted.citations);
      const scripture = pageCitationsPlaced(r.pages);
      await executeActions(this.db, [
        ...extracted.failedPages.map((f) => log(`  ${ r.id }: page ${ f.page } failed: ${ f.error }`)),
        {
          id:   'saveCitations',
          cmd:  'modelAction',
          data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [r.id, [...notes.placed, ...scripture]] },
        },
        (results) => log(`  ${ r.id }: ${ notes.placed.length } footnotes' citations `
          + `(${ notes.unplaced.length } not placed), ${ scripture.length } of Scripture: `
          + `${ JSON.stringify(results['saveCitations']?.result ?? results['saveCitations']?.errorMessage) }`),
      ]);
    }

    const from = await linkUnlinkedCitations(this.db, { fromBookIds: withNotes.map((r) => r.id) });
    console.log(`their citations: ${ relinkSummary(from) }`);
  }

  // The documents whose pages are kept in the folder, of these popes
  private async keptDocuments(dir: string, popes: string[]): Promise<VaticanDocument[]> {
    const files = await fs.readdir(dir, { recursive: true }).catch(() => [] as string[]);

    return files
      .filter((f) => f.endsWith('.html') && popes.includes(f.split(path.sep)[0]!))
      .flatMap((f) => {
        const doc = vaticanDocument(`/content/${ f.split(path.sep).join('/') }`);
        return doc === null ? [] : [doc];
      });
  }

  // The pope's Latin documents, from his indexes: a folder's for each kind,
  // in pages, and his page in Latin (which lists Pius IX's)
  private async documentsOf(pope: string): Promise<VaticanDocument[]> {
    const paths = new Set<string>(documentPaths(await this.fetchText(`${ VATICAN }/content/${ pope }/la.html`) ?? ''));

    for (const folder of INDEX_FOLDERS) {
      for (let k = 1; k <= MAX_INDEX_PAGES; k++) {
        const html  = await this.fetchText(`${ VATICAN }/content/${ pope }/la/${ folder }.index${ k === 1 ? '' : `.${ k }` }.html`);
        const added = documentPaths(html ?? '').filter((p) => !paths.has(p));
        added.forEach((p) => paths.add(p));
        if (added.length === 0) {
          break;
        }
      }
    }

    return [...paths].flatMap((p) => {
      const doc = vaticanDocument(p);
      return doc === null ? [] : [doc];
    });
  }

  // A document's page, kept in the folder, fetched when it isn't; null when
  // it can't be
  private async pageOf(dir: string, docPath: string): Promise<string | null> {
    const file = path.join(dir, docPath.replace(/^\/content\//, ''));
    const kept = await fs.readFile(file, 'utf8').catch(() => null);

    if (kept !== null) {
      return kept;
    }
    else {
      const html = await this.fetchText(VATICAN + docPath);
      if (html !== null) {
        await fs.mkdir(path.dirname(file), { recursive: true });
        await fs.writeFile(file, html);
      }
      else {
        console.log(`  ${ docPath }: not fetched`);
      }
      return html;
    }
  }

  // A page's text, null when it isn't found; a request at a time, spaced
  private lastRequest = Promise.resolve();

  private fetchText(url: string): Promise<string | null> {
    const request = this.lastRequest.then(async() => {
      const response = await fetch(url, { headers: { 'User-Agent': 'Mozilla/5.0 (references importer)' } })
        .catch(() => null);
      await setTimeout(REQUEST_INTERVAL_MS);
      return response?.ok === true ? response.text() : null;
    });
    this.lastRequest = request.then(() => undefined, () => undefined);
    return request;
  }
}
