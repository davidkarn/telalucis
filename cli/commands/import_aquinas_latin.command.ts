// Import the Latin of the works of Aquinas imported in English (see
// import-aquinas), from the Opera Omnia mirror's files giving the Latin
// beside the English (see core/aquinas_latin.ts), as each book's parallel
// text, its original: each Latin paragraph placed beside the English blocks
// it translates (see core/parallel_alignment.ts). Run it again after
// import-aquinas, which replaces the English pages: it replaces each work's
// Latin. A work whose Latin is found for fewer than MIN_FOUND of its rows is
// reported and left out, its two copies of the English being too unlike.
// The Summa Theologiae (summa-theologiae), imported in English by
// book_importers/summa_thml.ts, is one of the works, its Latin from the
// mirror's summa/ folder (see summaLatinFiles); run this again after that.
//   npm run cli -- import-aquinas-latin [--only <ids>] [--dir <folder>] [--dry-run]
import { Inject } from '@nestjs/common';
import fs from 'node:fs/promises';
import path from 'node:path';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { textOf } from '../../core/aquinas_html.ts';
import {
  latinFilePath, latinRows, MIRROR_LATIN, SUMMA_FOLDERS, summaLatinFiles,
} from '../../core/aquinas_latin.ts';
import { AQUINAS_WORKS } from '../../core/aquinas_works.ts';
import { alignRows, type ParallelRow } from '../../core/parallel_alignment.ts';
import { SUMMA_BOOK_ID } from '../../core/summa_thml.ts';
import { ParallelTextActions, ParallelTextQueries } from '../../model/parallel_texts.ts';

const DEFAULT_DIR = '../AquinasOperaOmnia';

// The share of a work's Latin rows that must be found among its English
// blocks for its Latin to be kept
const MIN_FOUND = 0.8;

type Options = { only?: string[], dir?: string, dryRun?: boolean };

// A work with its Latin in the mirror: its book, and the files with its Latin
// (relative to the Opera Omnia folder), in order
type LatinWork = { id: string, paths: string[] };

// The ids of the works with their Latin in the mirror
const WORK_IDS = [...AQUINAS_WORKS.map((w) => w.id), SUMMA_BOOK_ID];

@Command({
  name:        'import-aquinas-latin',
  description: 'Import the Latin beside the English works of Aquinas, from the Opera Omnia mirror',
})
export class ImportAquinasLatinCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--only <ids>', description: 'only these works, by id, comma-separated' })
  parseOnly(value: string): string[] {
    const ids     = value.split(',').map((id) => id.trim()).filter((id) => id.length > 0);
    const unknown = ids.filter((id) => !WORK_IDS.includes(id));

    if (unknown.length > 0) {
      throw new Error(`no such works: ${ unknown.join(', ') } (see core/aquinas_works.ts)`);
    }
    else {
      return ids;
    }
  }

  @Option({ flags: '--dir <folder>', description: `the Opera Omnia folder (${ DEFAULT_DIR })` })
  parseDir(value: string): string {
    return value;
  }

  @Option({ flags: '--dry-run', description: 'align and report, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const dir   = options.dir ?? DEFAULT_DIR;
    const works = (await latinWorks(dir)).filter((w) => !options.only || options.only.includes(w.id));
    let kept    = 0;

    for (const work of works) {
      const rows: ParallelRow[] = [];
      for (const file of work.paths) {
        const html = await fs.readFile(path.join(dir, file), 'utf8').catch(() => null);
        rows.push(...(html === null ? [] : latinRows(html)));
      }

      const blocks = (await ParallelTextQueries.findPrimaryBlocks(this.db, work.id))
        .map((b) => ({ ...b, text: textOf(b.html.replace(/<note>[\s\S]*?<\/note>/g, '')) }));
      const { placed, found } = alignRows(rows, blocks);
      const share             = rows.length > 0 ? found / rows.length : 0;
      const pages             = new Set(placed.map((p) => p.pageNumber)).size;
      const allPages          = new Set(blocks.map((b) => b.pageNumber)).size;
      const summary           = `${ work.id }: ${ found } of ${ rows.length } Latin rows found`
        + ` (${ Math.round(share * 100) }%), on ${ pages } of ${ allPages } pages`;

      if (rows.length === 0 || blocks.length === 0) {
        console.log(`${ work.id }: ${ rows.length === 0 ? 'no Latin in the mirror' : 'not imported in English' }`);
      }
      else if (share < MIN_FOUND) {
        console.log(`${ summary }: too few, left out`);
      }
      else if (options.dryRun) {
        console.log(summary);
      }
      else {
        await ParallelTextActions.replaceParallelText(this.db, { bookId: work.id, ...MIRROR_LATIN }, placed, 'en');
        kept++;
        console.log(`${ summary }: saved ${ placed.length } paragraphs`);
      }
    }

    console.log(options.dryRun ? 'dry run: nothing saved' : `saved the Latin of ${ kept } works`);
  }
}

// The works with their Latin in the mirror: those imported from it in
// English, and the Summa (see summaLatinFiles), its files those in its parts'
// folders (none when they aren't there)
const latinWorks = async(dir: string): Promise<LatinWork[]> => {
  const names = new Map(await Promise.all(SUMMA_FOLDERS.map(async(folder) => (
    [folder, await fs.readdir(path.join(dir, 'summa', folder)).catch(() => [])] as const
  ))));

  return [
    ...AQUINAS_WORKS.map((w) => ({ id: w.id, paths: w.files.map(latinFilePath) })),
    { id: SUMMA_BOOK_ID, paths: summaLatinFiles((folder) => names.get(folder) ?? []) },
  ];
};
