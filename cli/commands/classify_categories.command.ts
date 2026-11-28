// Sort the authors, books and journals into the categories of the groups that
// apply to them, with an LLM, a batch a request (see
// core/category_classification.ts), skipping those classified in every group
// already. Categories given by hand are kept: a group where something has
// any is left as it is. What the model gives no answer for, or whose request
// fails, is left for the next run. --batch: through OpenRouter's Batch API,
// for about half the price (see lib/category_classification.ts); the API
// batches left waiting by a run stopped before are collected first. Needs
// OPENROUTER_KEY, or a local model ("local/<name>", see lib/open_router.ts).
//   npm run cli -- classify-categories [ids...] [--kind book] [--group Era,Genre]
//     [--limit 100] [--model anthropic/claude-sonnet-5.5] [--redo] [--dry-run]
//     [--batch [--batch-size 500]]
// ids: classify only these (of --kind, which they need).
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { CategoryMemberKind, Database } from '../../api/database.ts';
import { DEFAULT_CATEGORY_MODEL } from '../../core/category_classification.ts';
import {
  classifyInBatches, classifyOneByOne, collectPending, DEFAULT_BATCH_SIZE, pendingMemberIds,
} from '../../lib/category_classification.ts';
import { isLocalModel } from '../../lib/open_router.ts';
import { CategoryQueries } from '../../model/categories.ts';

const KINDS: CategoryMemberKind[] = ['author', 'book', 'journal'];

// Where --batch keeps the API batches it's waiting on
const BATCH_DIR = 'output/category_batches';

type Options = {
  kind?: CategoryMemberKind, group?: string[], limit?: number, model?: string, redo?: boolean,
  dryRun?: boolean, batch?: boolean, batchSize?: number,
};

@Command({
  name:        'classify-categories',
  arguments:   '[ids...]',
  description: 'Sort the authors, books and journals into categories, with an LLM',
})
export class ClassifyCategoriesCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '-k, --kind <kind>', description: 'author, book or journal (all when not given)' })
  parseKind(value: string): CategoryMemberKind {
    const kind = KINDS.find((k) => k === value);

    if (kind === undefined) {
      throw new Error('--kind must be author, book or journal');
    }
    else {
      return kind;
    }
  }

  @Option({ flags: '-g, --group <names>', description: 'only these groups, by name, comma-separated' })
  parseGroup(value: string): string[] {
    return value.split(',').map((name) => name.trim()).filter((name) => name.length > 0);
  }

  @Option({ flags: '-l, --limit <count>', description: 'classify at most this many of each kind' })
  parseLimit(value: string): number {
    const limit = Number(value);

    if (!Number.isInteger(limit) || limit < 1) {
      throw new Error('--limit must be a whole number, 1 or more');
    }
    else {
      return limit;
    }
  }

  @Option({ flags: '-m, --model <model>', description: `the model (${ DEFAULT_CATEGORY_MODEL })` })
  parseModel(value: string): string {
    return value;
  }

  @Option({ flags: '--redo', description: 'classify again those classified already' })
  parseRedo(): boolean {
    return true;
  }

  @Option({ flags: '--dry-run', description: 'show the categories without saving them' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--batch', description: "through OpenRouter's Batch API, for about half the price" })
  parseBatch(): boolean {
    return true;
  }

  @Option({
    flags: '--batch-size <n>', description: `with --batch, requests an API batch (${ DEFAULT_BATCH_SIZE })`,
  })
  parseBatchSize(value: string): number {
    const size = Number(value);

    if (!Number.isInteger(size) || size < 1) {
      throw new Error('--batch-size must be a whole number, 1 or more');
    }
    else {
      return size;
    }
  }

  async run(ids: string[], options: Options = {}): Promise<void> {
    const model = options.model ?? DEFAULT_CATEGORY_MODEL;

    if (ids.length > 0 && options.kind === undefined) {
      throw new Error('give --kind with ids');
    }
    else if (options.batch === true && isLocalModel(model)) {
      throw new Error(`a local model (${ model }) has no Batch API: classify without --batch`);
    }

    if (options.batch === true) {
      await collectPending(this.db, BATCH_DIR, options.dryRun === true);
    }

    for (const kind of options.kind === undefined ? KINDS : [options.kind]) {
      await this.classify(kind, ids, options);
    }
  }

  private async classify(kind: CategoryMemberKind, ids: string[], options: Options) {
    const model   = options.model ?? DEFAULT_CATEGORY_MODEL;
    const dryRun  = options.dryRun === true;
    const groups  = await CategoryQueries.findGroupsToClassify(this.db, kind, options.group);
    const waiting = options.batch === true ? pendingMemberIds(BATCH_DIR, kind) : new Set<string>();
    const pending = groups.length === 0 ? [] : (await CategoryQueries.findMembersToClassify(
      this.db, kind, groups.map((g) => g.id), {
        ...(ids.length > 0 ? { ids } : {}),
        ...(options.limit === undefined ? {} : { limit: options.limit }),
        redo: options.redo === true,
      },
    )).filter((id) => !waiting.has(id));
    const named   = groups.length > 0 ? groups.map((g) => g.name).join(', ') : 'no groups';

    console.log(`${ kind }s: ${ pending.length } to classify in ${ named }, with ${ model }`
      + (options.batch === true ? ' through the Batch API' : '')
      + (dryRun ? ' (dry run: nothing saved)' : ''));

    if (pending.length === 0) {
      return;
    }
    else if (options.batch === true) {
      await classifyInBatches(this.db, kind, pending, groups, {
        model, dryRun, dir: BATCH_DIR,
        ...(options.batchSize === undefined ? {} : { batchSize: options.batchSize }),
      });
    }
    else {
      await classifyOneByOne(this.db, kind, pending, groups, { model, dryRun });
    }
  }
}
