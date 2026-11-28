// Sorting authors, books and journals into categories with an LLM (see
// core/category_classification.ts), a request at a time or through
// OpenRouter's Batch API (see lib/open_router_batches.ts), for about half the
// price and without waiting between requests. Used by
// cli/commands/classify_categories.command.ts. Needs OPENROUTER_KEY, or a
// local model for requests a request at a time.
//
// With the Batch API, the API batches submitted and not yet collected are kept
// in <dir>/pending.json, with the members each request asked about: a run
// stopped while waiting collects them when run again, before sending more.
// What's saved is the classifications themselves (category_classifications),
// so what's been answered isn't asked again; a request that failed leaves its
// members for the next run.
import fs from 'node:fs';
import path from 'node:path';
import { setTimeout } from 'node:timers/promises';
import type { Kysely } from 'kysely';
import { executeActions } from '../actions/app_actions.ts';
import type { CategoryMemberKind, Database } from '../api/database.ts';
import {
  classificationActions, classificationFormat, classificationPrompt, classificationRequest,
  classifiedResults, type GroupToClassify, type MemberToClassify,
} from '../core/category_classification.ts';
import { CategoryQueries } from '../model/categories.ts';
import { chunked } from './lib.ts';
import {
  chatRequestBody, isLocalModel, makeOpenRouterRequest, parseJsonResponse, type ORMessage,
} from './open_router.ts';
import {
  awaitBatch, batchResults, submitBatch, type BatchRequest, type BatchResult,
} from './open_router_batches.ts';

// How many a request: a book comes with its opening text, a journal with
// many titles, an author with few
export const REQUEST_SIZES: Record<CategoryMemberKind, number> = { author: 15, book: 8, journal: 4 };

// Requests an API batch
export const DEFAULT_BATCH_SIZE = 500;

// OpenRouter allows 20 requests a minute
const REQUEST_INTERVAL_MS = 3200;

// The answer limit: room for every group's notes for a whole request, and
// what OpenRouter estimates an API batch's cost from, to check the balance
const MAX_TOKENS = 16384;

// How often an API batch is asked about
const POLL_MS = 30_000;

export type ClassifyOptions = { model: string, dryRun: boolean };

const messagesFor = (
  kind: CategoryMemberKind, groups: GroupToClassify[], members: MemberToClassify[],
): ORMessage[] => [
  { role: 'system', content: classificationPrompt(kind, groups) },
  { role: 'user', content: classificationRequest(members) },
];

// Saves (or, in a dry run, only logs) what the model answered about the
// members: the classifications it gave, and those it left unanswered
const applyAnswer = async(
  db: Kysely<Database>, kind: CategoryMemberKind, memberIds: string[], groups: GroupToClassify[],
  answer: unknown, options: ClassifyOptions,
): Promise<void> => {
  const members                      = await CategoryQueries.findMembersDetails(db, kind, memberIds);
  const { classifications, missing } = classifiedResults(kind, members, groups, answer);
  const actions                      = classificationActions(
    members, groups, classifications, missing, options.model,
  );

  await executeActions(db, options.dryRun ? actions.filter((a) => a.cmd === 'log') : actions);
};

// Classifies the members, a request of REQUEST_SIZES at a time
export const classifyOneByOne = async(
  db: Kysely<Database>, kind: CategoryMemberKind, memberIds: string[], groups: GroupToClassify[],
  options: ClassifyOptions,
): Promise<void> => {
  const requests = chunked(memberIds, REQUEST_SIZES[kind]);
  const format   = classificationFormat(groups);

  for (const [i, ids] of requests.entries()) {
    try {
      const members  = await CategoryQueries.findMembersDetails(db, kind, ids);
      const response = await makeOpenRouterRequest(
        messagesFor(kind, groups, members), format, options.model, undefined, MAX_TOKENS,
      );

      await applyAnswer(db, kind, ids, groups, parseJsonResponse<unknown>(response), options);
    }
    catch (e) {
      console.error(`request ${ i + 1 } failed, ${ ids.length } ${ kind }s left for the next run: `
        + `${ (e as Error).message ?? String(e) }`);
    }

    if (i < requests.length - 1 && !isLocalModel(options.model)) {
      await setTimeout(REQUEST_INTERVAL_MS);
    }
  }
};

// An API batch submitted and not yet collected: what it asked about, each
// request's members by its custom_id
type Pending = {
  id: string, kind: CategoryMemberKind, groupIds: string[], model: string,
  requests: { key: string, memberIds: string[] }[],
};

const pendingFile = (dir: string) => path.join(dir, 'pending.json');

const readPending = (dir: string): Pending[] => (
  fs.existsSync(pendingFile(dir))
    ? JSON.parse(fs.readFileSync(pendingFile(dir), 'utf8')) as Pending[]
    : []
);

const writePending = (dir: string, pending: Pending[]) => {
  fs.mkdirSync(dir, { recursive: true });
  fs.writeFileSync(pendingFile(dir), JSON.stringify(pending, null, 2) + '\n');
};

// A request's answer in its result, or why there's none
const answerOf = (result: BatchResult | undefined): { answer: unknown } | { error: string } => {
  if (result === undefined) {
    return { error: 'no result for this request' };
  }
  else if (result.response === null || result.response.status_code !== 200) {
    const status = result.response?.status_code ?? 'unknown';

    return { error: result.error?.message ?? `status ${ status }` };
  }
  else {
    try {
      return { answer: parseJsonResponse<unknown>(result.response.body) };
    }
    catch (e) {
      return { error: (e as Error).message };
    }
  }
};

// Waits for an API batch, saves its answers, and takes it off the pending.
// The groups are read again: those removed since are left out.
const collect = async(
  db: Kysely<Database>, dir: string, p: Pending, dryRun: boolean,
): Promise<void> => {
  const batch   = await awaitBatch(p.id, POLL_MS, (b) => console.log(
    `  batch ${ b.id }: ${ b.status }, ${ b.request_counts.completed }/${ b.request_counts.total } done`
      + (b.request_counts.failed > 0 ? `, ${ b.request_counts.failed } failed` : ''),
  ));
  const results = batch.status === 'completed' ? await batchResults(p.id) : [];
  const byKey   = new Map(results.map((r) => [r.custom_id, r]));
  const groups  = (await CategoryQueries.findGroupsToClassify(db, p.kind))
    .filter((g) => p.groupIds.includes(g.id));
  let answered  = 0;

  for (const request of p.requests) {
    const got = batch.status === 'completed'
      ? answerOf(byKey.get(request.key))
      : { error: `batch ${ batch.status }${ batch.error?.message ? ': ' + batch.error.message : '' }` };

    if ('answer' in got) {
      answered++;
      await applyAnswer(db, p.kind, request.memberIds, groups, got.answer, { model: p.model, dryRun });
    }
    else {
      console.error(`  ${ request.memberIds.length } ${ p.kind }s left for the next run: ${ got.error }`);
    }
  }

  writePending(dir, readPending(dir).filter((q) => q.id !== p.id));
  console.log(`  batch ${ p.id }: ${ answered }/${ p.requests.length } requests answered`);
};

// Collects the API batches a run stopped before left waiting (see the top)
export const collectPending = async(
  db: Kysely<Database>, dir: string, dryRun: boolean,
): Promise<void> => {
  for (const p of readPending(dir)) {
    console.log(`collecting batch ${ p.id } of ${ p.kind }s, submitted before`);
    await collect(db, dir, p, dryRun);
  }
};

// The members waiting in API batches not yet collected, of `kind`
export const pendingMemberIds = (dir: string, kind: CategoryMemberKind): Set<string> => new Set(
  readPending(dir).filter((p) => p.kind === kind)
    .flatMap((p) => p.requests.flatMap((r) => r.memberIds)),
);

// Classifies the members through the Batch API: requests of REQUEST_SIZES,
// sent in API batches of batchSize, each waited for and its answers saved
export const classifyInBatches = async(
  db: Kysely<Database>, kind: CategoryMemberKind, memberIds: string[], groups: GroupToClassify[],
  options: ClassifyOptions & { dir: string, batchSize?: number },
): Promise<void> => {
  if (isLocalModel(options.model)) {
    throw new Error(`a local model (${ options.model }) has no Batch API: classify without --batch`);
  }

  const format = classificationFormat(groups);
  const chunks = chunked(chunked(memberIds, REQUEST_SIZES[kind]), options.batchSize ?? DEFAULT_BATCH_SIZE);
  const sent: Pending[] = [];

  for (const [b, chunk] of chunks.entries()) {
    const requests: BatchRequest[]   = [];
    const asked: Pending['requests'] = [];

    for (const [i, ids] of chunk.entries()) {
      const members = await CategoryQueries.findMembersDetails(db, kind, ids);
      const key     = `${ kind }-${ b }-${ i }`;

      requests.push({
        custom_id: key,
        body:      chatRequestBody(
          messagesFor(kind, groups, members), format, options.model, undefined, MAX_TOKENS,
        ),
      });
      asked.push({ key, memberIds: ids });
    }

    const batch = await submitBatch(options.model, requests);
    const p     = {
      id: batch.id, kind, groupIds: groups.map((g) => g.id), model: options.model, requests: asked,
    };

    writePending(options.dir, [...readPending(options.dir), p]);
    sent.push(p);
    console.log(`submitted batch ${ batch.id }: ${ requests.length } requests (${ batch.status })`);
  }

  for (const p of sent) {
    await collect(db, options.dir, p, options.dryRun);
  }
};
