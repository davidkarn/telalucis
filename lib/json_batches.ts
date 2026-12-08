// Asking many chat requests through OpenRouter's Batch API (see
// lib/open_router_batches.ts), each answered as JSON, as
// lib/footnote_batch_extraction.ts asks for footnotes' citations, but of any
// requests: each answer kept in <dir>/answers.jsonl by a hash of its request,
// the API batches submitted and not yet collected in <dir>/pending.json, so a
// run stopped while waiting collects them when run again, and a request
// answered is never sent again. Needs OPENROUTER_KEY.
import { createHash } from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import { parseJsonResponse } from './open_router.ts';
import { awaitBatch, batchResults, submitBatch, type BatchResult } from './open_router_batches.ts';

const POLL_MS    = 30_000;
const BATCH_SIZE = 500;

type SavedAnswer = { key: string, result: unknown, error: string | null };
type Pending     = { id: string, keys: string[] };

// A request's key: a hash of its body
export const requestKey = (body: object): string => (
  createHash('sha256').update(JSON.stringify(body)).digest('hex').slice(0, 32)
);

const readLines = <T>(file: string): T[] => (
  fs.existsSync(file)
    ? fs.readFileSync(file, 'utf8').split('\n').filter((l) => l.trim().length > 0).map((l) => JSON.parse(l) as T)
    : []
);

const answerOf = (key: string, result: BatchResult | undefined, failure: string | null): SavedAnswer => {
  if (failure !== null) {
    return { key, result: null, error: failure };
  }
  else if (result?.response === null || result === undefined || result.response.status_code !== 200) {
    return { key, result: null, error: result?.error?.message ?? 'no answer' };
  }
  else {
    try {
      return { key, result: parseJsonResponse<unknown>(result.response.body), error: null };
    }
    catch (e) {
      return { key, result: null, error: (e as Error).message };
    }
  }
};

// How many times a batch whose submitting fails to connect (the server
// closing the connection: "fetch failed") is submitted again, and how long
// before each time, longer each time
const SUBMIT_RETRIES  = 3;
const SUBMIT_DELAY_MS = 10_000;

const submitting = async<T>(submit: () => Promise<T>, attempt = 1): Promise<T> => {
  try {
    return await submit();
  }
  catch (e) {
    if (!(e instanceof TypeError) || attempt > SUBMIT_RETRIES) {
      throw e;
    }
    else {
      console.warn(`submitting a batch failed (${ e.message }); trying again (${ attempt }/${ SUBMIT_RETRIES })`);
      await new Promise((resolve) => setTimeout(resolve, SUBMIT_DELAY_MS * attempt));
      return submitting(submit, attempt + 1);
    }
  }
};

// The answers to these request bodies (by their keys: see requestKey), those
// answered before read from `dir`, the others asked of `model` in API
// batches, each waited for; null for a request that failed. With
// savedOnly, nothing is sent nor collected: the answers saved before, null
// for the others (a request that failed was asked again in halves, whose
// answers are saved: see lib/inline_citations.ts)
export const answerInBatches = async<T>(
  bodies: object[], options: { dir: string, model: string, savedOnly?: boolean },
): Promise<Map<string, T | null>> => {
  const answersFile = path.join(options.dir, 'answers.jsonl');
  const pendingFile = path.join(options.dir, 'pending.json');
  const answers     = new Map(readLines<SavedAnswer>(answersFile).map((a) => [a.key, a]));
  let pending       = fs.existsSync(pendingFile) ? JSON.parse(fs.readFileSync(pendingFile, 'utf8')) as Pending[] : [];

  fs.mkdirSync(options.dir, { recursive: true });
  const savePending = () => fs.writeFileSync(pendingFile, JSON.stringify(pending, null, 2) + '\n');

  const collect = async(p: Pending) => {
    const batch   = await awaitBatch(p.id, POLL_MS, (b) => console.log(
      `  batch ${ b.id }: ${ b.status }, ${ b.request_counts.completed }/${ b.request_counts.total } done`,
    ));
    const results = batch.status === 'completed' ? await batchResults(p.id) : [];
    const byKey   = new Map(results.map((r) => [r.custom_id, r]));
    const failure = batch.status === 'completed' ? null : `batch ${ batch.status }`;
    const got     = p.keys.map((key) => answerOf(key, byKey.get(key), failure));

    fs.appendFileSync(answersFile, got.map((a) => JSON.stringify(a) + '\n').join(''));
    got.forEach((a) => answers.set(a.key, a));
    pending = pending.filter((q) => q.id !== p.id);
    savePending();
    console.log(`  batch ${ p.id }: ${ got.filter((a) => a.result !== null).length }/${ got.length } answered`);
  };

  for (const p of options.savedOnly === true ? [] : [...pending]) {
    console.log(`collecting batch ${ p.id }, submitted before`);
    await collect(p);
  }

  const asks   = [...new Map(bodies.map((body) => [requestKey(body), body])).entries()];
  const unasked = asks.filter(([key]) => answers.get(key)?.result == null);
  const todo    = options.savedOnly === true ? [] : unasked;
  const chunks  = Array.from({ length: Math.ceil(todo.length / BATCH_SIZE) }, (_, i) => (
    todo.slice(i * BATCH_SIZE, (i + 1) * BATCH_SIZE)
  ));

  if (options.savedOnly === true) {
    console.log(`${ asks.length } requests: ${ asks.length - unasked.length } answered before, `
      + `${ unasked.length } not (none sent)`);
  }
  else {
    console.log(`${ asks.length } requests: ${ asks.length - todo.length } answered before, `
      + `${ todo.length } to send in ${ chunks.length } batches to ${ options.model }`);
  }

  const sent: Pending[] = [];
  for (const chunk of chunks) {
    const batch = await submitting(() => submitBatch(options.model, chunk.map(([key, body]) => ({ custom_id: key, body }))));
    const p     = { id: batch.id, keys: chunk.map(([key]) => key) };
    pending.push(p);
    sent.push(p);
    savePending();
    console.log(`submitted batch ${ batch.id }: ${ chunk.length } requests (${ batch.status })`);
  }
  for (const p of sent) {
    await collect(p);
  }

  return new Map(asks.map(([key]) => [key, (answers.get(key)?.result ?? null) as T | null]));
};
