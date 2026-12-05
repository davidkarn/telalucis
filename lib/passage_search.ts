// Searching the collection's passages for a question (see core/passage_search.ts): its embedding's
// nearest passages and those with its words, merged; the passages citing the pages of the best of
// these (their commentators); the best few dozen of all scored again by the reranker (when it can
// be reached; else they keep their merged order); and the places shared out among the voices.
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { DEFAULT_LIMITS, fused, searchResults, type SearchResult, type VoiceLimits } from '../core/passage_search.ts';
import { embeddingInput } from '../core/passages.ts';
import { PassageSearchQueries } from '../model/passage_search.ts';
import { embed } from './embeddings.ts';
import { rerank } from './reranker.ts';

export type SearchOptions = {
  // which lists to search: by meaning (unless false), by words, and citing the best found
  meaning?: boolean,
  words: boolean,
  cites: boolean,
  // score the best found again with the reranker: how many of them (0: none)
  rerank: number,
  limits: VoiceLimits,
  // when the embeddings server can't be reached, search by words alone (saying
  // so in meaningUnavailable) rather than failing
  meaningOptional?: boolean,
  // only the passages of these books
  bookIds?: string[],
};

export const DEFAULT_SEARCH: SearchOptions = { words: true, cites: true, rerank: 60, limits: DEFAULT_LIMITS };

// Candidates each search finds
const POOL = 100;
// The pages whose citing passages are looked for: those of the best found by meaning and words
const CITED_PAGES = 5;
// Citing passages looked for of each such page
const CITING_PER_PAGE = 15;

export type SearchReport = {
  results: SearchResult[],
  // what each step took, in milliseconds; whether the reranker was used, and if not why
  timings: Record<string, number>,
  reranked: boolean | string,
  // why it wasn't searched by meaning, when it wasn't (see meaningOptional)
  meaningUnavailable?: string,
  // the question's embedding, when it was searched by meaning
  embedding?: number[],
};

const timed = async<T>(timings: Record<string, number>, step: string, work: () => Promise<T>): Promise<T> => {
  const started = Date.now();
  const result  = await work();
  timings[step] = Date.now() - started;
  return result;
};

export const searchPassages = async(
  db: Kysely<Database>, question: string, options: SearchOptions = DEFAULT_SEARCH,
): Promise<SearchReport> => {
  const timings: Record<string, number> = {};

  const bookIds          = options.bookIds;
  const vector           = options.meaning === false
    ? new Error('not searched by meaning')
    : await timed(timings, 'embed', () => embed([question]).then(
    ([v]) => v!,
    (e: unknown) => {
      if (options.meaningOptional === true && options.words) {
        return new Error(`the embeddings server couldn't be reached: ${ e instanceof Error ? e.message : String(e) }`);
      }
      else {
        throw e;
      }
    },
  ));
  const [meaning, words] = await timed(timings, 'search', () => Promise.all([
    vector instanceof Error ? Promise.resolve([]) : PassageSearchQueries.findNearest(db, vector, POOL, bookIds),
    options.words ? PassageSearchQueries.findWithWords(db, question, POOL, bookIds) : Promise.resolve([]),
  ]));

  // the commentators on the pages the best found are on
  const found  = fused({ meaning, words });
  const pages  = [...new Map(found.map((c) => [`${ c.bookId }\u0000${ c.pageNumber }`, c])).values()].slice(0, CITED_PAGES);
  const citing = options.cites
    ? await timed(timings, 'cites', async() => (
      (await Promise.all(pages.map((p) => PassageSearchQueries.findCiting(db, p, CITING_PER_PAGE, bookIds)))).flat()
    ))
    : [];

  const candidates = fused({ meaning, words, cites: citing });
  const pool       = candidates.slice(0, Math.max(options.rerank, options.limits.limit));

  let scores: Map<string, number> | null = null;
  let reranked: boolean | string         = false;
  if (options.rerank > 0) {
    try {
      const toScore = pool.slice(0, options.rerank);
      const s       = await timed(timings, 'rerank', () => rerank(question, toScore.map((c) => embeddingInput(c, c))));
      scores        = new Map(toScore.map((c, i) => [c.passageId, s[i]!]));
      reranked      = true;
    }
    catch (e) {
      reranked = `not reranked: ${ e instanceof Error ? e.message : String(e) }`;
    }
  }

  return {
    results: searchResults(pool, scores, options.limits),
    timings,
    reranked,
    ...(vector instanceof Error && options.meaning !== false ? { meaningUnavailable: vector.message } : {}),
    ...(vector instanceof Error ? {} : { embedding: vector }),
  };
};
