// Reading the citations inline in books' own text (see
// core/inline_citations.ts) through OpenRouter's Batch API (see
// lib/json_batches.ts: answers kept in `dir`, never asked again), the
// requests that fail (most, answers cut off at their limit) asked again in
// halves. Needs OPENROUTER_KEY.
import type { PlacedCitation } from '../core/footnote_extraction.ts';
import {
  citationExcerpts, excerptCitations, excerptMessages, excerptRequests, EXCERPTS_FORMAT, fullNamer, halves,
  type CitationProfile, type Excerpt, type ExcerptAnswer,
} from '../core/inline_citations.ts';
import type { Page } from '../types.ts';
import { DEFAULT_FOOTNOTES_MODEL, defaultReasoning } from './footnote_citations.ts';
import { answerInBatches, requestKey } from './json_batches.ts';
import { chatRequestBody } from './open_router.ts';

// A request's answer limit, thinking included
const MAX_TOKENS = 24000;

// How many times the requests that failed are asked again, in halves
const RETRY_ROUNDS = 2;

// (savedOnly: the answers saved before only, nothing sent: see
// answerInBatches)
export type InlineOptions = { dir: string, model?: string, dryRun?: boolean, savedOnly?: boolean };

// The citations in each book's pages' text, by the book's id, as its
// author's profile finds and reads them; with dryRun, none, the excerpts
// and requests only counted
export const extractInlineCitations = async(
  books: { id: string, pages: Pick<Page, 'pageNumber' | 'blocks'>[] }[], profile: CitationProfile,
  options: InlineOptions,
): Promise<Map<string, PlacedCitation[]>> => {
  const model    = options.model ?? DEFAULT_FOOTNOTES_MODEL;
  const fullName = fullNamer(profile.abbreviations);
  const ask      = (bookId: string, batch: Excerpt[]) => ({
    bookId,
    batch,
    body: chatRequestBody(excerptMessages(batch, profile), EXCERPTS_FORMAT, model, defaultReasoning(model), MAX_TOKENS),
  });
  let asks = books.flatMap((b) => excerptRequests(citationExcerpts(b.pages, profile)).map((batch) => ask(b.id, batch)));

  console.log(`${ asks.reduce((n, a) => n + a.batch.length, 0) } excerpts with citations, in ${ asks.length } requests`);
  const cited = new Map<string, PlacedCitation[]>();
  if (options.dryRun === true) {
    return cited;
  }

  for (let round = 0; round <= RETRY_ROUNDS && asks.length > 0; round++) {
    const answers = await answerInBatches<ExcerptAnswer>(asks.map((a) => a.body), {
      dir: options.dir, model, ...(options.savedOnly === true ? { savedOnly: true } : {}),
    });
    const failed  = asks.filter((a) => (answers.get(requestKey(a.body)) ?? null) === null);
    for (const a of asks) {
      const answer = answers.get(requestKey(a.body)) ?? null;
      cited.set(a.bookId, [
        ...(cited.get(a.bookId) ?? []),
        ...(answer === null ? [] : excerptCitations(a.bookId, a.batch, answer, fullName)),
      ]);
    }
    console.log(`round ${ round + 1 }: ${ failed.length } requests failed`
      + (round < RETRY_ROUNDS && failed.length > 0 ? ', asking again in halves' : ''));
    asks = round < RETRY_ROUNDS ? failed.flatMap((a) => halves(a.batch).map((h) => ask(a.bookId, h))) : [];
  }
  console.log(`${ [...cited.values()].flat().length } citations read`);
  return cited;
};
