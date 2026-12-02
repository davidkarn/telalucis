// Extracting footnotes' citations several pages at a time: most pages have
// only a few short footnotes, so the prompt (its instructions, see
// footnotesPrompt) is most of each request; given the footnotes of
// several pages at once, the model reads them for a fraction of the cost, and
// can resolve an "Ibid." on one page from the page before. Pages whose
// footnotes can cite nothing are left out. Pure functions;
// lib/footnote_citations.ts makes the requests.
import type { ORResponseFormat } from '../lib/open_router.ts';
import type { Citation, SuryaPage } from '../types.ts';
import { strip_tags } from './book_pages.ts';
import {
  FOOTNOTES_FORMAT, footnoteHtml, LOCATION_TYPES, type FootnotePage, type PageFootnotes,
} from './footnote_extraction.ts';
import type { CitationLocation } from '../types.ts';

// A batch holds pages until their footnotes come to about this many
// characters, and at most MAX_BATCH_PAGES pages: small enough for the model to
// keep track of each page's footnotes, and for a failed request to lose little
export const MAX_BATCH_CHARS = 5000;
export const MAX_BATCH_PAGES = 6;

// What the model returns for a batch: each footnote with the page it's on
export type BatchFootnotes = Omit<PageFootnotes, 'footnotes'> & {
  footnotes: (PageFootnotes['footnotes'][number] & { page: number })[],
};

type Schema = {
  properties: { footnotes: { items: { required: string[], properties: Record<string, unknown> } } },
};

// FOOTNOTES_FORMAT with each footnote's page
export const FOOTNOTE_BATCH_FORMAT: ORResponseFormat = (() => {
  const format = structuredClone(FOOTNOTES_FORMAT);
  const item   = (format.json_schema.schema as unknown as Schema).properties.footnotes.items;

  item.required           = ['page', ...item.required];
  item.properties         = { page: { type: 'integer' }, ...item.properties };
  format.json_schema.name = 'pages_footnotes';
  return format;
})();

// A footnote that only points elsewhere in the book: "Cf. supra, note 10.",
// "See above, p. 101."
const CROSS_REFERENCE = /^\W*\d*\W*(?:cf\.?|see|vide)?\s*,?\s*(?:above|below|supra|infra)\b[^A-Za-z]*(?:(?:p|pp|n|nn|note|notes)\b\.?[^A-Za-z]*)*$/i;

// Whether a page's footnotes may cite something: not when each of its
// Footnote blocks has no letters (a stray page number) or is only a cross-
// reference. Kept whenever in doubt: one citation outweighs a request.
export const hasCitableFootnotes = (page: FootnotePage): boolean => page.blocks
  .filter((b) => b.label === 'Footnote')
  .map((b) => strip_tags(b.html).replace(/\s+/g, ' ').trim())
  .some((text) => /[A-Za-z]/.test(text) && !CROSS_REFERENCE.test(text));

// The pages with footnotes worth reading (see hasCitableFootnotes), in order,
// in batches of consecutive pages (see MAX_BATCH_CHARS and MAX_BATCH_PAGES); a
// page with more footnotes than a batch holds is a batch of its own
export const footnoteBatches = <P extends FootnotePage>(pages: P[]): P[][] => pages
  .filter(hasCitableFootnotes)
  .reduce<{ batches: P[][], chars: number }>((out, page) => {
    const last  = out.batches[out.batches.length - 1];
    const chars = footnoteHtml(page).length;

    if (!last || last.length >= MAX_BATCH_PAGES || out.chars + chars > MAX_BATCH_CHARS) {
      return { batches: [...out.batches, [page]], chars };
    }
    else {
      last.push(page);
      return { batches: out.batches, chars: out.chars + chars };
    }
  }, { batches: [], chars: 0 })
  .batches;

// What the model is given for a batch: which pages there are (told the
// count, the model is less apt to stop after the first few), then each page's
// footnotes in a <page>
export const batchHtml = (batch: FootnotePage[]): string => (
  batchMessage(batch.map((page) => ({ page: page.page, html: footnoteHtml(page) })))
);

// batchHtml's message from each page's footnotes' HTML
export const batchMessage = (pages: { page: number, html: string }[]): string => [
  `${ pages.length } pages: ${ pages.map((p) => p.page).join(', ') }. Return the footnotes of each.`,
  ...pages.map((page) => `<page number="${ page.page }">\n${ page.html }\n</page>`),
].join('\n');

// A batch's footnotes, each Footnote block's text, what examples like them
// are looked for by (see core/citation_examples.ts)
export const batchFootnotes = (batch: SuryaPage[]): string[] => batch.flatMap((page) => page.blocks
  .filter((b) => b.label === 'Footnote')
  .map((b) => strip_tags(b.html).replace(/\s+/g, ' ').trim())
  .filter((t) => t.length > 0));

// The pages of a batch the model returned no footnotes for: it can stop
// partway through a batch. They are asked again (see retryBatches).
export const missedPages = (batch: SuryaPage[], result: BatchFootnotes): SuryaPage[] => {
  const answered = new Set(result.footnotes.map((f) => f.page));
  return batch.filter((p) => !answered.has(p.page));
};

// The batches to ask again for the pages missed in a batch: in batches half
// its size, so that a page missed again ends up asked on its own; none for a
// page asked on its own already (its footnotes cite nothing, as the model
// read them)
export const retryBatches = (batch: SuryaPage[], missed: SuryaPage[]): SuryaPage[][] => {
  const size = Math.max(1, Math.floor(batch.length / 2));
  return batch.length === 1
    ? []
    : Array.from({ length: Math.ceil(missed.length / size) }, (_, i) => missed.slice(i * size, (i + 1) * size));
};

// The citations the model returned for a batch, each on the page it gave
// (source.footnotePage), as pageCitations gives them; and how many footnotes
// it gave a page not in the batch, whose citations are left out
export const batchCitations = (
  bookId: string, batch: SuryaPage[], result: BatchFootnotes,
): { citations: Citation[], strays: number } => {
  const pages = new Set(batch.map((p) => p.page));
  const kept  = result.footnotes.filter((f) => pages.has(f.page));

  return {
    citations: kept.flatMap((footnote) => footnote.citations.map((c) => ({
      source: {
        bookId,
        footnoteIdentifier: footnote.identifier,
        footnotePage:       footnote.page,
      },
      referenceBookId: null,
      author:          c.author,
      title:           c.title,
      collection:      c.collection ?? null,
      issue:           c.issue ?? null,
      location:        c.location,
      raw:             c.raw,
      locationsCited:  c.locationsCited,
    }))),
    strays: result.footnotes.length - kept.length,
  };
};

type AnsweredCitation = BatchFootnotes['footnotes'][number]['citations'][number];

const isObject   = (v: unknown): v is Record<string, unknown> => typeof v === 'object' && v !== null;
const text       = (v: unknown): string => (typeof v === 'string' ? v : '');
const textOrNull = (v: unknown): string | null => (typeof v === 'string' && v.length > 0 ? v : null);

// A location as the model gave it, or null when it isn't one: a type it knows
// and numbers
const answeredLocation = (v: unknown): CitationLocation | null => {
  const type   = isObject(v) ? v['type'] : undefined;
  const values = isObject(v) && Array.isArray(v['values'])
    ? v['values'].filter((n): n is number => typeof n === 'number' && Number.isFinite(n))
    : [];

  if (!isObject(v) || !LOCATION_TYPES.includes(type as CitationLocation['type']) || values.length === 0) {
    return null;
  }
  else {
    return { rawLabel: text(v['rawLabel']), type: type as CitationLocation['type'], values };
  }
};

// A citation as the model gave it, its text fields '' and its locations []
// where missing or malformed; null when it gives nothing to go on (no author,
// title or raw text)
const answeredCitation = (v: unknown): AnsweredCitation | null => {
  const citation = isObject(v) ? {
    author:         text(v['author']),
    title:          text(v['title']),
    collection:     textOrNull(v['collection']),
    issue:          textOrNull(v['issue']),
    location:       text(v['location']),
    raw:            text(v['raw']),
    locationsCited: (Array.isArray(v['locationsCited']) ? v['locationsCited'] : [])
      .map((group) => (Array.isArray(group) ? group : [])
        .map(answeredLocation)
        .filter((l): l is CitationLocation => l !== null))
      .filter((group) => group.length > 0),
  } : null;

  if (citation === null) {
    return null;
  }
  else if (citation.author.length === 0 && citation.title.length === 0 && citation.raw.length === 0) {
    return null;
  }
  else {
    return citation;
  }
};

// A page number as the model gave it, as a number or as its digits; null for
// anything else
const pageNumber = (v: unknown): number | null => (
  typeof v === 'number' && Number.isInteger(v) ? v
    : typeof v === 'string' && /^\d+$/.test(v.trim()) ? Number(v.trim())
      : null
);

// A batch's answer as the model gave it, made safe to read: OpenRouter's
// models keep to FOOTNOTE_BATCH_FORMAT, but a local server may not, leaving
// out fields or giving them the wrong types. A footnote without a page number
// is left out (its page is then asked again); a citation, as answeredCitation
// makes it.
export const answeredFootnotes = (answer: unknown): BatchFootnotes => ({
  footnotes: (isObject(answer) && Array.isArray(answer['footnotes']) ? answer['footnotes'] : [])
    .filter((f): f is Record<string, unknown> => isObject(f) && pageNumber(f['page']) !== null)
    .map((f) => ({
      page:       pageNumber(f['page'])!,
      identifier: typeof f['identifier'] === 'number' ? String(f['identifier']) : text(f['identifier']),
      citations:  (Array.isArray(f['citations']) ? f['citations'] : [])
        .map(answeredCitation)
        .filter((c): c is AnsweredCitation => c !== null),
    })),
});

// What the model's answer for a batch gives: its citations and strays (see batchCitations), the
// pages it missed (see missedPages), and the batches to ask again for them (see retryBatches)
// (the answer read by answeredFootnotes)
export const answeredBatch = <P extends SuryaPage>(bookId: string, batch: P[], answer: unknown): {
  citations: Citation[], strays: number, missed: P[], retry: P[][],
} => {
  const result = answeredFootnotes(answer);
  const missed = missedPages(batch, result) as P[];

  return {
    ...batchCitations(bookId, batch, result),
    missed,
    retry: retryBatches(batch, missed) as P[][],
  };
};

// A saved answer for a batch whose request has changed since it was answered
// (its footnotes' words corrected: see correct-ocr), so that its request's
// key no longer finds it: the one of the answers whose footnotes are all on
// the batch's pages and whose citations' texts are nearly all in its
// footnotes (MATCHED; their words read roughly, a corrected letter aside);
// none when no answer, or more than one, is.
const MATCHED = 0.8;

const letters = (html: string): string => (
  strip_tags(html).toLowerCase().normalize('NFKD').replace(/[^a-z0-9]/g, '')
);

// Whether a citation's text is in a batch's footnotes': two of its
// beginning, middle and end (eight letters each), or all of a short one
const inFootnotes = (raw: string, footnotes: string): boolean => {
  const text = letters(raw);
  const half = Math.floor(text.length / 2);
  return text.length < 8
    ? footnotes.includes(text)
    : [text.slice(0, 8), text.slice(half, half + 8), text.slice(-8)].filter((p) => footnotes.includes(p)).length >= 2;
};

export const matchingAnswer = (batch: FootnotePage[], answers: BatchFootnotes[]): BatchFootnotes | undefined => {
  const pages     = new Set(batch.map((p) => p.page));
  const footnotes = letters(batch.flatMap((p) => p.blocks.filter((b) => b.label === 'Footnote').map((b) => b.html)).join(' '));
  const matching  = answers.filter((a) => {
    const raws = a.footnotes.flatMap((f) => f.citations.map((c) => c.raw));
    return a.footnotes.length > 0 && a.footnotes.every((f) => pages.has(f.page)) && raws.length > 0
      && raws.filter((raw) => inFootnotes(raw, footnotes)).length >= MATCHED * raws.length;
  });
  return matching.length === 1 ? matching[0] : undefined;
};
