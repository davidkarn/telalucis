// Placing a parallel text's paragraphs beside the book's own blocks (see
// migrations/0040_create_parallel_texts.ts), when the parallel text comes in
// rows each pairing its paragraphs with the book's text they stand beside (a
// two-column file: Latin | English), but the book's blocks were cut from
// another copy of that text, so the rows and blocks don't fall one to one.
//
// Each row is looked for among the book's blocks by its words: the places
// where runs of RUN_WORDS of them occur. Of those places, the longest chain
// of rows in order whose places are in order too is taken (a longest
// increasing subsequence): rows out of order, such as a contents list's
// titles, matching headings all through the book, fall out of it. A row in
// the chain stands beside the blocks from the one it starts in to the one
// before the next row's, on that page. Rows out of it (a heading worded
// otherwise in the two copies) are placed by those around them (see
// unfoundStart): beside the book's blocks the row before doesn't reach and
// the row after doesn't start in (a new article's heading), else with the row
// after when it starts a page, else with the row before, when that's at most
// MAX_GAP rows back; left out otherwise. Pure functions.

// A row: the parallel text's paragraphs (HTML), and the book's text beside
// them (its words, as text)
export type ParallelRow = { paragraphs: string[], primaryText: string };

// One of the book's blocks, in the order of its pages
export type PrimaryBlock = { pageNumber: number, position: number, text: string };

// A parallel block placed: its page, its place among the page's parallel
// blocks, and the book's blocks it stands beside
export type PlacedBlock = {
  pageNumber: number, position: number, html: string, fromPosition: number, toPosition: number,
};

// The words a row's start is looked for by
const RUN_WORDS = 6;

// Runs of a row tried, a run apart
const RUNS_TRIED = 5;

// The places a run is taken at: one found more often (a formula, "it would
// seem that") tells nothing of where the row is
const MOST_PLACES = 20;

// How many rows back a row not found may go with the one found before it
const MAX_GAP = 3;

// A text's words, for matching: lower case, accents and punctuation gone
export const wordsOf = (text: string): string[] => (
  text.normalize('NFKD').replace(/[\u0300-\u036f]/g, '').toLowerCase()
    .split(/[^\p{L}\p{N}]+/u).filter((w) => w.length > 0)
);

// The book's words, and the block each is in
const primaryWords = (blocks: PrimaryBlock[]): { words: string[], blockOf: number[] } => {
  const words: string[]   = [];
  const blockOf: number[] = [];

  blocks.forEach((b, i) => {
    for (const w of wordsOf(b.text)) {
      words.push(w);
      blockOf.push(i);
    }
  });

  return { words, blockOf };
};

// Each run of RUN_WORDS words' places, in order
const runIndex = (words: string[]): Map<string, number[]> => {
  const index = new Map<string, number[]>();

  for (let i = 0; i + RUN_WORDS <= words.length; i++) {
    const run    = words.slice(i, i + RUN_WORDS).join(' ');
    const places = index.get(run);
    if (places === undefined) {
      index.set(run, [i]);
    }
    else {
      places.push(i);
    }
  }

  return index;
};

// Where a row found by a run `at` words into it, at `place`, starts: the
// match is followed back from the run word by word; when it reaches the
// row's first word, there. When it doesn't, the row's opening isn't the
// book's ("In the second article we examine this question: Whether ..." for
// "WHETHER ..."): it starts at the start of the block the match reaches back
// to, not as far back as the words it opens with, lest it start in the block
// before.
const startOf = (
  row: string[], at: number, place: number, book: { words: string[], blockOf: number[] },
): number => {
  let matched = 0;
  while (matched < at && place - matched - 1 >= 0
    && book.words[place - matched - 1] === row[at - matched - 1]) {
    matched++;
  }

  if (matched === at) {
    return place - at;
  }
  else {
    const reached = place - matched;
    let start     = reached;
    while (start > 0 && book.blockOf[start - 1] === book.blockOf[reached]) {
      start--;
    }
    return Math.max(start, place - at);
  }
};

// The places a row may start at: where its runs occur, less how far into it
// they are (see startOf), each once, highest first
const rowStarts = (
  row: string[], index: Map<string, number[]>, book: { words: string[], blockOf: number[] },
): number[] => {
  const starts = new Set<number>();

  for (let tried = 0, at = 0; tried < RUNS_TRIED && at + RUN_WORDS <= row.length; tried++, at += RUN_WORDS) {
    const places = index.get(row.slice(at, at + RUN_WORDS).join(' ')) ?? [];
    if (places.length <= MOST_PLACES) {
      places.forEach((p) => starts.add(startOf(row, at, p, book)));
    }
  }

  return [...starts].sort((a, b) => b - a);
};

// Of the rows' possible starts, the longest chain in the rows' order with
// starts strictly in order: each row's start in it, or null. Patience
// sorting, a row's starts taken highest first so that no two of one row's
// can be in the chain.
export const longestChain = (candidates: number[][]): (number | null)[] => {
  // tails[k]: the index into picks of the chain of length k + 1 ending lowest
  const tails: number[]                                   = [];
  const picks: { row: number, start: number, before: number }[] = [];

  candidates.forEach((starts, row) => {
    for (const start of starts) {
      let lo = 0;
      let hi = tails.length;
      while (lo < hi) {
        const mid = (lo + hi) >> 1;
        if (picks[tails[mid]!]!.start < start) {
          lo = mid + 1;
        }
        else {
          hi = mid;
        }
      }
      picks.push({ row, start, before: lo > 0 ? tails[lo - 1]! : -1 });
      tails[lo] = picks.length - 1;
    }
  });

  const chosen: (number | null)[] = candidates.map(() => null);
  for (let at = tails.at(-1) ?? -1; at >= 0; at = picks[at]!.before) {
    chosen[picks[at]!.row] = picks[at]!.start;
  }

  return chosen;
};

// The first block of a row not found (chain[i] null), by the rows found
// around it: the row before (`before`, its start and length in words) and the
// row after. The book's blocks after those the row before reaches and before
// the one the row after starts in are the rows not found between them, from
// the first such block; with none such, a row after starting a page has them
// (they open it: a heading the two copies word otherwise), else the row
// before does, MAX_GAP rows back at most. -1: left out.
const unfoundStart = (
  i: number, chain: (number | null)[], lengths: number[], blockOf: number[], blocks: PrimaryBlock[],
): number => {
  const before = chain.slice(0, i).findLastIndex((s) => s !== null);
  const after  = chain.findIndex((s, j) => j > i && s !== null);
  const reach  = before < 0 ? -1 : blockOf[Math.min(blockOf.length - 1, chain[before]! + lengths[before]! - 1)]!;
  const next   = after < 0 ? blocks.length : blockOf[chain[after]!]!;
  const opens  = after >= 0 && (next === 0 || blocks[next - 1]!.pageNumber !== blocks[next]!.pageNumber);

  if (before < 0 && after < 0) {
    return -1;
  }
  else if (reach + 1 < next) {
    return reach + 1;
  }
  else if (opens && after - i <= MAX_GAP) {
    return next;
  }
  else if (before >= 0 && i - before <= MAX_GAP) {
    return blockOf[chain[before]!]!;
  }
  else {
    return -1;
  }
};

// The rows' paragraphs placed beside the book's blocks (see the top), and
// how many rows were found
export const alignRows = (
  rows: ParallelRow[], blocks: PrimaryBlock[],
): { placed: PlacedBlock[], found: number } => {
  const { words, blockOf } = primaryWords(blocks);
  const index              = runIndex(words);
  const chain              = longestChain(rows.map((row) => (
    rowStarts(wordsOf(row.primaryText), index, { words, blockOf })
  )));

  // each row's first block: its own when found, else as unfoundStart has it
  const lengths    = rows.map((row) => wordsOf(row.primaryText).length);
  const blockStart = chain.map((start, i) => (
    start !== null ? blockOf[start]! : unfoundStart(i, chain, lengths, blockOf, blocks)
  ));

  const placed: PlacedBlock[] = [];
  const onPage                = new Map<number, number>();

  rows.forEach((row, i) => {
    const first = blockStart[i]!;

    if (first >= 0) {
      // to the block before the next row's that starts in another, on this page
      const next = blockStart.slice(i + 1).find((b) => b > first);
      const page = blocks[first]!.pageNumber;
      let last   = first;
      while (last + 1 < (next ?? first + 1) && blocks[last + 1]!.pageNumber === page) {
        last++;
      }

      for (const html of row.paragraphs) {
        const position = onPage.get(page) ?? 0;
        onPage.set(page, position + 1);
        placed.push({
          pageNumber:   page,
          position,
          html,
          fromPosition: blocks[first]!.position,
          toPosition:   blocks[last]!.position,
        });
      }
    }
  });

  return { placed, found: chain.filter((s) => s !== null).length };
};
