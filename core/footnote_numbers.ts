// Footnote numbers as surya misreads them, put right. Printed small, they're
// misread often (30 as 20, 58 as 55, 49 as 40), and in the text and the note
// alike, so the two agreeing doesn't make a number right. What does: a run of
// notes counts up from one page to the next, or starts again at 1 (a new
// article). The run through an issue's pages that best fits the numbers read
// (its footnotes' markers and its text's <sup>s) is found, as the likeliest
// path (see runStarts), and pages whose numbers it doesn't fit are given its
// numbers: unless their notes and markers don't come to as many. Pure functions.
import type { SuryaPage } from '../types.ts';

type Block = SuryaPage['blocks'][number];

const NOT_TEXT = new Set(['Footnote', 'PageHeader', 'PageFooter']);

// A footnote's number at the start of its paragraph: "<p><sup>12</sup> ...",
// "<p>12 ...", "<p>12) ..."
const NOTE_NUMBER = /^(\s*<p[^>]*>\s*(?:<sup>\s*(?=\d+\s*<\/sup>)|(?=\d+\)?\s)))(\d{1,3})/i;

// A note's marker in the text
const MARKER = /(<sup>\s*)(\d{1,3})(\s*<\/sup>)/gi;

const paragraphsOf = (html: string) => html.split(/(?=<p[\s>])/i);

// A Footnote block's notes' numbers, in order
const noteNumbers = (html: string): number[] => paragraphsOf(html).flatMap((p) => {
  const m = NOTE_NUMBER.exec(p);
  return m === null ? [] : [Number(m[2])];
});

// A text block's markers' numbers, in order
const markerNumbers = (html: string): number[] => (
  [...html.matchAll(MARKER)].map((m) => Number(m[2]))
);

// A Footnote block with its notes numbered from `numbers`, taking them in order
const renumberNotes = (html: string, numbers: number[]): string => (
  paragraphsOf(html)
    .map((p) => (NOTE_NUMBER.test(p) ? p.replace(NOTE_NUMBER, (_, before: string) => before + numbers.shift()) : p))
    .join('')
);

// A text block with its markers numbered from `numbers`, taking them in order
const renumberMarkers = (html: string, numbers: number[]): string => (
  html.replace(MARKER, (_, before: string, _n: string, after: string) => before + numbers.shift() + after)
);

// Each of a page's blocks' HTML (blocks in reading order) with its notes and
// its markers numbered these, in order
const renumberedBlocks = (
  blocks: Block[], notes: number[], markers: number[],
): Map<Block, string> => {
  const noteRun   = [...notes];
  const markerRun = [...markers];

  return new Map(blocks.map((b) => {
    if (b.label === 'Footnote') {
      return [b, renumberNotes(b.html, noteRun)];
    }
    else if (NOT_TEXT.has(b.label)) {
      return [b, b.html];
    }
    else {
      return [b, renumberMarkers(b.html, markerRun)];
    }
  }));
};

// The numbers of a run, as read, put right: the run's numbers in order; or,
// read out of order (two columns, one after the other: 38, 42, 46, 39, ...),
// those read right kept where they are and the others given the numbers not
// read, in order. Out of order is when two read right are the wrong way round,
// numbering them in order would change half of them or more, and keeping them
// changes few (not 40, 51, 52, 53, 54, 54 of
// 49-54, misread a number on; not 8, 4, 5, 6 of 3-6, its first misread)
export const fitted = (read: number[], run: number[]): number[] => {
  const inOrder = read.map((n, i) => run[i] ?? n);
  const kept    = keptWhereRead(read, run);
  const changes = (ns: number[]) => ns.filter((n, i) => n !== read[i]).length;
  const ofRun   = kept.filter((n, i) => n === read[i]);
  const crossed = ofRun.some((n, i) => i > 0 && n < ofRun[i - 1]!);

  return crossed && 2 * changes(inOrder) >= read.length && 4 * changes(kept) <= read.length
    ? kept
    : inOrder;
};

// The numbers read, those in the run (the first time) kept and the others given
// the run's numbers not read, in order
const keptWhereRead = (read: number[], run: number[]): number[] => {
  const inRun = new Set(run);
  const seen  = new Set<number>();
  const right = read.map((n) => {
    const keep = inRun.has(n) && !seen.has(n);
    seen.add(n);
    return keep;
  });
  const unread = run.filter((n) => !seen.has(n));

  return read.map((n, i) => (right[i] ? n : unread.shift() ?? n));
};

const runOf = (start: number, count: number) => Array.from({ length: count }, (_, i) => start + i);

// How many of a run's numbers were misread, were it to start at `start`: of its
// notes' or its markers', whichever more (a note and its marker misread alike
// counting once)
export const misfits = (read: PageNumbers, start: number): number => {
  const run   = runOf(start, countOf(read));
  const wrong = (ns: number[]) => fitted(ns, run).filter((n, i) => n !== ns[i]).length;
  return Math.max(wrong(read.notes), wrong(read.markers));
};

// What a run's going from a page to the next costs: nothing to go on, one to
// start again at 1 (an article), JUMP otherwise (notes missed, pages missing or
// misread: as dear as three numbers misread, so a page or two misread alike
// isn't taken for a run of its own)
const RESTART = 1;
const JUMP    = 3;

const stepCost = (from: number, count: number, to: number): number => {
  if (to === from + count) {
    return 0;
  }
  else if (to === 1) {
    return RESTART;
  }
  else {
    return JUMP;
  }
};

export type PageNumbers = { notes: number[], markers: number[] };

const countOf = (read: PageNumbers) => Math.max(read.notes.length, read.markers.length);

// The runs' starts a page's numbers suggest: each number less its place, as
// read and in order, and 1
const suggested = (read: PageNumbers): number[] => [
  1,
  ...[read.notes, read.markers]
    .flatMap((ns) => [ns, [...ns].sort((a, b) => a - b)])
    .flatMap((ns) => ns.map((n, i) => n - i))
    .filter((n) => n > 0),
];

// A page's numbers as runs: one, or more where an article ends on it and the
// next starts (32, 33, 34, then 1, 2); none for a page without
export const articleRuns = (read: PageNumbers): PageNumbers[] => {
  const count = countOf(read);
  const cuts  = Array.from({ length: count }, (_, i) => i)
    .filter((i) => i > 0 && (read.notes[i] === 1 || read.markers[i] === 1));

  return [0, ...cuts].map((from, k) => {
    const to = k < cuts.length ? cuts[k]! : count;
    return { notes: read.notes.slice(from, to), markers: read.markers.slice(from, to) };
  }).filter((run) => countOf(run) > 0);
};

type Step = { start: number, cost: number, before: Step | null };

// The start of each page's run (pages with numbers, in order), on the path
// costing least (misfits and steps): a Viterbi search over the starts each page
// suggests and those going on from the page before's
export const runStarts = (pages: PageNumbers[]): number[] => {
  const last = pages.reduce<Step[]>((steps, read, k) => {
    // how many notes the page before has
    const before = k === 0 ? 0 : countOf(pages[k - 1]!);
    const starts = new Set([...suggested(read), ...steps.map((s) => s.start + before)]);
    const next = [...starts].map((start): Step => {
      const here = misfits(read, start);
      if (steps.length === 0) {
        return { start, cost: here, before: null };
      }
      else {
        const best = steps.reduce((a, s) => {
          const cost = s.cost + stepCost(s.start, before, start);
          return cost < a.cost ? { cost, before: s } : a;
        }, { cost: Infinity, before: steps[0]! as Step });
        return { start, cost: best.cost + here, before: best.before };
      }
    });
    // a start costing JUMP more than the best can't do better than a jump from it
    const least = Math.min(...next.map((s) => s.cost));
    return next.filter((s) => s.cost <= least + JUMP);
  }, []);

  const end = last.reduce<Step | null>((a, s) => (a === null || s.cost < a.cost ? s : a), null);
  const path: number[] = [];
  for (let s = end; s !== null; s = s.before) {
    path.unshift(s.start);
  }
  return path;
};

// The pages (an issue's, a book's, in order) with their footnotes' and markers'
// numbers put right (pages whose notes and markers come to as many), and how
// many of their notes were renumbered
export const correctedFootnoteNumbers = (
  pages: SuryaPage[],
): { pages: SuryaPage[], corrected: number } => {
  const read = pages.map((page) => {
    const blocks = [...page.blocks].sort((a, b) => a.reading_order - b.reading_order);
    const notes  = blocks.filter((b) => b.label === 'Footnote').flatMap((b) => noteNumbers(b.html));
    const marks  = blocks.filter((b) => !NOT_TEXT.has(b.label)).flatMap((b) => markerNumbers(b.html));
    return { blocks, runs: articleRuns({ notes, markers: marks }), same: notes.length === marks.length };
  });
  const runs   = read.flatMap((r) => r.runs);
  const starts = new Map(runStarts(runs).map((start, k) => [runs[k]!, start]));
  let corrected = 0;

  const correctedPages = pages.map((page, i) => {
    const r     = read[i]!;
    const wrong = r.runs.reduce((n, run) => n + misfits(run, starts.get(run)!), 0);

    if (wrong === 0 || !r.same) {
      return page;
    }
    else {
      const right      = (ns: (run: PageNumbers) => number[]) => r.runs.flatMap((run) => (
        fitted(ns(run), runOf(starts.get(run)!, countOf(run)))
      ));
      const renumbered = renumberedBlocks(r.blocks, right((run) => run.notes), right((run) => run.markers));
      corrected += wrong;
      return { ...page, blocks: page.blocks.map((b) => ({ ...b, html: renumbered.get(b)! })) };
    }
  });

  return { pages: correctedPages, corrected };
};
