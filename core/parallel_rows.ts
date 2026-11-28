// A page shown with a parallel text beside it (see
// migrations/0040_create_parallel_texts.ts), as rows: each row some of the
// page's blocks and the parallel blocks beside them, so each paragraph stands
// level with its translation. A row is a parallel block's range of the page's
// blocks (fromPosition to toPosition), widened to take in the ranges it
// overlaps; the page's blocks no range covers are rows of their own, with
// nothing beside them. The parallel blocks matched only to the page as a whole
// (no range) are given apart (unaligned), to be shown after the rows. Pure
// functions, for the web app.

export type ParallelBlock = { html: string, fromPosition: number | null, toPosition: number | null };

// A row: the page's blocks (their positions) and the parallel blocks beside them
export type ParallelRow = { positions: number[], parallel: string[] };

// Whether a row shows any of a parallel block's range
const covers = (row: ParallelRow, b: { fromPosition: number, toPosition: number }): boolean => (
  row.positions.some((p) => p >= b.fromPosition && p <= b.toPosition)
);

export const parallelRows = (
  positions: number[], blocks: ParallelBlock[],
): { rows: ParallelRow[], unaligned: string[] } => {
  const ranged = blocks.filter((b): b is ParallelBlock & { fromPosition: number, toPosition: number } => (
    b.fromPosition !== null && b.toPosition !== null
  ));
  const rows: ParallelRow[] = [];
  let open: { row: ParallelRow, to: number } | null = null;

  for (const position of positions) {
    const starting = ranged.filter((b) => b.fromPosition <= position && b.toPosition >= position);

    if (open !== null && position <= open.to) {
      open.row.positions.push(position);
    }
    else if (starting.length > 0) {
      const to  = Math.max(...starting.map((b) => b.toPosition));
      const row = { positions: [position], parallel: [] as string[] };
      rows.push(row);
      open = { row, to };
    }
    else {
      rows.push({ positions: [position], parallel: [] });
      open = null;
    }

    // a range overlapping the open row's widens it
    if (open !== null) {
      const overlapping = ranged.filter((b) => b.fromPosition <= open!.to && b.toPosition > open!.to
        && b.fromPosition >= open!.row.positions[0]!);
      open.to = Math.max(open.to, ...overlapping.map((b) => b.toPosition));
    }
  }

  // each parallel block in the row holding the first of its range's blocks shown
  for (const b of ranged) {
    const row = rows.find((r) => covers(r, b));
    row?.parallel.push(b.html);
  }

  return {
    rows,
    unaligned: [
      ...blocks.filter((b) => b.fromPosition === null || b.toPosition === null).map((b) => b.html),
      // ranges of blocks not shown (a header's)
      ...ranged.filter((b) => !rows.some((r) => covers(r, b))).map((b) => b.html),
    ],
  };
};
