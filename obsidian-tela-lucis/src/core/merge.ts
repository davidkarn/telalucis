// A note changed both in the vault and in the app since it was last synced,
// merged line by line from the text it was then (diff3): undefined when the
// two changed the same lines differently.
import { diff3Merge } from 'node-diff3';

export const mergeTexts = (base: string, mine: string, theirs: string): string | undefined => {
  const regions = diff3Merge(mine.split('\n'), base.split('\n'), theirs.split('\n'), { excludeFalseConflicts: true });

  return regions.some((r) => r.conflict !== undefined)
    ? undefined
    : regions.flatMap((r) => r.ok ?? []).join('\n');
};
