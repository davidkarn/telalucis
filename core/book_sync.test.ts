import { describe, expect, it } from '@jest/globals';
import { KEPT_VALUE, syncPlan, type Fingerprint } from './book_sync.ts';

const prints = (bookId: string, parts: Record<string, string>): Fingerprint[] => (
  Object.entries(parts).map(([part, value]) => ({ bookId, part, value }))
);

describe('syncPlan', () => {
  const same = { book: 'a', pages: '10:1', links: '5' };

  it('copies new and changed books whole, the relinked their links only, and lists the target\'s own', () => {
    const plan = syncPlan(
      [
        ...prints('same', same),
        ...prints('new', same),
        ...prints('reimported', { ...same, pages: '12:3', links: '7' }),
        ...prints('relinked', { ...same, links: '6', groups: '3:9' }),
      ],
      [
        ...prints('same', same),
        ...prints('reimported', same),
        ...prints('relinked', same),
        ...prints('removed', same),
      ],
    );

    expect(plan).toEqual({ books: ['new', 'reimported'], links: ['relinked'], targetOnly: ['removed'] });
  });

  it('counts a part the target has no rows of as changed, and leaves parts the target keeps', () => {
    const plan = syncPlan(
      [...prints('names', { ...same, part_names: '3:9' }), ...prints('checked', { ...same, copyright: 'free' })],
      [...prints('names', same), ...prints('checked', { ...same, copyright: KEPT_VALUE })],
    );

    expect(plan.books).toEqual(['names']);
  });

  it('plans only the books given', () => {
    const plan = syncPlan([...prints('a', same), ...prints('b', same), ...prints('c', same)], [], ['b', 'x']);

    expect(plan.books).toEqual(['b']);
  });
});
