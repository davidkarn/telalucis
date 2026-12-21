import { describe, expect, it } from '@jest/globals';
import { KEPT_VALUE, LINKED_PART, PRESENT_PART, syncPlan, type Fingerprint } from './book_sync.ts';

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

    expect(plan).toEqual({
      books: ['new', 'reimported'], rows: [], links: ['relinked'], checks: [], targetOnly: ['removed'],
    });
  });

  it('counts a part the target has no rows of as changed, and leaves parts the target keeps', () => {
    const plan = syncPlan(
      [...prints('names', { ...same, part_names: '3:9' }), ...prints('checked', { ...same, copyright: 'free' })],
      [...prints('names', same), ...prints('checked', { ...same, copyright: KEPT_VALUE })],
    );

    expect(plan.books).toEqual(['names']);
    expect(plan.checks).toEqual([]);
  });

  it('copies the row alone of a book whose row alone has changed', () => {
    const plan = syncPlan(
      [...prints('dated', { ...same, book: 'b' }), ...prints('both', { ...same, book: 'b', links: '6' })],
      [...prints('dated', same), ...prints('both', same)],
    );

    expect(plan).toMatchObject({ books: [], rows: ['both', 'dated'], links: ['both'], checks: [] });
  });

  it('copies the checks alone of a book whose copyright checks alone have changed', () => {
    const plan = syncPlan([...prints('checked', { ...same, copyright: 'free' })], [...prints('checked', same)]);

    expect(plan).toMatchObject({ books: [], rows: [], checks: ['checked'] });
  });

  it('plans only the books given', () => {
    const plan = syncPlan([...prints('a', same), ...prints('b', same), ...prints('c', same)], [], ['b', 'x']);

    expect(plan.books).toEqual(['b']);
  });

  it('copies, by quick fingerprints, the books the target hasn\'t whole, and the relinked their links', () => {
    const quick = (bookId: string, linked?: string) => prints(bookId, {
      [PRESENT_PART]: '', ...(linked === undefined ? {} : { [LINKED_PART]: linked }),
    });
    const plan  = syncPlan(
      [...quick('same', '5:100'), ...quick('uncited'), ...quick('new', '3:200'), ...quick('relinked', '5:300')],
      [...quick('same', '5:100'), ...quick('uncited'), ...quick('relinked', '5:100'), ...quick('removed')],
    );

    expect(plan).toEqual({
      books: ['new'], rows: [], links: ['relinked'], checks: [], targetOnly: ['removed'],
    });
  });
});
