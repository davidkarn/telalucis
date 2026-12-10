import { describe, expect, it } from '@jest/globals';
import { notedPlan, notedTitle } from './noted_books.ts';

describe('notedTitle', () => {
  it('leaves out the Kindle store\'s editions, series and subtitles', () => {
    expect(notedTitle('Paradise Lost (Penguin Classics)')).toBe('Paradise Lost');
    expect(notedTitle('On Writing Well, 30th Anniversary Edition')).toBe('On Writing Well');
    expect(notedTitle('The Ancient City: A Study of the Religion, Laws, and Institutions of Greece and Rome (Illustrated)'))
      .toBe('The Ancient City');
    expect(notedTitle('The Writings of St. Maximilian Maria Kolbe - Volume II - Various Writings'))
      .toBe('The Writings of St. Maximilian Maria Kolbe');
    expect(notedTitle('Leviathan and Its Enemies')).toBe('Leviathan and Its Enemies');
  });
});

describe('notedPlan', () => {
  it('looks for the works neither held nor queued, and leaves those without an author', () => {
    const work = (title: string, author: string) => ({ title, author, notes: 1 });
    const plan = notedPlan(
      [
        work('The Discarded Image', 'Lewis, C. S.'),
        work('The Managerial Revolution: What is Happening in the World', 'Burnham, James'),
        work('Little Dorrit', 'Dickens, Charles'),
        work('Untitled', ''),
      ],
      [{ id: 'discarded-image', title: 'The Discarded Image', author: 'C. S. Lewis' }],
      [{ title: 'The Managerial Revolution', author: 'James Burnham' }],
    );

    expect(plan.held.map((w) => w.bookId)).toEqual(['discarded-image']);
    expect(plan.queued.map((w) => w.title)).toEqual(['The Managerial Revolution']);
    expect(plan.search.map((w) => w.title)).toEqual(['Little Dorrit']);
    expect(plan.skipped).toHaveLength(1);
  });
});
