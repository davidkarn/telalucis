import { describe, expect, it } from '@jest/globals';
import { recordsCheck, renewalMatch, titleKeys, type BookToDate, type Renewal } from './copyright_records.ts';

const book = (over: Partial<BookToDate> = {}): BookToDate => ({
  id:       'b',
  title:    'Strangers on a Train',
  author:   'Highsmith, Patricia',
  year:     1950,
  language: 'en',
  journal:  null,
  ...over,
});

const renewal = (over: Partial<Renewal> = {}): Renewal => ({
  title:     'Strangers on a train.',
  author:    'Mary Patricia Highsmith',
  oreg:      'A41904',
  odat:      '1950-03-15',
  id:        'R663598',
  rdat:      '1977-06-06',
  claimants: 'Mary Patricia Highsmith|A',
  source:    'CCE renewals',
  ...over,
});

describe('renewalMatch', () => {
  it('takes a renewal whose title, author and year match', () => {
    expect(renewalMatch(book(), renewal())).toBe('renewed');
  });

  it('takes the author from the claimants, and the year from the renewal\'s, when not given', () => {
    expect(renewalMatch(book(), renewal({ author: '', odat: '' }))).toBe('renewed');
  });

  it('doubts one whose title matches with only the author or year, and leaves another title', () => {
    expect(renewalMatch(book({ year: 1960 }), renewal())).toBe('doubtful');
    expect(renewalMatch(book({ author: 'Burnham, James' }), renewal({ claimants: 'Harper|PWH' }))).toBe('doubtful');
    expect(renewalMatch(book({ title: 'The Machiavellians' }), renewal())).toBeNull();
  });
});

describe('renewalMatch of a journal article', () => {
  const review = book({ journal: 'The Modern Schoolman' });

  it('leaves a renewal of the book it reviews', () => {
    expect(renewalMatch(review, renewal())).toBeNull();
  });

  it('takes a periodical\'s renewal of it, or of its issue', () => {
    expect(renewalMatch(review, renewal({ oreg: 'B41904' }))).toBe('renewed');
    expect(renewalMatch(review, renewal({ title: 'The modern schoolman.', author: '', oreg: 'B1234', claimants: '' })))
      .toBe('renewed');
  });

  it('doubts the Copyright Office\'s, which may be of the book', () => {
    expect(renewalMatch(review, renewal({ oreg: '', odat: '', source: 'Copyright Office' }))).toBe('doubtful');
  });
});

describe('recordsCheck', () => {
  it('finds books published by the cutoff in the public domain', () => {
    expect(recordsCheck(book({ year: 1925 }), [], 1930)).toMatchObject({ kind: 'check', status: 'likely_public_domain' });
  });

  it('finds a renewed book under copyright, naming the renewal', () => {
    const check = recordsCheck(book(), [renewal()], 1930);

    expect(check).toMatchObject({ kind: 'check', status: 'likely_copyrighted' });
    expect(check.kind === 'check' && check.notes).toContain('R663598 (1977-06-06), of A41904 (1950-03-15)');
  });

  it('finds an English book not renewed probably in the public domain, a foreign one doubtful', () => {
    expect(recordsCheck(book({ title: 'Other' }), [renewal()], 1930))
      .toMatchObject({ kind: 'check', status: 'probably_public_domain' });
    expect(recordsCheck(book({ title: 'Other', language: 'fr' }), [], 1930))
      .toMatchObject({ kind: 'check', status: 'doubtful_public_domain' });
    expect(recordsCheck(book({ title: 'Other', language: 'la', journal: 'The Thomist' }), [], 1930))
      .toMatchObject({ kind: 'check', status: 'likely_public_domain' });
  });

  it('leaves the doubtful for a person, and books published after 1963', () => {
    expect(recordsCheck(book({ year: 1960 }), [renewal()], 1930).kind).toBe('doubtful');
    expect(recordsCheck(book({ year: 1970 }), [], 1930).kind).toBe('none');
  });
});

describe('titleKeys', () => {
  it('takes a title\'s first words but the commonest', () => {
    expect(titleKeys('The Life of the Spirit')).toEqual(['life', 'spirit']);
  });
});
