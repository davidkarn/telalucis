// Checking books' US copyright against the Copyright Office's records of
// renewals (check-copyright-records), by the year each was published
// (books.published_year; see core/publication_years.ts):
// - published before the public domain's cutoff (1930 in 2026): in the
//   public domain;
// - published from then through 1963: in copyright only if renewed in its
//   28th year. A renewal is looked for in the Catalog of Copyright Entries'
//   renewals (1950-1991, as transcribed: books and contributions to
//   periodicals) and the Copyright Office's public records (renewals since
//   1978), by title, author and year: the work registered within a year of
//   the book's, or renewed 27 or 28 years after. None found: in the public
//   domain, if it was published in the US. A work published abroad may have
//   had its copyright restored without renewal (the URAA, 1996): a book in
//   English none was found for is probably in the public domain (it may
//   have been published in Britain), one in another language doubtful; an
//   article in a journal published in the US (US_JOURNALS) is in it. Titles alike
//   without the author's or the year's matching too are reported, for a
//   person to judge, and not saved. A journal article (a review, often,
//   under its book's title and author) is renewed only by a renewal of a
//   periodical's (class B): its own, or its issue's (by the journal's
//   name), not by its book's;
// - published after 1963: left to the other checks (renewal was automatic).
// Pure functions; the command looks the records up and saves the checks.
import { dropArticle, sameAuthor, sameTitle, titleOrAuthorTokens } from './citation_matching.ts';
import type { CopyrightStatus } from './copyright_status.ts';

// The journals held that were published in the US, whose articles the
// URAA restored none of, whatever their language
export const US_JOURNALS = new Set([
  'The American Ecclesiastical Review', 'The New Scholasticism', 'The Thomist', 'The Modern Schoolman',
  'Franciscan Studies', 'Theological Studies',
]);

// The last year whose works had to be renewed
export const LAST_RENEWAL_YEAR = 1963;

// What the checks' notes begin with, to tell them from the others'
export const RECORDS_NOTE = 'Copyright records:';

// A renewal: the work's title and author, the original registration and its
// date, the renewal and its date (YYYY-MM-DD, '' when not given), and who
// claimed it ("Mary Patricia Highsmith|A"); where it was found
export type Renewal = {
  title: string, author: string, oreg: string, odat: string, id: string, rdat: string,
  claimants: string, source: 'CCE renewals' | 'Copyright Office',
};

// A book, or a journal article (journal: its journal's name; null for a
// book)
export type BookToDate = {
  id: string, title: string, author: string, year: number, language: string | null, journal: string | null,
};

export type RecordsCheck =
  | { kind: 'check', status: CopyrightStatus, notes: string }
  | { kind: 'doubtful', renewals: Renewal[] }
  | { kind: 'none' };

const yearOf = (date: string): number | null => (/^\d{4}/.test(date) ? Number(date.slice(0, 4)) : null);

// The claimants' names, without their codes ("Mary Patricia Highsmith|A")
const claimantNames = (claimants: string): string => claimants.replace(/\|[A-Z]+/g, ' ').replace(/\([A-Z]+\)/g, ' ');

// Whether a renewal registered a periodical or a contribution to one (class
// B: "B12345", "BB6789"); unknown (null) for the Copyright Office's, which
// don't say
const ofPeriodical = (r: Renewal): boolean | null => (r.oreg.length === 0 ? null : /^B/i.test(r.oreg));

// Whether a renewal is of a book: 'renewed' when its title, author (or a
// claimant) and year all match; 'doubtful' when its title and one of the
// others do; null when they aren't alike. An article's: only a periodical's
// renewal, of its own title and author, or of its journal's issue (the
// journal's name, the year), and the Copyright Office's (which may be its
// book's) doubtful at most.
export const renewalMatch = (book: BookToDate, r: Renewal): 'renewed' | 'doubtful' | null => {
  const odat   = yearOf(r.odat);
  const rdat   = yearOf(r.rdat);
  const author = book.author.trim().length > 0
    && (sameAuthor(book.author, r.author) || sameAuthor(book.author, claimantNames(r.claimants)));
  const year   = (odat !== null && Math.abs(odat - book.year) <= 1)
    || (odat === null && rdat !== null && rdat - book.year >= 26 && rdat - book.year <= 29);
  const issue  = book.journal !== null && sameTitle(book.journal, r.title);
  const found  = author && year ? 'renewed' : author || year ? 'doubtful' : null;

  if (book.journal === null) {
    return sameTitle(book.title, r.title) ? found : null;
  }
  else if (ofPeriodical(r) === false) {
    return null;
  }
  else if (issue && year) {
    return ofPeriodical(r) === true ? 'renewed' : 'doubtful';
  }
  else if (sameTitle(book.title, r.title)) {
    return ofPeriodical(r) === true || found === null ? found : 'doubtful';
  }
  else {
    return null;
  }
};

const described = (r: Renewal): string => (
  `${ r.id }${ r.rdat.length > 0 ? ` (${ r.rdat })` : '' }`
  + `${ r.oreg.length > 0 ? `, of ${ r.oreg }${ r.odat.length > 0 ? ` (${ r.odat })` : '' }` : '' }`
  + `: "${ r.title }"${ r.author.length > 0 ? ` by ${ r.author }` : '' } (${ r.source })`
);

// What the records say of a book, given the renewals found with titles like
// its: a check to save, renewals for a person to judge, or nothing (a book
// published after 1963). cutoff: the last year in the public domain.
export const recordsCheck = (book: BookToDate, renewals: Renewal[], cutoff: number): RecordsCheck => {
  const matches  = renewals.map((r) => ({ r, match: renewalMatch(book, r) }));
  const renewed  = matches.filter((m) => m.match === 'renewed').map((m) => m.r);
  const doubtful = matches.filter((m) => m.match === 'doubtful').map((m) => m.r);

  if (book.year <= cutoff) {
    return {
      kind:   'check',
      status: 'likely_public_domain',
      notes:  `${ RECORDS_NOTE } published ${ book.year }, in or before ${ cutoff }: in the public domain.`,
    };
  }
  else if (book.year > LAST_RENEWAL_YEAR) {
    return { kind: 'none' };
  }
  else if (renewed.length > 0) {
    return {
      kind:   'check',
      status: 'likely_copyrighted',
      notes:  `${ RECORDS_NOTE } published ${ book.year }, renewed: ${ renewed.slice(0, 3).map(described).join('; ') }.`,
    };
  }
  else if (doubtful.length > 0) {
    return { kind: 'doubtful', renewals: doubtful };
  }
  else if (book.journal !== null && US_JOURNALS.has(book.journal)) {
    return {
      kind:   'check',
      status: 'likely_public_domain',
      notes:  `${ RECORDS_NOTE } published ${ book.year } in ${ book.journal } (in the US); no renewal found `
        + '(CCE renewals 1950-1991, of it or its issue): in the public domain.',
    };
  }
  else if (book.language === null || book.language === 'en') {
    return {
      kind:   'check',
      status: 'probably_public_domain',
      notes:  `${ RECORDS_NOTE } published ${ book.year }; no renewal found (CCE renewals 1950-1991, `
        + 'Copyright Office records): in the public domain if first published in the US (if abroad, '
        + 'its US copyright may have been restored without one: the URAA).',
    };
  }
  else {
    return {
      kind:   'check',
      status: 'doubtful_public_domain',
      notes:  `${ RECORDS_NOTE } published ${ book.year }; no renewal found, but in ${ book.language }, `
        + 'likely published abroad, where its US copyright may have been restored without one (URAA).',
    };
  }
};

export { described as describedRenewal };

// Words too common to find titles by
const COMMON = new Set([
  'of', 'the', 'and', 'in', 'on', 'to', 'for', 'a', 'an', 'de', 'la', 'le', 'et', 'des', 'du', 'with', 'by',
]);

// The words of a title to find renewals by: its first words, but the
// commonest
export const titleKeys = (title: string): string[] => (
  dropArticle(titleOrAuthorTokens(title)).filter((t) => t.length >= 3 && !COMMON.has(t)).slice(0, 2)
);
